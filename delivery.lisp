(defpackage #:paren-chronos/delivery
  (:use #:cl #:paren-chronos/zones #:paren-chronos/icalendar)
  (:export #:project-as-of #:delivery-key #:make-reminder-thunk))

(in-package #:paren-chronos/delivery)

;;; As-of projection from kept raw calendar payloads + kept time zone rules, and a
;;; scheduler thunk matching Valis's scheduler contract (nullary callable returning
;;; its next-fire universal-time or NIL). Never adds 86,400 seconds; always
;;; recomputes the next due occurrence from durable state and skips any occurrence
;;; already recorded as delivered, so clock rollbacks and early wakes never deliver
;;; twice.

(defun project-as-of (payloads from to viewer &key zone-lookup)
  "Build a fresh agenda from raw immutable PAYLOADS using ZONE-LOOKUP (typically
backed by PARSE-TZIF on kept zone file bytes) and return (VALUES OCCURRENCES PROBLEMS)
for the interval [FROM, TO) in VIEWER."
  (let ((agenda (make-agenda)))
    (dolist (source payloads)
      (dolist (msg (if zone-lookup
                       (read-calendar source :zone-lookup zone-lookup)
                       (read-calendar source)))
        (add-message agenda msg)))
    (if zone-lookup
        (agenda-between agenda from to viewer :zone-lookup zone-lookup)
        (agenda-between agenda from to viewer))))

(defun delivery-key (occurrence &optional (lead 0))
  "Stable delivery identity for OCCURRENCE at reminder offset LEAD seconds.
Independent of arrival order and process restarts; changes if the meeting is moved
or a rule change shifts its resolved instant."
  (list (occurrence-uid occurrence)
        (or (occurrence-original occurrence) (occurrence-start occurrence))
        (occurrence-start occurrence)
        lead))

(defun make-reminder-thunk (&key sources viewer deliver
                              (clock #'get-universal-time)
                              (lead 900)
                              (window (* 35 86400))
                              (delivered-p (lambda (key) (declare (ignore key)) nil))
                              (record-delivered (lambda (key instant) (declare (ignore key instant)) nil))
                              zone-lookup)
  "Return a nullary thunk matching Valis's scheduler contract: on each wake it
recomputes upcoming occurrences from current SOURCES and current rules, delivers
every due undelivered non-cancelled reminder at most once (recording its
DELIVERY-KEY), and returns the next future reminder universal-time or NIL.

SOURCES is a nullary function returning the current list of raw .ics payloads.
VIEWER is a zone or a nullary function returning the current viewer zone.
ZONE-LOOKUP, if given, is a function (NAME -> ZONE) or a nullary function returning
the current lookup function so time-rule updates take effect on the next wake."
  (check-type lead (integer 0))
  (check-type window (integer 1))
  (lambda ()
    (let* ((now (funcall clock))
           (active-viewer (if (functionp viewer) (funcall viewer) viewer))
           (active-lookup (when zone-lookup
                            (let ((resolved (handler-case (funcall zone-lookup) (error () nil))))
                              (if (functionp resolved) resolved zone-lookup))))
           (from (max 0 (- now lead)))
           (to (+ now lead window))
           (next-fire nil))
      (multiple-value-bind (occurrences problems)
          (project-as-of (funcall sources) from to active-viewer :zone-lookup active-lookup)
        (declare (ignore problems))
        (dolist (occ occurrences)
          (unless (eq :cancelled (occurrence-status occ))
            (let ((fire-at (- (occurrence-start occ) lead))
                  (key (delivery-key occ lead)))
              (cond
                ((funcall delivered-p key))
                ((<= fire-at now)
                 (when (> (occurrence-end occ) now)
                   (funcall record-delivered key now)
                   (funcall deliver occ key now)))
                ((or (null next-fire) (< fire-at next-fire))
                 (setf next-fire fire-at)))))))
      next-fire)))
