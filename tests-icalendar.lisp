(defpackage #:paren-chronos/tests-icalendar
  (:use #:cl #:paren-chronos #:paren-chronos/zones #:paren-chronos/icalendar)
  (:export #:run))
(in-package #:paren-chronos/tests-icalendar)

(defparameter *london* "BEGIN:VTIMEZONE
TZID:GMT Standard Time
BEGIN:STANDARD
DTSTART:16010101T020000
TZOFFSETFROM:+0100
TZOFFSETTO:+0000
RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=10
END:STANDARD
BEGIN:DAYLIGHT
DTSTART:16010101T010000
TZOFFSETFROM:+0000
TZOFFSETTO:+0100
RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=3
END:DAYLIGHT
END:VTIMEZONE")

(defun calendar (method &rest events)
  (format nil "BEGIN:VCALENDAR~%VERSION:2.0~%PRODID:-//Local//Tests//EN~%~@[METHOD:~A~%~]~A~%~{BEGIN:VEVENT~%~A~%END:VEVENT~%~}END:VCALENDAR~%"
          method *london* events))

(defun event (sequence &rest lines)
  (format nil "UID:talk@example.test~%DTSTAMP:2026010~DT090000Z~%SEQUENCE:~D~%ORGANIZER:mailto:ann@example.test~{~%~A~}"
          (1+ sequence) sequence lines))

(defparameter *series* (event 0 "SUMMARY:Lisp evening" "DTSTART;TZID=GMT Standard Time:20260130T190000"
                              "DTEND;TZID=GMT Standard Time:20260130T210000" "RRULE:FREQ=MONTHLY;BYDAY=-1FR;COUNT=6"))
(defparameter *moved* (event 1 "SUMMARY:Lisp evening" "RECURRENCE-ID;TZID=GMT Standard Time:20260327T190000"
                             "DTSTART;TZID=GMT Standard Time:20260402T183000" "DTEND;TZID=GMT Standard Time:20260402T203000"))
(defparameter *gone* (event 2 "RECURRENCE-ID:20260424T180000Z"))

(defun apply-all (agenda &rest sources)
  (loop for source in sources append (loop for m in (read-calendar source) append (mapcar #'change-kind (add-message agenda m)))))

(defun show (agenda from to &optional (zone "Europe/London"))
  "Status, start and original start of each meeting, in ZONE."
  (let ((zone (find-zone zone)))
    (flet ((clock (instant) (when instant (multiple-value-bind (day hour minute) (zone-time zone instant)
                                            (multiple-value-bind (y m d) (gregorian-date day) (list y m d hour minute))))))
      (multiple-value-bind (found problems) (agenda-between agenda (fixed-instant (apply #'fixed-date from)) (fixed-instant (apply #'fixed-date to)) zone)
        (values (mapcar (lambda (o) (list (occurrence-status o) (clock (occurrence-start o)) (clock (occurrence-original o)))) found) problems found)))))

(defun check (expected actual) (assert (equal expected actual) () "Expected ~S~%but got ~S" expected actual))

(defun broken-p (source) (handler-case (progn (read-calendar source) nil) (error () t)))

(defun refusal (&rest lines)
  "The problem reported for an event with LINES, which must not reach the agenda."
  (let* ((agenda (make-agenda)) (message (first (read-calendar (calendar "REQUEST" (apply #'event 0 lines))))))
    (add-message agenda message)
    (assert (null (show agenda '(2020 1 1) '(2040 1 1))))
    (assert (message-problems message))
    (problem-what (first (message-problems message)))))

(defparameter *expected*
  '((:normal (2026 1 30 19 0) nil) (:normal (2026 2 27 19 0) nil) (:moved (2026 4 2 18 30) (2026 3 27 19 0))
    (:cancelled (2026 4 24 19 0) nil) (:normal (2026 5 29 19 0) nil) (:normal (2026 6 26 19 0) nil)))

(defun run ()
  (let ((request (calendar "REQUEST" *series*)) (move (calendar "REQUEST" *moved*)) (cancel (calendar "CANCEL" *gone*)))
    ;; Any order of arrival gives the same agenda.
    (dolist (order (list (list request move cancel) (list request cancel move) (list move request cancel)
                         (list cancel move request) (list move cancel request) (list cancel request move)))
      (let ((agenda (make-agenda)))
        (apply #'apply-all agenda order)
        (multiple-value-bind (shown problems) (show agenda '(2026 1 1) '(2027 1 1))
          (check *expected* shown) (assert (null problems)))
        ;; Repeats and old versions change nothing.
        (apply #'apply-all agenda order)
        (check *expected* (show agenda '(2026 1 1) '(2027 1 1)))))
    (let ((agenda (make-agenda)))
      (check '(:added) (apply-all agenda request))
      (check '(:updated :cancelled :ignored) (apply-all agenda move cancel request))
      ;; The moved meeting appears where it now is, and not where it was.
      (check nil (show agenda '(2026 3 20) '(2026 4 1)))
      (check '((:moved (2026 4 2 18 30) (2026 3 27 19 0))) (show agenda '(2026 4 1) '(2026 4 4)))
      ;; Someone else cannot change or cancel it.
      (check '(:refused) (apply-all agenda (substitute-text "ann@" "mallory@" (calendar "CANCEL" (event 5)))))
      (check *expected* (show agenda '(2026 1 1) '(2027 1 1)))
      ;; An unreadable update leaves a warning on what is shown.
      (check '(:refused) (apply-all agenda (calendar "REQUEST" (event 6 "DTSTART:20260130T190000Z" "RRULE:FREQ=HOURLY"))))
      (assert (every #'occurrence-notes (nth-value 2 (show agenda '(2026 1 1) '(2027 1 1)))))
      ;; Cancelling everything keeps the dates visible as cancelled.
      (check '(:cancelled) (apply-all agenda (calendar "CANCEL" (event 7))))
      (assert (every (lambda (row) (eq :cancelled (first row))) (show agenda '(2026 1 1) '(2027 1 1))))
      (assert (show agenda '(2026 1 1) '(2027 1 1))))
    ;; A change without its series is shown with a problem.
    (let ((agenda (make-agenda)))
      (apply-all agenda move)
      (multiple-value-bind (shown problems) (show agenda '(2026 1 1) '(2027 1 1))
        (check '((:moved (2026 4 2 18 30) (2026 3 27 19 0))) shown) (assert (= 1 (length problems))))))
  ;; All-day events have no clock time and an exclusive end. Exclusions still use up COUNT.
  (let ((agenda (make-agenda)))
    (apply-all agenda (calendar nil (event 0 "DTSTART;VALUE=DATE:20220224" "DTEND;VALUE=DATE:20220226" "RRULE:FREQ=WEEKLY;COUNT=3" "EXDATE;VALUE=DATE:20220303")))
    (check '((:normal (2022 2 24 0 0) nil) (:normal (2022 3 10 0 0) nil)) (show agenda '(2022 1 1) '(2023 1 1) "Asia/Amman"))
    ;; Still running, although it began before the window.
    (check 1 (length (show agenda '(2022 2 25) '(2022 2 26) "Asia/Amman"))))
  ;; A supplied time zone is used as given, and a difference is mentioned.
  (let ((agenda (make-agenda)))
    (apply-all agenda (substitute-text "GMT Standard Time" "Europe/London" (substitute-text "TZOFFSETTO:+0100" "TZOFFSETTO:+0200" (calendar nil (substitute-text ":20260130" ":20260730" *series*)))))
    (let ((o (first (nth-value 2 (show agenda '(2026 7 1) '(2026 8 1))))))
      (check (fixed-instant (fixed-date 2026 7 30) 17) (occurrence-start o)) (assert (occurrence-notes o))))
  ;; Refused rather than simplified.
  (flet ((about (words problem) (assert (search words problem) () "~S does not mention ~S" problem words)))
    (about "that follow" (refusal "RECURRENCE-ID;RANGE=THISANDFUTURE:20260327T190000Z" "DTSTART:20260327T190000Z"))
    (about "hourly" (refusal "DTSTART:20260130T190000Z" "RRULE:FREQ=HOURLY"))
    (about "BYHOUR" (refusal "DTSTART:20260130T190000Z" "RRULE:FREQ=DAILY;BYHOUR=9,17"))
    (about "excluded dates" (refusal "DTSTART:20260130T190000Z" "RRULE:FREQ=DAILY" "EXRULE:FREQ=WEEKLY"))
    (about "periods" (refusal "DTSTART:20260130T190000Z" "RDATE;VALUE=PERIOD:20260201T190000Z/PT1H"))
    (about "Mars/Base" (refusal "DTSTART;TZID=Mars/Base:20260130T190000"))
    (about "not a real date" (refusal "DTSTART:20260230T190000Z"))
    (about "after 2100" (refusal "RECURRENCE-ID;TZID=GMT Standard Time:21500130T190000" "DTSTART:20260130T190000Z"))
    (about "no start" (refusal "SUMMARY:When?")))
  ;; Broken files are errors.
  (dolist (source (list "" "hello" "BEGIN:VCALENDAR" (format nil "BEGIN:VCALENDAR~%BEGIN:VEVENT~%END:VCALENDAR~%")
                        (coerce '(66 69 71 73 78 58 86 255 254 10) '(vector (unsigned-byte 8)))))
    (assert (broken-p source)))
  ;; A fold inside a two-byte character, and escaped text.
  (let* ((octets (sb-ext:string-to-octets (calendar nil (event 0 (format nil "SUMMARY:Caf~C\\, bar\\; a\\nb" (code-char 233)) "DTSTART:20260130T190000Z")) :external-format :utf-8))
         (cut (1+ (position 195 octets))) (agenda (make-agenda)))
    (apply-all agenda (concatenate '(vector (unsigned-byte 8)) (subseq octets 0 cut) #(13 10 32) (subseq octets cut)))
    (check (format nil "Caf~C, bar; a~%b" (code-char 233)) (occurrence-summary (first (nth-value 2 (show agenda '(2026 1 1) '(2027 1 1)))))))
  (format t "PASS: invitations, moved and cancelled meetings, late arrivals and refusals.~%"))

(defun substitute-text (old new text)
  (with-output-to-string (out)
    (loop with start = 0 for at = (search old text :start2 start)
          do (write-string text out :start start :end at)
          while at do (write-string new out) (setf start (+ at (length old))))))
