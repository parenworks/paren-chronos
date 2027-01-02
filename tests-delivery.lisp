(defpackage #:paren-chronos/tests-delivery
  (:use #:cl #:paren-chronos #:paren-chronos/zones #:paren-chronos/icalendar #:paren-chronos/delivery)
  (:export #:run))

(in-package #:paren-chronos/tests-delivery)

;;; Builds minimal valid RFC 8536 TZif v2 bytes for a single fixed UTC offset so tests
;;; do not depend on mutable host zone files to prove historical rule-change replay.
(defun fixed-offset-tzif (offset-seconds abbrev)
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (abbr (sb-ext:string-to-octets abbrev :external-format :ascii)))
    (flet ((octet (n) (vector-push-extend (logand n #xff) out))
           (word (n bytes)
             (loop for shift from (* 8 (1- bytes)) downto 0 by 8
                   do (vector-push-extend (logand (ash n (- shift)) #xff) out))))
      (flet ((block-v (version)
               (dolist (c (coerce "TZif" 'list)) (octet (char-code c)))
               (octet (char-code version))
               (dotimes (i 15) (octet 0))
               (word 0 4) (word 0 4) (word 0 4)
               (word 0 4) (word 1 4) (word (1+ (length abbr)) 4)
               (word offset-seconds 4) (octet 0) (octet 0)
               (loop for b across abbr do (octet b))
               (octet 0)))
        (block-v #\2)
        (block-v #\2)
        (octet 10) (octet 10)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun check (expected actual)
  (assert (equal expected actual) () "Expected ~S~%but got ~S" expected actual))

(defun run ()
  (let* ((old-bytes (fixed-offset-tzif (* 2 3600) "EET"))
         (new-bytes (fixed-offset-tzif (* 3 3600) "EET"))
         (old-zone (parse-tzif old-bytes :name "Asia/Amman"))
         (new-zone (parse-tzif new-bytes :name "Asia/Amman"))
         (invite (format nil "BEGIN:VCALENDAR~%VERSION:2.0~%PRODID:-//Local//Tests//EN~%METHOD:REQUEST~%BEGIN:VEVENT~%UID:amman-standup@example.test~%DTSTAMP:20260201T090000Z~%SEQUENCE:0~%ORGANIZER:mailto:ann@example.test~%SUMMARY:Monthly standup~%DTSTART;TZID=Asia/Amman:20260130T090000~%DTEND;TZID=Asia/Amman:20260130T100000~%RRULE:FREQ=MONTHLY;BYDAY=-1FR;COUNT=4~%END:VEVENT~%END:VCALENDAR~%"))
         (cancel-second (format nil "BEGIN:VCALENDAR~%VERSION:2.0~%PRODID:-//Local//Tests//EN~%METHOD:CANCEL~%BEGIN:VEVENT~%UID:amman-standup@example.test~%DTSTAMP:20260210T090000Z~%SEQUENCE:1~%ORGANIZER:mailto:ann@example.test~%RECURRENCE-ID;TZID=Asia/Amman:20260227T090000~%END:VEVENT~%END:VCALENDAR~%"))
         (utc (find-zone "UTC"))
         (from (fixed-instant (fixed-date 2026 1 1)))
         (to (fixed-instant (fixed-date 2026 5 1))))
    ;; 1. As-of projection across a time-zone rule change on the exact same payload.
    (let* ((feb-rules (lambda (name) (when (string= name "Asia/Amman") old-zone)))
           (may-rules (lambda (name) (when (string= name "Asia/Amman") new-zone)))
           (before (project-as-of (list invite) from to utc :zone-lookup feb-rules))
           (after (project-as-of (list invite) from to utc :zone-lookup may-rules))
           (replayed (project-as-of (list invite) from to utc :zone-lookup feb-rules)))
      (check 4 (length before))
      (check 4 (length after))
      ;; 09:00 UTC+2 = 07:00 UTC under February rules; 09:00 UTC+3 = 06:00 UTC under May rules.
      (check (fixed-instant (fixed-date 2026 1 30) 7 0) (occurrence-start (first before)))
      (check (fixed-instant (fixed-date 2026 1 30) 6 0) (occurrence-start (first after)))
      ;; Kept February bytes reproduce the February projection exactly, even after rules change.
      (check (mapcar #'occurrence-start before) (mapcar #'occurrence-start replayed)))

    ;; 2. Scheduler thunk: early wake, clock rollback, cancellation and rule change.
    (let* ((now (fixed-instant (fixed-date 2026 1 30) 6 0))
           (current-payloads (list invite))
           (current-zone old-zone)
           (delivered-keys (make-hash-table :test #'equal))
           (sent nil)
           (thunk (make-reminder-thunk
                   :sources (lambda () current-payloads)
                   :viewer utc
                   :clock (lambda () now)
                   :lead 900
                   :window (* 40 86400)
                   :zone-lookup (lambda () (lambda (name) (when (string= name "Asia/Amman") current-zone)))
                   :delivered-p (lambda (key) (gethash key delivered-keys))
                   :record-delivered (lambda (key at) (setf (gethash key delivered-keys) at))
                   :deliver (lambda (occ key at) (push (list (occurrence-start occ) key at) sent))))
           (d1 (fixed-instant (fixed-date 2026 1 30) 6 45))
           (d2 (fixed-instant (fixed-date 2026 2 27) 6 45))
           (d3-old (fixed-instant (fixed-date 2026 3 27) 6 45))
           (d3-new (fixed-instant (fixed-date 2026 3 27) 5 45)))
      ;; Initial wake before D1: delivers nothing, returns D1.
      (check d1 (funcall thunk))
      (check 0 (length sent))
      ;; Clock rollback / early wake: still delivers nothing, returns same D1.
      (setf now (- d1 3600))
      (check d1 (funcall thunk))
      (check 0 (length sent))
      ;; Reach D1: delivers once and returns D2.
      (setf now d1)
      (check d2 (funcall thunk))
      (check 1 (length sent))
      ;; Clock rolls back before D1, wakes early, then crosses D1 again: ZERO duplicate delivery.
      (setf now (- d1 600))
      (check d2 (funcall thunk))
      (setf now d1)
      (check d2 (funcall thunk))
      (setf now (+ d1 60))
      (check d2 (funcall thunk))
      (check 1 (length sent))
      ;; Cancel the February meeting before D2: waking at D2 delivers nothing and jumps to D3.
      (setf current-payloads (list invite cancel-second)
            now d2)
      (check d3-old (funcall thunk))
      (check 1 (length sent))
      ;; Government changes time rule (+2 -> +3) before March meeting: recomputes D3-NEW from durable state.
      (setf current-zone new-zone
            now (fixed-instant (fixed-date 2026 3 27) 5 0))
      (check d3-new (funcall thunk))
      (check 1 (length sent))
      (setf now d3-new)
      (funcall thunk)
      (check 2 (length sent))
      (check (fixed-instant (fixed-date 2026 3 27) 6 0) (first (first sent)))))
  (format t "PASS: as-of time-rule projection, clock rollback and idempotent reminder delivery.~%"))
