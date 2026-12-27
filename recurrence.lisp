(defpackage #:paren-chronos/recurrence
  (:use #:cl #:paren-chronos)
  (:export #:occurrences))

(in-package #:paren-chronos/recurrence)

(defun occurrences (start frequency end &key (interval 1) count until (from start)
                                         (limit 10000) exclude ordinal)
  "Collect date-only occurrences in [FROM, END). COUNT includes START and is
applied before EXCLUDE; UNTIL is inclusive. Missing month days are skipped.
Monthly ORDINAL selects the Nth occurrence of START's weekday in the month.
LIMIT bounds the periods examined, including skipped and filtered periods."
  (check-type start fixed-day)
  (check-type from fixed-day)
  (check-type end (integer 1 3652060))
  (check-type frequency (member :daily :weekly :monthly :yearly))
  (check-type interval (integer 1 *))
  (check-type limit (integer 1 *))
  (check-type until (or null fixed-day))
  (check-type count (or null (integer 1 *)))
  (when (and count until) (error "Choose either COUNT or UNTIL."))
  (when ordinal
    (check-type ordinal (or (integer -5 -1) (integer 1 5)))
    (multiple-value-bind (year month) (gregorian-date start)
      (unless (and (eq frequency :monthly)
                   (eql start (nth-weekday year month ordinal (weekday start))))
        (error "Monthly ordinal does not match the start date."))))
  (when (> from end) (error "Reversed date window."))
  (when (= from end) (return-from occurrences nil))
  (let ((stop (min end (if until (1+ until) end)))
        (exceptions (make-hash-table))
        (step (* interval (ecase frequency ((:daily :monthly) 1) (:weekly 7) (:yearly 12)))))
    (dolist (fixed exclude)
      (check-type fixed fixed-day)
      (setf (gethash fixed exceptions) t))
    (when (>= start stop) (return-from occurrences nil))
    (flet ((month-index (d)
             (multiple-value-bind (year month) (gregorian-date d)
               (+ (* year 12) month))))
      (let* ((months (member frequency '(:monthly :yearly)))
             (span (if months
                       (- (month-index (1- stop)) (month-index start))
                       (- (1- stop) start)))
             (anchor (when ordinal (1+ (- start (nth-value 2 (gregorian-date start)))))))
        (loop with seen = 0 with day
              for offset from 0 to span by step
              for examined from 0
              until (and count (= seen count))
              do (when (>= examined limit) (error "Recurrence period limit exceeded."))
                 (setf day (cond (ordinal
                                  (multiple-value-bind (y m) (gregorian-date (add-months anchor offset))
                                    (nth-weekday y m ordinal (weekday start))))
                                 (months (add-months start offset :missing :skip))
                                 (t (+ start offset))))
              when day do (incf seen)
              when (and day (<= from day) (< day stop) (not (gethash day exceptions)))
                collect day)))))
