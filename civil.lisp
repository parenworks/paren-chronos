(defpackage #:paren-chronos
  (:use #:cl)
  (:export #:fixed-day #:fixed-date #:gregorian-date #:weekday #:days-in-month
           #:iso-week-date #:fixed-iso-week #:nth-weekday #:add-months))

(in-package #:paren-chronos)

(deftype civil-year () '(integer 1 9999))
(deftype fixed-day () '(integer 1 3652059))

(defun days-before-year (year)
  (let ((n (1- year)))
    (+ (* n 365) (floor n 4) (- (floor n 100)) (floor n 400))))

(defun days-in-month (year month)
  (check-type year civil-year)
  (check-type month (integer 1 12))
  (case month
    (2 (if (and (zerop (mod year 4))
                (or (plusp (mod year 100)) (zerop (mod year 400)))) 29 28))
    ((4 6 9 11) 30)
    (otherwise 31)))

(defun fixed-date (year month day)
  "Proleptic Gregorian date to day number, with 0001-01-01 = 1."
  (let ((last (days-in-month year month)))
    (unless (and (integerp day) (<= 1 day last))
      (error 'type-error :datum day :expected-type `(integer 1 ,last))))
  (+ (days-before-year year) day
     (loop for m from 1 below month sum (days-in-month year m))))

(defun gregorian-date (fixed)
  "Return Gregorian year, month and day as three values."
  (check-type fixed fixed-day)
  (let ((lo 1) (hi 10000))
    ;; Find the last year whose preceding days do not include FIXED.
    (loop for mid = (floor (+ hi lo) 2) while (> (- hi lo) 1)
          do (if (< (days-before-year mid) fixed) (setf lo mid) (setf hi mid)))
    (loop with day = (- fixed (days-before-year lo))
          for month from 1 for size = (days-in-month lo month)
          when (<= day size) return (values lo month day)
          do (decf day size))))

(defun weekday (fixed)
  "ISO weekday: Monday = 1, Sunday = 7."
  (check-type fixed fixed-day)
  (1+ (mod (1- fixed) 7)))

(defun week-one (year)
  ;; Monday of the week containing January 4. Also works for the end sentinel.
  (let ((jan4 (+ (days-before-year year) 4)))
    (- jan4 (mod (1- jan4) 7))))

(defun iso-week-date (fixed)
  "Return ISO week-year, week number and weekday as three values."
  (let* ((year (gregorian-date fixed))
         (wy (cond ((< fixed (week-one year)) (1- year))
                   ((>= fixed (week-one (1+ year))) (1+ year))
                   (t year))))
    (values wy (1+ (floor (- fixed (week-one wy)) 7)) (weekday fixed))))

(defun fixed-iso-week (year week day)
  "Reject nonexistent week 53 and results outside the civil range."
  (check-type year civil-year)
  (check-type week (integer 1 53))
  (check-type day (integer 1 7))
  (let ((fixed (+ (week-one year) (* 7 (1- week)) (1- day))))
    (when (>= fixed (week-one (1+ year)))
      (error "No week ~D in ISO week-year ~D." week year))
    (check-type fixed fixed-day)
    fixed))

(defun nth-weekday (year month n weekday)
  "Nth ISO weekday of MONTH, counting backwards for negative N. NIL if absent."
  (check-type n (or (integer -5 -1) (integer 1 5)))
  (check-type weekday (integer 1 7))
  (let* ((first (fixed-date year month 1))
         (last (+ first (1- (days-in-month year month))))
         (candidate (if (plusp n)
                        (+ first (mod (- weekday (weekday first)) 7) (* 7 (1- n)))
                        (- last (mod (- (weekday last) weekday) 7) (* 7 (1- (- n)))))))
    (when (<= first candidate last) candidate)))

(defun add-months (fixed months &key (missing :error))
  "Shift from the original date. If its day is absent, :ERROR, :SKIP or :CLAMP."
  (check-type months integer)
  (check-type missing (member :error :skip :clamp))
  (multiple-value-bind (y m d) (gregorian-date fixed)
    (multiple-value-bind (delta index) (floor (+ (1- m) months) 12)
      (let* ((year (+ y delta)) (month (1+ index)) (last (days-in-month year month)))
        (cond ((<= d last) (fixed-date year month d))
              ((eq missing :skip) nil)
              ((eq missing :clamp) (fixed-date year month last))
              (t (error "Day ~D does not exist in ~D/~D." d year month)))))))
