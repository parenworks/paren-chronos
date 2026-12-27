(defpackage #:paren-chronos/zones
  (:use #:cl #:paren-chronos)
  (:import-from #:aion/tz #:find-zone #:parse-tzif #:zone-name)
  (:export #:find-zone #:parse-tzif #:zone-name
           #:zone-instant #:zone-time #:day-start #:fixed-instant))

(in-package #:paren-chronos/zones)

;;; An instant is a Common Lisp universal time. A zone comes from FIND-ZONE, or
;;; from PARSE-TZIF on kept zone file bytes to use the rules known at the time.

(defconstant +day-1900+ 693596 "The fixed day of 1900-01-01.")

(defun fixed-instant (fixed &optional (hour 0) (minute 0) (second 0))
  "The instant of a clock time in UTC."
  (check-type fixed fixed-day)
  (check-type hour (integer 0 23))
  (check-type minute (integer 0 59))
  (check-type second (integer 0 59))
  (+ (* 86400 (- fixed +day-1900+)) (* 3600 hour) (* 60 minute) second))

(defun zone-instant (zone fixed hour minute
                     &key (second 0) (skipped :before) (repeated :first))
  "The instant when ZONE's clocks show this time on day FIXED. The second value is
:UNIQUE, or :SKIPPED or :REPEATED when a change of clocks removed or repeated it.
The defaults follow RFC 5545, section 3.3.5. SKIPPED is :BEFORE to use the offset
from before the change, :CHANGE for the moment of the change, or :ERROR. REPEATED
is :FIRST, :SECOND or :ERROR."
  (check-type skipped (member :before :change :error))
  (check-type repeated (member :first :second :error))
  (let ((clock (fixed-instant fixed hour minute second)))
    (multiple-value-bind (year month day) (gregorian-date fixed)
      (multiple-value-bind (instant kind later)
          (aion/tz:zone-local-to-universal zone year month day hour minute second)
        (flet ((refuse (what)
                 (error "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D ~A in ~A."
                        year month day hour minute second what (zone-name zone))))
          (ecase kind
            (:unique (values instant :unique))
            (:gap (values (ecase skipped
                            (:before (- clock (aion/tz:zone-offset-at zone (1- instant))))
                            (:change instant)
                            (:error (refuse "is skipped")))
                          :skipped))
            (:overlap (values (ecase repeated
                                (:first instant)
                                (:second later)
                                (:error (refuse "happens twice")))
                              :repeated))))))))

(defun zone-time (zone instant)
  "ZONE's date and clock at INSTANT: fixed day, hour, minute, second, seconds east
of UTC and abbreviation."
  (check-type instant integer)
  (multiple-value-bind (offset abbreviation) (aion/tz:zone-offset-at zone instant)
    (multiple-value-bind (days seconds) (floor (+ instant offset) 86400)
      (let ((fixed (+ days +day-1900+)))
        (check-type fixed fixed-day)
        (values fixed (floor seconds 3600) (mod (floor seconds 60) 60) (mod seconds 60)
                offset abbreviation)))))

(defun day-start (zone fixed)
  "The first instant of day FIXED in ZONE, which is not always 00:00. NIL when the
zone skipped the whole day."
  (let ((instant (zone-instant zone fixed 0 0 :skipped :change)))
    (when (= fixed (zone-time zone instant)) instant)))
