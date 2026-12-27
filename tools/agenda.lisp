;;; sbcl --script tools/agenda.lisp ZONE FROM TO FILE.ics ...
;;; Shows meetings from calendar files, applied in the order given. Changes nothing.
(require :asdf)
(let ((*standard-output* *error-output*))
  (asdf:load-asd (merge-pathnames "../paren-chronos.asd" (truename *load-truename*)))
  (handler-bind ((warning #'muffle-warning))
    (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system "paren-chronos/icalendar"))))

(defpackage #:agenda (:use #:cl #:paren-chronos #:paren-chronos/zones #:paren-chronos/icalendar))
(in-package #:agenda)

(defun plain (text)
  "Text from an invitation, safe for a terminal."
  (substitute-if #\Space (lambda (c) (or (< (char-code c) 32) (<= 127 (char-code c) 159) (<= #x202A (char-code c) #x202E) (<= #x2066 (char-code c) #x2069))) (or text "")))

(defun day (text) (fixed-date (parse-integer text :end 4) (parse-integer text :start 5 :end 7) (parse-integer text :start 8)))

(defun label (zone instant &optional all-day)
  (multiple-value-bind (day hour minute second offset name) (zone-time zone instant)
    (declare (ignore second offset))
    (multiple-value-bind (y m d) (gregorian-date day)
      (format nil "~A ~4,'0D-~2,'0D-~2,'0D ~:[~2,'0D:~2,'0D ~A~;all day~]"
              (nth (1- (weekday day)) '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) y m d all-day hour minute name))))

(defun octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (when (> (file-length in) (* 4 1024 1024)) (error "This file is too large."))
    (let ((data (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence data in) data)))

(defun main (zone from to &rest files)
  (let ((zone (find-zone zone)) (agenda (make-agenda)) (trouble nil))
    (dolist (file files)
      (format t "~A~%" (file-namestring file))
      (handler-case
          (dolist (message (read-calendar (octets file)))
            (dolist (change (add-message agenda message))
              (when (eq :refused (change-kind change)) (setf trouble t))
              (format t "  ~(~A~): ~A~%" (change-kind change) (plain (change-what change)))))
        (error (c) (setf trouble t) (format t "  not read: ~A~%" (plain (princ-to-string c))))))
    (multiple-value-bind (found problems)
        (agenda-between agenda (day-start zone (day from)) (day-start zone (day to)) zone)
      (format t "~%")
      (dolist (o found)
        (format t "~A  ~A~@[, ~A~]~@[ (~A)~]~%" (label zone (occurrence-start o) (occurrence-all-day o)) (plain (occurrence-summary o))
                (when (occurrence-location o) (plain (occurrence-location o)))
                (case (occurrence-status o) (:normal nil)
                  (:moved (format nil "moved from ~A" (label zone (occurrence-original o) (occurrence-all-day o))))
                  (t (string-downcase (occurrence-status o)))))
        (dolist (note (occurrence-notes o)) (format t "    note: ~A~%" (plain note))))
      (dolist (problem problems) (setf trouble t) (format t "problem: ~A~%" (plain (problem-what problem)))))
    (finish-output)
    (sb-ext:exit :code (if trouble 1 0))))

(let ((args (rest sb-ext:*posix-argv*)))
  (if (< (length args) 4)
      (progn (format *error-output* "Usage: sbcl --script tools/agenda.lisp ZONE FROM TO FILE.ics ...~%") (sb-ext:exit :code 2))
      (let ((*standard-output* (sb-sys:make-fd-stream 1 :output t :buffering :full :external-format :utf-8)))
        (apply #'main args))))
