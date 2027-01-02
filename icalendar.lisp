(defpackage #:paren-chronos/icalendar
  (:use #:cl #:paren-chronos #:paren-chronos/rules #:paren-chronos/zones)
  (:export #:read-calendar #:message #:message-method #:message-events #:message-problems #:message-octets
           #:make-agenda #:add-message #:agenda-between
           #:change #:change-kind #:change-uid #:change-what
           #:occurrence #:occurrence-uid #:occurrence-status #:occurrence-summary #:occurrence-location
           #:occurrence-start #:occurrence-end #:occurrence-original #:occurrence-all-day #:occurrence-notes
           #:problem #:problem-uid #:problem-what))

(in-package #:paren-chronos/icalendar)

;;; Reads calendar files (RFC 5545) and scheduling messages (RFC 5546) without
;;; sending, fetching or storing anything. An event that cannot be shown exactly
;;; is reported as a problem and left out. It is never simplified.

(defparameter *octet-limit* (* 4 1024 1024))
(defparameter *event-limit* 5000)
(defconstant +zone-years+ 2100 "Supplied time zones are worked out to the end of this year.")

(defstruct problem uid what)
(defstruct change kind uid what)
(defstruct message method events problems octets)
(defstruct property name parameters value)
(defstruct component name properties children)
(defstruct event uid sequence stamp organizer start end-of days seconds rule until extra original key
  excluded-keys summary location cancelled)
(defstruct occurrence uid status summary location start end original all-day notes)

;;; KIND is :DATE, :FLOATING, :UTC or :ZONED. A date has no clock time.
(defstruct moment kind day (clock 0) zone name supplied)

(defun invalid (control &rest args) (error "~?" control args))

;;; Text

(defun unfold (octets)
  "Join folded lines before decoding, because a fold can fall inside a character."
  (let ((out (make-array (length octets) :element-type '(unsigned-byte 8) :fill-pointer 0)) (lines nil) (n (length octets)))
    (flet ((finish ()
             (when (plusp (length out))
               (push (sb-ext:octets-to-string (coerce out '(simple-array (unsigned-byte 8) (*))) :external-format '(:utf-8 :replacement nil)) lines))
             (setf (fill-pointer out) 0)))
      (loop with i = 0 while (< i n)
            do (let* ((break (cond ((and (= 13 (aref octets i)) (< (1+ i) n) (= 10 (aref octets (1+ i)))) 2)
                                   ((= 10 (aref octets i)) 1))))
                 (cond ((null break) (vector-push (aref octets i) out) (incf i))
                       ((and (< (+ i break) n) (member (aref octets (+ i break)) '(32 9))) (incf i (1+ break)))
                       (t (finish) (incf i break)))))
      (finish))
    (nreverse lines)))

(defun unescape (text)
  (with-output-to-string (out)
    (loop with escaped for c across text
          do (cond (escaped (write-char (if (member c '(#\n #\N)) #\Newline c) out) (setf escaped nil))
                   ((char= c #\\) (setf escaped t))
                   (t (write-char c out))))))

(defun parse-line (line)
  "NAME;PARAMETER=\"VALUE\":VALUE. Colons and semicolons may appear inside quotes."
  (let ((cuts nil) (quoted nil))
    (loop for c across line for i from 0
          do (cond ((char= c #\") (setf quoted (not quoted)))
                   (quoted)
                   ((char= c #\;) (push i cuts))
                   ((char= c #\:) (push i cuts) (return))))
    (unless (and cuts (char= #\: (char line (first cuts)))) (invalid "A line has no value: ~S" (subseq line 0 (min 60 (length line)))))
    (let* ((colon (first cuts)) (cuts (reverse cuts)))
      (make-property
       :name (string-upcase (subseq line 0 (first cuts)))
       :parameters (loop for (start end) on cuts while end
                         collect (let* ((part (subseq line (1+ start) end)) (equals (position #\= part)))
                                   (unless equals (invalid "Bad parameter ~S." part))
                                   (cons (string-upcase (subseq part 0 equals)) (string-trim "\"" (subseq part (1+ equals))))))
       :value (subseq line (1+ colon))))))

(defun components (lines)
  (let ((stack (list (make-component :name "ROOT"))) (depth 0))
    (dolist (line lines)
      (let* ((property (parse-line line)) (name (property-name property)))
        (cond ((string= name "BEGIN")
               (when (> (incf depth) 6) (invalid "Components are nested too deeply."))
               (push (make-component :name (string-upcase (property-value property))) stack))
              ((string= name "END")
               (let ((done (pop stack)))
                 (unless (and stack (string-equal (property-value property) (component-name done)))
                   (invalid "END:~A does not match." (property-value property)))
                 (decf depth)
                 (setf (component-properties done) (nreverse (component-properties done))
                       (component-children done) (nreverse (component-children done)))
                 (push done (component-children (first stack)))))
              ((rest stack) (push property (component-properties (first stack))))
              (t (invalid "Text outside a calendar.")))))
    (when (rest stack) (invalid "The calendar ends early, inside ~A." (component-name (first stack))))
    (nreverse (component-children (first stack)))))

(defun all (component name)
  (remove name (component-properties component) :key #'property-name :test-not #'string=))

(defun one (component name)
  (let ((found (all component name)))
    (when (rest found) (invalid "~A appears more than once." name))
    (first found)))

(defun text-of (component name)
  (let ((property (one component name))) (when property (unescape (property-value property)))))

(defun parameter (property name) (cdr (assoc name (property-parameters property) :test #'string=)))

;;; Values

(defun digits (text start end)
  (unless (and (<= end (length text)) (every #'digit-char-p (subseq text start end))) (invalid "Bad date or time ~S." text))
  (parse-integer text :start start :end end))

(defun clock-parts (clock)
  (values (floor clock 3600) (mod (floor clock 60) 60) (mod clock 60)))

(defun parse-moment (text tzid zones)
  "ZONES finds a time zone from its name in this calendar."
  (let ((size (length text)))
    (unless (or (= size 8) (and (member size '(15 16)) (char= #\T (char text 8)) (or (= size 15) (char= #\Z (char text 15)))))
      (invalid "Bad date or time ~S." text))
    (let ((day (handler-case (fixed-date (digits text 0 4) (digits text 4 6) (digits text 6 8))
                 (type-error () (invalid "~S is not a real date." text)))))
      (if (= size 8)
          (make-moment :kind :date :day day)
          (let ((hour (digits text 9 11)) (minute (digits text 11 13)) (second (digits text 13 15)))
            (unless (and (< hour 24) (< minute 60) (<= second 60)) (invalid "Bad time ~S." text))
            (let ((clock (+ (* 3600 hour) (* 60 minute) (min second 59))))
              (cond ((= size 16) (make-moment :kind :utc :day day :clock clock))
                    (tzid (multiple-value-bind (zone supplied) (funcall zones tzid)
                            (make-moment :kind :zoned :day day :clock clock :zone zone :name tzid :supplied supplied)))
                    (t (make-moment :kind :floating :day day :clock clock)))))))))

(defun moments (property zones)
  (when (equalp (parameter property "VALUE") "PERIOD") (unsupported "extra dates given as periods"))
  (loop for text in (paren-chronos/rules::split (property-value property) #\,)
        collect (parse-moment text (parameter property "TZID") zones)))

(defun moment-of (property zones)
  (let ((found (moments property zones)))
    (when (rest found) (invalid "~A has more than one value." (property-name property)))
    (first found)))

(defun moment-instant (moment viewer)
  "Dates and floating times belong to VIEWER's zone."
  (let ((day (moment-day moment)))
    (multiple-value-bind (hour minute second) (clock-parts (moment-clock moment))
      (ecase (moment-kind moment)
        (:date (values (zone-instant viewer day 0 0 :skipped :change)))
        (:floating (values (zone-instant viewer day hour minute :second second)))
        (:utc (fixed-instant day hour minute second))
        (:zoned
         (when (and (moment-supplied moment) (> (gregorian-date day) +zone-years+))
           (unsupported "times after ~D in a time zone the invitation supplied" +zone-years+))
         (values (zone-instant (moment-zone moment) day hour minute :second second)))))))

(defun identity-of (moment)
  "What makes a start time the same one, however it was written."
  (ecase (moment-kind moment)
    (:date (list :date (moment-day moment)))
    (:floating (list :floating (moment-day moment) (moment-clock moment)))
    ((:utc :zoned) (list :at (moment-instant moment nil)))))

(defun on-day (moment day)
  (let ((copy (copy-moment moment))) (setf (moment-day copy) day) copy))

(defun parse-duration (text)
  "Whole days and exact seconds: P1W, P2D, PT1H30M, P1DT2H."
  (let ((i 0) (days 0) (seconds 0) (timed nil) (units nil))
    (when (char= #\+ (char text 0)) (incf i))
    (unless (and (< (1+ i) (length text)) (char= #\P (char text i))) (invalid "Bad duration ~S." text))
    (incf i)
    (loop while (< i (length text))
          do (if (and (not timed) (char= #\T (char text i)))
                 (setf timed t i (1+ i))
                 (multiple-value-bind (n next) (parse-integer text :start i :junk-allowed t)
                   (unless (and n (<= 0 n 100000) (< next (length text))) (invalid "Bad duration ~S." text))
                   (let ((unit (char text next)))
                     (push unit units)
                     (cond ((and (not timed) (char= unit #\W)) (incf days (* 7 n)))
                           ((and (not timed) (char= unit #\D)) (incf days n))
                           ((and timed (char= unit #\H)) (incf seconds (* 3600 n)))
                           ((and timed (char= unit #\M)) (incf seconds (* 60 n)))
                           ((and timed (char= unit #\S)) (incf seconds n))
                           (t (invalid "Bad duration ~S." text))))
                   (setf i (1+ next)))))
    (unless units (invalid "Bad duration ~S." text))
    (values days seconds)))

;;; Time zones supplied by the invitation

(defun parse-offset (text)
  (unless (and (member (length text) '(5 7)) (find (char text 0) "+-")) (invalid "Bad UTC offset ~S." text))
  (* (if (char= #\- (char text 0)) -1 1)
     (+ (* 3600 (digits text 1 3)) (* 60 (digits text 3 5)) (if (= 7 (length text)) (digits text 5 7) 0))))

(defun observance-changes (part)
  "Each change of clocks this part of a VTIMEZONE describes: instant, offset before, offset after."
  (flet ((need (name) (or (one part name) (invalid "A time zone has no ~A." name)))
         (no-zone (name) (declare (ignore name)) (invalid "A time zone cannot refer to another.")))
    (let* ((before (parse-offset (property-value (need "TZOFFSETFROM"))))
           (after (parse-offset (property-value (need "TZOFFSETTO"))))
           (start (moment-of (need "DTSTART") #'no-zone)) (rule-text (one part "RRULE"))
           (rule (when rule-text (parse-rule (property-value rule-text))))
           (until (when (and rule (rule-until rule)) (moment-instant (parse-moment (rule-until rule) nil #'no-zone) nil))))
      (unless (eq :floating (moment-kind start)) (invalid "A time zone must start at a local time."))
      (flet ((at (moment) (multiple-value-bind (h m s) (clock-parts (moment-clock moment))
                            (- (fixed-instant (moment-day moment) h m s) before))))
        (loop for moment in (append (if rule
                                        (loop for day in (rule-days rule (moment-day start) (fixed-date (1+ +zone-years+) 1 1))
                                              collect (on-day start day))
                                        (list start))
                                    (loop for extra in (all part "RDATE") append (moments extra #'no-zone)))
              for instant = (at moment)
              when (or (null until) (<= instant until)) collect (list instant before after))))))

(defun supplied-zone (component)
  "Build a zone from VTIMEZONE as a zone file, so one reader handles both."
  (let* ((parts (remove-if-not (lambda (c) (member (component-name c) '("STANDARD" "DAYLIGHT") :test #'string=)) (component-children component)))
         (changes (remove-duplicates (sort (loop for part in parts append (observance-changes part)) #'< :key #'first) :key #'first)))
    (unless changes (invalid "A supplied time zone is empty."))
    (let* ((offsets (remove-duplicates (cons (second (first changes)) (mapcar #'third changes)) :from-end t))
           (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer t)))
      (when (> (length offsets) 250) (invalid "A supplied time zone has too many offsets."))
      (labels ((octet (n) (vector-push-extend n out))
               (word (n size) (loop for shift from (* 8 (1- size)) downto 0 by 8 do (octet (ldb (byte 8 shift) n))))
               (header (times types)
                 (map nil (lambda (c) (octet (char-code c))) "TZif2")
                 (loop repeat 15 do (octet 0))
                 (dolist (n (list 0 0 0 times types 1)) (word n 4))))
        (header 0 1) (loop repeat 7 do (octet 0))
        (header (length changes) (length offsets))
        (dolist (change changes) (word (- (first change) 2208988800) 8))
        (dolist (change changes) (octet (position (third change) offsets)))
        (dolist (offset offsets) (word offset 4) (octet 0) (octet 0))
        (octet 0) (octet 10) (octet 10))
      (parse-tzif (coerce out '(simple-array (unsigned-byte 8) (*)))
                  :name (or (text-of component "TZID") (invalid "A supplied time zone has no name."))))))

(defun system-zone (name)
  "The computer's zone for NAME. Some programs put a prefix before the usual name."
  (loop for start = 0 then (1+ slash)
        for zone = (handler-case (find-zone (subseq name start)) (error () nil))
        for slash = (position #\/ name :start start)
        when zone return zone
        while slash))

(defun zone-finder (calendar &optional (lookup #'system-zone))
  (let ((supplied (remove "VTIMEZONE" (component-children calendar) :key #'component-name :test-not #'string=)) (known nil))
    (lambda (name)
      (let ((entry (or (assoc name known :test #'string=)
                       (let ((component (find name supplied :key (lambda (c) (text-of c "TZID")) :test #'equal)))
                         (first (push (if component
                                          (list name (supplied-zone component) t)
                                          (list name (or (funcall lookup name) (unsupported "the time zone ~S, which is not described" name)) nil))
                                      known))))))
        (values (second entry) (third entry))))))

;;; Events

(defun parse-event (component method zones)
  (flet ((value (name) (let ((p (one component name))) (when p (property-value p))))
         (when-is (name) (let ((p (one component name))) (when p (moment-of p zones)))))
    ;; Identities are worked out here so that a time out of range is this event's problem.
    (let* ((uid (or (text-of component "UID") (invalid "An event has no UID.")))
           (cancelled (or (equal method "CANCEL") (equalp (value "STATUS") "CANCELLED")))
           (start (when-is "DTSTART")) (end (when-is "DTEND")) (duration (value "DURATION"))
           (original-line (one component "RECURRENCE-ID")) (original (when-is "RECURRENCE-ID"))
           (rules (all component "RRULE")) (rule nil) (until nil) (days nil) (seconds nil))
      (when (zerop (length uid)) (invalid "An event has an empty UID."))
      (when (and original-line (parameter original-line "RANGE")) (unsupported "a change to one meeting and all that follow"))
      (when (all component "EXRULE") (unsupported "a rule for excluded dates"))
      (when (rest rules) (unsupported "more than one repeating rule"))
      (unless (or start cancelled) (invalid "An event has no start."))
      (when (and end duration) (invalid "An event has both an end and a duration."))
      (when duration
        (multiple-value-setq (days seconds) (parse-duration duration))
        (when (and start (eq :date (moment-kind start)) (plusp seconds)) (invalid "An all-day event has a duration in hours.")))
      (when (and start end)
        (unless (eq (eq :date (moment-kind start)) (eq :date (moment-kind end))) (invalid "The start and end are different kinds of time."))
        (unless (eq (eq :floating (moment-kind start)) (eq :floating (moment-kind end))) (invalid "Only one of the start and end has a time zone.")))
      (when rules
        (when original (invalid "A single changed meeting cannot repeat."))
        (setf rule (parse-rule (property-value (first rules))))
        (when (rule-until rule) (setf until (parse-moment (rule-until rule) nil zones))
          (when (and start (eq :date (moment-kind start)) (not (eq :date (moment-kind until)))) (invalid "The rule's last date has the wrong form."))))
      (when (and start (eq :zoned (moment-kind start))) (identity-of start))
      (make-event :uid uid :sequence (let ((text (value "SEQUENCE"))) (if text (parse-integer text) 0))
                  :stamp (let ((stamp (when-is "DTSTAMP"))) (if (and stamp (eq :utc (moment-kind stamp))) (moment-instant stamp nil) 0))
                  :organizer (let ((who (value "ORGANIZER"))) (when who (string-downcase who)))
                  :start start :end-of end :days days :seconds seconds :rule rule :until until :original original :key (when original (identity-of original))
                  :extra (loop for p in (all component "RDATE") append (moments p zones))
                  :excluded-keys (loop for p in (all component "EXDATE") append (mapcar #'identity-of (moments p zones)))
                  :summary (text-of component "SUMMARY") :location (text-of component "LOCATION") :cancelled cancelled))))

(defun read-calendar (source &key (zone-lookup #'system-zone))
  "Read SOURCE, octets or a string, into messages: one for each VCALENDAR. Events that
cannot be read exactly become problems. Signals an error if the file itself is broken.
ZONE-LOOKUP maps a TZID string to a zone (defaulting to the host's current zone files);
pass a lookup backed by PARSE-TZIF on kept bytes to reproduce an earlier rule set."
  (let ((octets (if (stringp source) (sb-ext:string-to-octets source :external-format :utf-8)
                    (coerce source '(simple-array (unsigned-byte 8) (*))))))
    (when (> (length octets) *octet-limit*) (invalid "This calendar is too large."))
    (let* ((octets (if (and (> (length octets) 2) (equalp (subseq octets 0 3) #(239 187 191))) (subseq octets 3) octets))
           (calendars (components (unfold octets))) (count 0))
      (unless calendars (invalid "There is no calendar here."))
      (loop for calendar in calendars
            unless (string= "VCALENDAR" (component-name calendar)) do (invalid "Expected a calendar, found ~A." (component-name calendar))
            collect (let* ((method (let ((m (text-of calendar "METHOD"))) (when m (string-upcase m))))
                           (scale (text-of calendar "CALSCALE")) (zones (zone-finder calendar zone-lookup)) (events nil) (problems nil))
                      (when (and scale (string-not-equal scale "GREGORIAN")) (unsupported "the ~A calendar" scale))
                      (dolist (child (component-children calendar))
                        (cond ((string= "VTIMEZONE" (component-name child)))
                              ((string= "VEVENT" (component-name child))
                               (when (> (incf count) *event-limit*) (invalid "This calendar has too many events."))
                               (handler-case (push (parse-event child method zones) events)
                                 (error (c) (push (make-problem :uid (ignore-errors (text-of child "UID")) :what (princ-to-string c)) problems))))
                              (t (push (make-problem :uid (ignore-errors (text-of child "UID"))
                                                     :what (format nil "Not an event, so not shown: ~A" (component-name child))) problems))))
                      (make-message :method method :events (nreverse events) :problems (nreverse problems) :octets octets))))))

;;; Agenda: the newest version of each event

(defstruct series master (changed (make-hash-table :test #'equal)) organizer doubt)

(defun make-agenda () (make-hash-table :test #'equal))

(defun newer-p (new old)
  "By SEQUENCE, then DTSTAMP. The same version sent again is not newer, unless the
sender changed the event without giving it a new version."
  (or (null old) (> (event-sequence new) (event-sequence old))
      (and (= (event-sequence new) (event-sequence old))
           (or (> (event-stamp new) (event-stamp old))
               (and (= (event-stamp new) (event-stamp old)) (not (equalp new old))
                    (not (and (event-cancelled new) (event-cancelled old))))))))

(defun add-message (agenda message)
  "Apply MESSAGE and return a list of changes. Older versions and other people's
edits are reported, not applied."
  (let ((changes nil) (method (message-method message)))
    (labels ((note (kind uid control &rest args) (push (make-change :kind kind :uid uid :what (format nil "~?" control args)) changes))
             (doubt (uid what) (let ((series (and uid (gethash uid agenda)))) (when series (setf (series-doubt series) what)))))
      (dolist (problem (message-problems message))
        (note :refused (problem-uid problem) "~A" (problem-what problem))
        (doubt (problem-uid problem) (format nil "A later message could not be read: ~A" (problem-what problem))))
      (cond
        ((equal method "ADD")
         (dolist (event (message-events message))
           (note :refused (event-uid event) "Messages that add meetings to a series are not supported.")
           (doubt (event-uid event) "A later message adds meetings that are not shown.")))
        ((not (member method '(nil "PUBLISH" "REQUEST" "CANCEL") :test #'equal))
         (dolist (event (message-events message)) (note :ignored (event-uid event) "A ~A does not change the event." method)))
        (t
         ;; Whole events first, so changes to single meetings land on the right version.
         (dolist (event (stable-sort (copy-list (message-events message)) #'< :key (lambda (e) (if (event-original e) 1 0))))
           (let* ((uid (event-uid event)) (series (or (gethash uid agenda) (make-series :organizer (event-organizer event)))))
             (cond
               ((and (gethash uid agenda) (series-organizer series) (not (equal (event-organizer event) (series-organizer series))))
                (note :refused uid "This change is from ~A, not the organiser." (or (event-organizer event) "someone unnamed")))
               ((event-original event)
                (let* ((key (event-key event)) (old (gethash key (series-changed series))) (master (series-master series)))
                  (cond ((or (not (newer-p event old)) (and master (< (event-sequence event) (event-sequence master))))
                         (note :ignored uid "An older version of one meeting, or one already seen."))
                        (t (setf (gethash key (series-changed series)) event (gethash uid agenda) series)
                           (note (if (event-cancelled event) :cancelled :updated) uid "One meeting.")))))
               ((not (newer-p event (series-master series))) (note :ignored uid "An older version, or one already seen."))
               ((and (event-cancelled event) (null (event-start event)) (null (series-master series)))
                (setf (series-master series) event (gethash uid agenda) series)
                (note :cancelled uid "Cancelled before any invitation arrived."))
               (t
                (let ((old (series-master series)))
                  ;; A cancellation may leave the times out, so keep them to show what was cancelled.
                  (when (and old (event-cancelled event))
                    (let ((copy (copy-event old)))
                      (setf (event-cancelled copy) t (event-sequence copy) (event-sequence event) (event-stamp copy) (event-stamp event) event copy)))
                  (loop for key being the hash-keys of (series-changed series) using (hash-value change)
                        when (< (event-sequence change) (event-sequence event))
                          do (remhash key (series-changed series))
                             (unless (event-cancelled event) (note :replaced uid "The new version replaces an earlier change to one meeting.")))
                  (setf (series-master series) event (series-doubt series) nil (gethash uid agenda) series)
                  (note (cond ((event-cancelled event) :cancelled) (old :updated) (t :added)) uid "~A" (or (event-summary event) "Untitled"))))))))))
    (nreverse changes)))

(defun event-end (event start viewer)
  "The instant EVENT ends when it starts at the moment START."
  (let ((begins (moment-instant start viewer)) (own (event-start event)))
    (cond ((event-days event)
           (+ (if (zerop (event-days event)) begins (moment-instant (on-day start (+ (moment-day start) (event-days event))) viewer))
              (event-seconds event)))
          ((null (event-end-of event)) (if (eq :date (moment-kind start)) (moment-instant (on-day start (1+ (moment-day start))) viewer) begins))
          ((eq :date (moment-kind start))
           (moment-instant (on-day start (+ (moment-day start) (- (moment-day (event-end-of event)) (moment-day own)))) viewer))
          (t (+ begins (- (moment-instant (event-end-of event) viewer) (moment-instant own viewer)))))))

(defun series-starts (event before viewer)
  "Every start of EVENT earlier than the instant BEFORE, with exclusions left in."
  (let* ((start (event-start event)) (rule (event-rule event)) (until (event-until event)) (notes nil)
         (last-day (min 3652059 (+ 2 (zone-time viewer before)))))
    (flet ((within-p (moment)
             (or (null until)
                 (case (moment-kind until)
                   (:date (<= (moment-day moment) (moment-day until)))
                   (:floating (or (< (moment-day moment) (moment-day until))
                                  (and (= (moment-day moment) (moment-day until)) (<= (moment-clock moment) (moment-clock until)))))
                   (t (<= (moment-instant moment viewer) (moment-instant until viewer)))))))
      (let ((starts (if rule
                        (multiple-value-bind (days irregular) (rule-days rule (moment-day start) (max last-day (1+ (moment-day start))))
                          (when irregular (push "The first meeting does not follow the repeating rule." notes))
                          (remove-if-not #'within-p (mapcar (lambda (day) (on-day start day)) days)))
                        (list start))))
        (dolist (extra (event-extra event))
          (unless (eq (eq :date (moment-kind extra)) (eq :date (moment-kind start))) (invalid "An extra date is a different kind of time."))
          (pushnew extra starts :key #'identity-of :test #'equal))
        (values starts notes)))))

(defun zone-notes (moment &optional (lookup #'system-zone))
  "Say when the invitation's own time zone rules give another time than LOOKUP's."
  (when (and (eq :zoned (moment-kind moment)) (moment-supplied moment))
    (let ((ours (funcall lookup (moment-name moment))) (copy (copy-moment moment)))
      (when ours
        (setf (moment-zone copy) ours)
        (unless (= (moment-instant copy nil) (moment-instant moment nil))
          (list (format nil "The invitation's rules for ~A give a different time from this computer's." (moment-name moment))))))))

(defun series-between (uid series from to viewer &optional (lookup #'system-zone))
  (let* ((master (series-master series)) (changed (series-changed series)) (used nil) (found nil) (problems nil)
         (cancelled-all (and master (event-cancelled master))))
    (labels ((show (event start status original notes)
               (let ((begins (moment-instant start viewer)) (ends (event-end event start viewer)))
                 (when (< ends begins) (invalid "A meeting ends before it starts."))
                 (when (and (< begins to) (or (> ends from) (and (= begins ends) (>= begins from))))
                   (push (make-occurrence :uid uid :status (if cancelled-all :cancelled status) :start begins :end ends
                                          :summary (or (event-summary event) (and master (event-summary master)))
                                          :location (event-location event) :all-day (eq :date (moment-kind start))
                                          :original (when original (moment-instant original viewer))
                                          :notes (append (when (series-doubt series) (list (series-doubt series))) notes (zone-notes start lookup)))
                         found))))
             (show-change (event original key)
               (push key used)
               (cond ((event-cancelled event)
                      (let ((source (if (event-start event) event (or master event))))
                        (show source (or original (event-original event)) :cancelled nil nil)))
                     (t (show event (event-start event) (if (equal key (identity-of (event-start event))) :changed :moved)
                              (event-original event) nil)))))
      (when (and master (event-start master))
        (let ((excluded (event-excluded-keys master))
              ;; A meeting moved into view may come from after the window, so look that far.
              (reach (reduce #'max (loop for e being the hash-values of changed collect (1+ (moment-instant (event-original e) viewer))) :initial-value to)))
          (multiple-value-bind (starts notes) (series-starts master reach viewer)
            (dolist (start starts)
              (let* ((key (identity-of start)) (change (gethash key changed)))
                (cond (change (show-change change start key))
                      ((member key excluded :test #'equal))
                      (t (show master start :normal nil notes))))))))
      (loop for key being the hash-keys of changed using (hash-value event)
            unless (member key used :test #'equal)
              do (push (make-problem :uid uid :what (if master "A change refers to a meeting that is not in the series."
                                                        "A change arrived without the rest of its series.")) problems)
                 (show-change event nil key)))
    (values found problems)))

(defun agenda-between (agenda from to viewer &key (zone-lookup #'system-zone))
  "Occurrences that overlap the instants FROM and TO, in order, and a list of problems.
Dates and floating times are read in the zone VIEWER. Cancelled meetings are included
with the status :CANCELLED. ZONE-LOOKUP is used to check supplied VTIMEZONE rules."
  (let ((found nil) (problems nil))
    (loop for uid being the hash-keys of agenda using (hash-value series)
          do (handler-case
                 (multiple-value-bind (new trouble) (series-between uid series from to viewer zone-lookup)
                   (setf found (append new found) problems (append trouble problems)))
               (error (c) (push (make-problem :uid uid :what (princ-to-string c)) problems))))
    (values (sort found (lambda (a b) (or (< (occurrence-start a) (occurrence-start b))
                                          (and (= (occurrence-start a) (occurrence-start b)) (string< (occurrence-uid a) (occurrence-uid b))))))
            problems)))
