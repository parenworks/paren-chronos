(asdf:defsystem "paren-chronos"
  :description "Civil dates and ISO week dates on an integer day axis"
  :author "Glenn Thompson"
  :license "MIT"
  :version "0.0.2"
  :components ((:file "civil"))
  :in-order-to ((test-op (test-op "paren-chronos/tests"))))

(asdf:defsystem "paren-chronos/recurrence"
  :license "MIT"
  :depends-on ("paren-chronos")
  :components ((:file "recurrence")))

;; Copied unmodified from aion/tz. MIT, Copyright (c) 2026 Bob Calco. See NOTICES.org.
(asdf:defsystem "paren-chronos/aion-tz"
  :license "MIT"
  :pathname "vendor/aion-tz"
  :serial t
  :components ((:file "packages") (:file "tz")))

(asdf:defsystem "paren-chronos/zones"
  :license "MIT"
  :description "Clock times in named time zones"
  :depends-on ("paren-chronos" "paren-chronos/aion-tz")
  :components ((:file "zones")))

(asdf:defsystem "paren-chronos/tests"
  :license "MIT"
  :depends-on ("paren-chronos/recurrence" "paren-chronos/zones")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (uiop:symbol-call :paren-chronos/tests :run)))
