(defsystem "cl-stack-tzdata"
  :version "2026.6.0.1"
  :description "IANA tzdb as a Lisp-loadable package (TZif + aliases + abbreviation index)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ()

  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "tzif")
               (:file "posix-tz")
               (:file "repository"))
  :in-order-to ((test-op (test-op "cl-stack-tzdata/tests"))))

(defsystem "cl-stack-tzdata/tests"
  :depends-on ("cl-stack-tzdata" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "tzif-test")
               (:file "repository-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))

(defsystem "cl-stack-tzdata/update"
  :description "Rebuild data/ from an IANA tzdb release (update workflow)"
  :depends-on ("cl-stack-tzdata"
               "cl-stack-pathlib"
               "cl-stack-ssl"
               "event-backend-libuv"
               "http2"
               "http-backend-async"
               "cl-stack-http"))
