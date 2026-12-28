(in-package "ASDF")

(defsystem "ieee754"
  :description "IEEE 754 floating-point operations"
  :pathname "src/"
  :components ((:file "package")
               (:file "constants"
                :depends-on ("package"))
               (:file "port"
                :depends-on ("package"))
               (:file "ieee754"
                :depends-on ("package" "constants" "port")))
  :in-order-to ((test-op (test-op "ieee754/tests"))))

(defsystem "ieee754/tests"
  :description "Tests for ieee754"
  :depends-on ("ieee754" "fiveam")
  :pathname "tests/"
  :components ((:file "ieee754-tests"))
  :perform (test-op (o c)
             (uiop:symbol-call :fiveam :run!
                               (uiop:find-symbol* :ieee754-tests
                                                  :ieee754-tests))))


