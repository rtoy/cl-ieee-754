(in-package "ASDF")

(defsystem "ieee754"
  :description "IEEE 754 floating-point operations"
  :pathname "src/"
  :components ((:file "package")
               (:file "util"
                      :depends-on ("package"))
               (:file "ieee754"
                :depends-on ("package" "util")))
  :in-order-to ((test-op (test-op "ieee754/tests"))))

(defsystem "ieee754/tests"
  :description "Tests for ieee754"
  :depends-on ("ieee754" "try")
  :pathname "tests/"
  :components ((:file "ieee754-tests"))
  :perform (test-op (o c)
             (uiop:symbol-call :ieee754-tests :run-tests)))


