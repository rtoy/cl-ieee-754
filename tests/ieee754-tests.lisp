(defpackage "IEEE754-TESTS"
  (:use "COMMON-LISP" "TRY" "CL-IEEE-754"))

(in-package "IEEE754-TESTS")


;;; Portability.  The infinities, trap masking, accrued exception
;;; flags and rounding mode are implementation-specific.

#+ecl
(progn
  (ffi:clines "#include <fenv.h>")
  (defun %fe-test-except ()
    (ffi:c-inline () () :int "fetestexcept(FE_ALL_EXCEPT)" :one-liner t))
  (defun %fe-save-flags ()
    (ffi:c-inline () () :int
      "{ fexcept_t f; fegetexceptflag(&f, FE_ALL_EXCEPT); @(return) = (int) f; }"))
  (defun %fe-restore-flags (flags)
    (ffi:c-inline (flags) (:int) :void
      "{ fexcept_t f = (fexcept_t) #0; fesetexceptflag(&f, FE_ALL_EXCEPT); }"))
  (defun %fe-clear-flags ()
    (ffi:c-inline () () :void "feclearexcept(FE_ALL_EXCEPT)" :one-liner t))
  (defun %fe-get-round ()
    (ffi:c-inline () () :int "fegetround()" :one-liner t))
  (defun %fe-set-round (mode)
    (ffi:c-inline (mode) (:int) :void "fesetround(#0)" :one-liner t))
  (defun %fe-round-constant (mode)
    (ecase mode
      (:nearest (ffi:c-inline () () :int "FE_TONEAREST" :one-liner t))
      (:zero (ffi:c-inline () () :int "FE_TOWARDZERO" :one-liner t))
      (:positive-infinity (ffi:c-inline () () :int "FE_UPWARD" :one-liner t))
      (:negative-infinity (ffi:c-inline () () :int "FE_DOWNWARD" :one-liner t))))
  (defun %fe-flag-names (flags)
    (loop for (name . bit)
            in (list (cons :invalid
                           (ffi:c-inline () () :int "FE_INVALID" :one-liner t))
                     (cons :divide-by-zero
                           (ffi:c-inline () () :int "FE_DIVBYZERO" :one-liner t))
                     (cons :overflow
                           (ffi:c-inline () () :int "FE_OVERFLOW" :one-liner t))
                     (cons :underflow
                           (ffi:c-inline () () :int "FE_UNDERFLOW" :one-liner t))
                     (cons :inexact
                           (ffi:c-inline () () :int "FE_INEXACT" :one-liner t)))
          when (logtest flags bit)
            collect name)))

(defparameter single-float-positive-infinity
  (cl-ieee-754::make-single-float #x7f800000))
(defparameter single-float-negative-infinity
  (cl-ieee-754::make-single-float (- #xff800000 (ash 1 32))))
(defparameter double-float-positive-infinity
  (cl-ieee-754::make-double-float #x7ff0000000000000))
(defparameter double-float-negative-infinity
  (cl-ieee-754::make-double-float (- #xfff0000000000000 (ash 1 64))))

(defmacro with-traps-masked ((&rest traps) &body body)
  #+cmucl
  `(ext:with-float-traps-masked ,traps
     ,@body)
  #+sbcl
  `(sb-int:with-float-traps-masked ,traps
     ,@body)
  #+ccl
  (let ((old (gensym)))
    `(let ((,old (ccl:get-fpu-mode)))
       (unwind-protect
            (progn
              (ccl:set-fpu-mode ,@(mapcan #'(lambda (trap)
                                              (list (if (eq trap :divide-by-zero)
                                                        :division-by-zero
                                                        trap)
                                                    nil))
                                          traps))
              ,@body)
         (apply #'ccl:set-fpu-mode ,old))))
  #+ecl
  (let ((old (gensym)))
    `(let ((,old (ext:trap-fpe 'last nil)))
       (unwind-protect
            (progn
              ,@(mapcar #'(lambda (trap)
                            `(ext:trap-fpe
                              ',(ecase trap
                                  (:invalid 'floating-point-invalid-operation)
                                  (:divide-by-zero 'division-by-zero)
                                  (:overflow 'floating-point-overflow)
                                  (:underflow 'floating-point-underflow)
                                  (:inexact 'floating-point-inexact))
                              nil))
                        traps)
              ,@body)
         (ext:trap-fpe ,old t)))))

(defmacro with-invalid-masked (&body body)
  `(with-traps-masked (:invalid)
     ,@body))

(defmacro with-failure-expected-on ((&rest features) &body body)
  "Expect failures in BODY on implementations with any of FEATURES."
  `(with-failure-expected ((if (uiop:featurep '(:or ,@features))
                               'failure
                               nil))
     ,@body))

(defun accrued-exceptions (thunk)
  "Call THUNK with the accrued exceptions cleared, and return the
  exceptions it accrued."
  #+cmucl
  (let ((saved (getf (ext:get-floating-point-modes) :accrued-exceptions)))
    (unwind-protect
         (progn
           (ext:set-floating-point-modes :accrued-exceptions '())
           (funcall thunk)
           (getf (ext:get-floating-point-modes) :accrued-exceptions))
      (ext:set-floating-point-modes :accrued-exceptions saved)))
  #+sbcl
  (let ((saved (getf (sb-int:get-floating-point-modes) :accrued-exceptions)))
    (unwind-protect
         (progn
           (sb-int:set-floating-point-modes :accrued-exceptions '())
           (funcall thunk)
           (getf (sb-int:get-floating-point-modes) :accrued-exceptions))
      (sb-int:set-floating-point-modes :accrued-exceptions saved)))
  #+ccl
  (let ((saved (ccl::%get-mxcsr-status)))
    (unwind-protect
         (progn
           (ccl::%set-mxcsr-status 0)
           (funcall thunk)
           (let ((status (ccl::%get-mxcsr-status)))
             (loop for (bit . name) in '((0 . :invalid)
                                         (1 . :denormalized-operand)
                                         (2 . :divide-by-zero)
                                         (3 . :overflow)
                                         (4 . :underflow)
                                         (5 . :inexact))
                   when (logbitp bit status)
                     collect name)))
      (ccl::%set-mxcsr-status saved)))
  #+ecl
  (let ((saved (%fe-save-flags)))
    (unwind-protect
         (progn
           (%fe-clear-flags)
           (funcall thunk)
           (%fe-flag-names (%fe-test-except)))
      (%fe-restore-flags saved))))

(defmacro with-rounding-mode ((mode) &body body)
  (let ((saved (gensym)))
    #+cmucl
    `(let ((,saved (getf (ext:get-floating-point-modes) :rounding-mode)))
       (unwind-protect
            (progn
              (ext:set-floating-point-modes :rounding-mode ,mode)
              ,@body)
         (ext:set-floating-point-modes :rounding-mode ,saved)))
    #+sbcl
    `(let ((,saved (getf (sb-int:get-floating-point-modes) :rounding-mode)))
       (unwind-protect
            (progn
              (sb-int:set-floating-point-modes :rounding-mode ,mode)
              ,@body)
         (sb-int:set-floating-point-modes :rounding-mode ,saved)))
    #+ccl
    `(let ((,saved (getf (ccl:get-fpu-mode) :rounding-mode)))
       (unwind-protect
            (progn
              ;; CCL 1.13 on x86-64 has :ZERO and :NEGATIVE swapped:
              ;; :ZERO rounds toward -infinity and :NEGATIVE toward
              ;; zero.
              (ccl:set-fpu-mode :rounding-mode
                                (ecase ,mode
                                  (:nearest :nearest)
                                  (:zero #+x86-64 :negative #-x86-64 :zero)
                                  (:positive-infinity :positive)
                                  (:negative-infinity
                                   #+x86-64 :zero #-x86-64 :negative)))
              ,@body)
         (ccl:set-fpu-mode :rounding-mode ,saved)))
    #+ecl
    `(let ((,saved (%fe-get-round)))
       (unwind-protect
            (progn
              (%fe-set-round (%fe-round-constant ,mode))
              ,@body)
         (%fe-set-round ,saved)))))

(defparameter *single-float-quiet-nans*
  (mapcar #'cl-ieee-754::make-single-float
          (list #x7fc00000
                (- #x400000)
                #x7fffffff
                -1)))

(defparameter *single-float-signaling-nans*
  (mapcar #'cl-ieee-754::make-single-float
          (list #x7f800001
                #x7fbfffff
                (- #x7f800001 (ash 1 31)))))

(defparameter *single-float-nans*
  (append *single-float-quiet-nans* *single-float-signaling-nans*))

(defparameter *single-float-non-nans*
  (list 0f0 -0f0 1f0 -1f0
        least-positive-single-float
        least-positive-normalized-single-float
        most-positive-single-float
        most-negative-single-float
        single-float-positive-infinity
        single-float-negative-infinity))

(defparameter *double-float-quiet-nans*
  (mapcar #'cl-ieee-754::make-double-float
          (list #x7ff8000000000000
                (- #xfff8000000000000 (ash 1 64))
                #x7fffffffffffffff
                -1)))

(defparameter *double-float-signaling-nans*
  (mapcar #'cl-ieee-754::make-double-float
          (list #x7ff0000000000001
                #x7ff0000100000000
                #x7ff7ffffffffffff
                (- #xfff0000000000001 (ash 1 64)))))

(defparameter *double-float-nans*
  (append *double-float-quiet-nans* *double-float-signaling-nans*))

(defparameter *double-float-non-nans*
  (list 0d0 -0d0 1d0 -1d0
        least-positive-double-float
        least-positive-normalized-double-float
        most-positive-double-float
        most-negative-double-float
        double-float-positive-infinity
        double-float-negative-infinity))

(defparameter *single-float-infinities*
  (list single-float-positive-infinity
        single-float-negative-infinity))

(defparameter *single-float-finites*
  (list 0f0 -0f0 1f0 -1f0
        least-positive-single-float
        least-negative-single-float
        (cl-ieee-754::make-single-float #x007fffff)
        (cl-ieee-754::make-single-float (- #x007fffff (ash 1 31)))
        least-positive-normalized-single-float
        most-positive-single-float
        most-negative-single-float))

(defparameter *double-float-infinities*
  (list double-float-positive-infinity
        double-float-negative-infinity))

(defparameter *double-float-finites*
  (list 0d0 -0d0 1d0 -1d0
        least-positive-double-float
        least-negative-double-float
        (cl-ieee-754::make-double-float #x000fffffffffffff)
        (cl-ieee-754::make-double-float (- #x000fffffffffffff (ash 1 63)))
        least-positive-normalized-double-float
        most-positive-double-float
        most-negative-double-float))

(defparameter *single-float-zeros*
  (list 0f0 -0f0))

(defparameter *single-float-subnormals*
  (list least-positive-single-float
        least-negative-single-float
        (cl-ieee-754::make-single-float #x007fffff)
        (cl-ieee-754::make-single-float (- #x007fffff (ash 1 31)))))

(defparameter *single-float-normals*
  (list 1f0 -1f0
        least-positive-normalized-single-float
        least-negative-normalized-single-float
        most-positive-single-float
        most-negative-single-float))

(defparameter *double-float-zeros*
  (list 0d0 -0d0))

(defparameter *double-float-subnormals*
  (list least-positive-double-float
        least-negative-double-float
        (cl-ieee-754::make-double-float #x000fffffffffffff)
        (cl-ieee-754::make-double-float (- #x000fffffffffffff (ash 1 63)))))

(defparameter *double-float-normals*
  (list 1d0 -1d0
        least-positive-normalized-double-float
        least-negative-normalized-double-float
        most-positive-double-float
        most-negative-double-float))

(defparameter *single-float-total-order*
  (mapcar #'cl-ieee-754::make-single-float
          (list -1                                ; -qNaN, largest payload
                (- #xffc00000 (ash 1 32))         ; -qNaN, default
                (- #xffbfffff (ash 1 32))         ; -sNaN, largest payload
                (- #xff800001 (ash 1 32))         ; -sNaN, smallest payload
                (- #xff800000 (ash 1 32))         ; -infinity
                (- #xff7fffff (ash 1 32))         ; most-negative
                (- #xbf800000 (ash 1 32))         ; -1
                (- #x80800000 (ash 1 32))         ; least-negative-normalized
                (- #x807fffff (ash 1 32))         ; -largest subnormal
                (- #x80000001 (ash 1 32))         ; least-negative
                (- #x80000000 (ash 1 32))         ; -0
                #x00000000                        ; +0
                #x00000001                        ; least-positive
                #x007fffff                        ; largest subnormal
                #x00800000                        ; least-positive-normalized
                #x3f800000                        ; 1
                #x7f7fffff                        ; most-positive
                #x7f800000                        ; +infinity
                #x7f800001                        ; +sNaN, smallest payload
                #x7fbfffff                        ; +sNaN, largest payload
                #x7fc00000                        ; +qNaN, default
                #x7fffffff)))                     ; +qNaN, largest payload

(defparameter *double-float-total-order*
  (mapcar #'cl-ieee-754::make-double-float
          (list -1
                (- #xfff8000000000000 (ash 1 64))
                (- #xfff7ffffffffffff (ash 1 64))
                (- #xfff0000000000001 (ash 1 64))
                (- #xfff0000000000000 (ash 1 64))
                (- #xffefffffffffffff (ash 1 64))
                (- #xbff0000000000000 (ash 1 64))
                (- #x8010000000000000 (ash 1 64))
                (- #x800fffffffffffff (ash 1 64))
                (- #x8000000000000001 (ash 1 64))
                (- #x8000000000000000 (ash 1 64))
                #x0000000000000000
                #x0000000000000001
                #x000fffffffffffff
                #x0010000000000000
                #x3ff0000000000000
                #x7fefffffffffffff
                #x7ff0000000000000
                #x7ff0000000000001
                #x7ff7ffffffffffff
                #x7ff8000000000000
                #x7fffffffffffffff)))

(defparameter *single-float-all*
  (append *single-float-zeros* *single-float-subnormals*
          *single-float-normals* *single-float-infinities*
          *single-float-nans*))

(defparameter *double-float-all*
  (append *double-float-zeros* *double-float-subnormals*
          *double-float-normals* *double-float-infinities*
          *double-float-nans*))


(deftest test-float-nan-p.single.nan ()
  (is (null (remove-if #'float-nan-p *single-float-nans*))))

(deftest test-float-nan-p.single.not-nan ()
  (is (null (remove-if-not #'float-nan-p *single-float-non-nans*))))

(deftest test-float-nan-p.double.nan ()
  (is (null (remove-if #'float-nan-p *double-float-nans*))))

(deftest test-float-nan-p.double.not-nan ()
  (is (null (remove-if-not #'float-nan-p *double-float-non-nans*))))

(deftest test-float-signaling-nan-p.single.signaling ()
  (is (null (remove-if #'float-signaling-nan-p
                       *single-float-signaling-nans*))))

(deftest test-float-signaling-nan-p.single.quiet ()
  (is (null (remove-if-not #'float-signaling-nan-p
                           *single-float-quiet-nans*))))

(deftest test-float-signaling-nan-p.single.not-nan ()
  (is (null (remove-if-not #'float-signaling-nan-p
                           *single-float-non-nans*))))

(deftest test-float-signaling-nan-p.double.signaling ()
  (is (null (remove-if #'float-signaling-nan-p
                       *double-float-signaling-nans*))))

(deftest test-float-signaling-nan-p.double.quiet ()
  (is (null (remove-if-not #'float-signaling-nan-p
                           *double-float-quiet-nans*))))

(deftest test-float-signaling-nan-p.double.not-nan ()
  (is (null (remove-if-not #'float-signaling-nan-p
                           *double-float-non-nans*))))

(deftest test-float-infinity-p.single.infinity ()
  (is (null (remove-if #'float-infinity-p *single-float-infinities*))))

(deftest test-float-infinity-p.single.finite ()
  (is (null (remove-if-not #'float-infinity-p *single-float-finites*))))

(deftest test-float-infinity-p.single.nan ()
  (is (null (remove-if-not #'float-infinity-p *single-float-nans*))))

(deftest test-float-infinity-p.double.infinity ()
  (is (null (remove-if #'float-infinity-p *double-float-infinities*))))

(deftest test-float-infinity-p.double.finite ()
  (is (null (remove-if-not #'float-infinity-p *double-float-finites*))))

(deftest test-float-infinity-p.double.nan ()
  (is (null (remove-if-not #'float-infinity-p *double-float-nans*))))

(deftest test-float-finite-p.single.finite ()
  (is (null (remove-if #'float-finite-p *single-float-finites*))))

(deftest test-float-finite-p.single.infinity ()
  (is (null (remove-if-not #'float-finite-p *single-float-infinities*))))

(deftest test-float-finite-p.single.nan ()
  (is (null (remove-if-not #'float-finite-p *single-float-nans*))))

(deftest test-float-finite-p.double.finite ()
  (is (null (remove-if #'float-finite-p *double-float-finites*))))

(deftest test-float-finite-p.double.infinity ()
  (is (null (remove-if-not #'float-finite-p *double-float-infinities*))))

(deftest test-float-finite-p.double.nan ()
  (is (null (remove-if-not #'float-finite-p *double-float-nans*))))

(deftest test-float-normal-p.single.normal ()
  (is (null (remove-if #'float-normal-p *single-float-normals*))))

(deftest test-float-normal-p.single.not-normal ()
  (is (null (remove-if-not #'float-normal-p
                           (append *single-float-zeros*
                                   *single-float-subnormals*
                                   *single-float-infinities*
                                   *single-float-nans*)))))

(deftest test-float-normal-p.double.normal ()
  (is (null (remove-if #'float-normal-p *double-float-normals*))))

(deftest test-float-normal-p.double.not-normal ()
  (is (null (remove-if-not #'float-normal-p
                           (append *double-float-zeros*
                                   *double-float-subnormals*
                                   *double-float-infinities*
                                   *double-float-nans*)))))

(deftest test-float-subnormal-p.single.subnormal ()
  (is (null (remove-if #'float-subnormal-p *single-float-subnormals*))))

(deftest test-float-subnormal-p.single.not-subnormal ()
  (is (null (remove-if-not #'float-subnormal-p
                           (append *single-float-zeros*
                                   *single-float-normals*
                                   *single-float-infinities*
                                   *single-float-nans*)))))

(deftest test-float-subnormal-p.double.subnormal ()
  (is (null (remove-if #'float-subnormal-p *double-float-subnormals*))))

(deftest test-float-subnormal-p.double.not-subnormal ()
  (is (null (remove-if-not #'float-subnormal-p
                           (append *double-float-zeros*
                                   *double-float-normals*
                                   *double-float-infinities*
                                   *double-float-nans*)))))

(defun float-class-failures (values positive negative)
  "Return the elements of VALUES whose FLOAT-CLASS is not POSITIVE for
  a positive value or NEGATIVE for a negative value."
  (remove-if #'(lambda (x)
                 (eq (float-class x)
                     (cond ((eq positive negative)
                            positive)
                           ((minusp (float-sign x))
                            negative)
                           (t
                            positive))))
             values))

(deftest test-float-class.single ()
  (is (null (float-class-failures *single-float-zeros*
                                  :positive-zero :negative-zero)))
  (is (null (float-class-failures *single-float-subnormals*
                                  :positive-subnormal :negative-subnormal)))
  (is (null (float-class-failures *single-float-normals*
                                  :positive-normal :negative-normal)))
  (is (null (float-class-failures *single-float-infinities*
                                  :positive-infinity :negative-infinity)))
  (is (null (float-class-failures *single-float-quiet-nans*
                                  :quiet-nan :quiet-nan)))
  (is (null (float-class-failures *single-float-signaling-nans*
                                  :signaling-nan :signaling-nan))))

(deftest test-float-class.double ()
  (is (null (float-class-failures *double-float-zeros*
                                  :positive-zero :negative-zero)))
  (is (null (float-class-failures *double-float-subnormals*
                                  :positive-subnormal :negative-subnormal)))
  (is (null (float-class-failures *double-float-normals*
                                  :positive-normal :negative-normal)))
  (is (null (float-class-failures *double-float-infinities*
                                  :positive-infinity :negative-infinity)))
  (is (null (float-class-failures *double-float-quiet-nans*
                                  :quiet-nan :quiet-nan)))
  (is (null (float-class-failures *double-float-signaling-nans*
                                  :signaling-nan :signaling-nan))))

(defun total-order-failures (predicate ordered)
  "Return a list of (I J) for each pair of positions in the list
  ORDERED where PREDICATE disagrees with the order of the list."
  (let ((failures '()))
    (loop for x in ordered
          for i from 0
          do (loop for y in ordered
                   for j from 0
                   unless (eq (not (funcall predicate x y))
                              (> i j))
                     do (push (list i j) failures)))
    (nreverse failures)))

(deftest test-float-total-order.single ()
  (is (null (total-order-failures #'float-total-order
                                  *single-float-total-order*))))

(deftest test-float-total-order.double ()
  (is (null (total-order-failures #'float-total-order
                                  *double-float-total-order*))))

(defun magnitude-failures (values)
  "Return the elements of VALUES that FLOAT-TOTAL-ORDER-MAG does not
  consider equal to their negation."
  (remove-if #'(lambda (x)
                 (let ((-x (float-negate x)))
                   (and (float-total-order-mag x -x)
                        (float-total-order-mag -x x))))
             values))

(deftest test-float-total-order-mag.single ()
  (let ((positive (subseq *single-float-total-order* 11)))
    (is (null (total-order-failures #'float-total-order-mag positive)))
    (is (null (magnitude-failures positive)))))

(deftest test-float-total-order-mag.double ()
  (let ((positive (subseq *double-float-total-order* 11)))
    (is (null (total-order-failures #'float-total-order-mag positive)))
    (is (null (magnitude-failures positive)))))

(deftest test-float-fminimum.numbers ()
  (is (eql 1d0 (float-fminimum 1d0 2d0)))
  (is (eql 1d0 (float-fminimum 2d0 1d0)))
  (is (eql -1d0 (float-fminimum -1d0 1d0)))
  (is (eql 1f0 (float-fminimum 1f0 2f0)))
  (is (eql double-float-negative-infinity
           (float-fminimum double-float-negative-infinity 1d0)))
  (is (eql 1d0
           (float-fminimum double-float-positive-infinity 1d0))))

(deftest test-float-fmaximum.numbers ()
  (is (eql 2d0 (float-fmaximum 1d0 2d0)))
  (is (eql 2d0 (float-fmaximum 2d0 1d0)))
  (is (eql 1d0 (float-fmaximum -1d0 1d0)))
  (is (eql 2f0 (float-fmaximum 1f0 2f0)))
  (is (eql double-float-positive-infinity
           (float-fmaximum double-float-positive-infinity 1d0)))
  (is (eql 1d0
           (float-fmaximum double-float-negative-infinity 1d0))))

(deftest test-float-fminimum.zeros ()
  (is (eql -0d0 (float-fminimum 0d0 -0d0)))
  (is (eql -0d0 (float-fminimum -0d0 0d0)))
  (is (eql -0f0 (float-fminimum 0f0 -0f0)))
  (is (eql -0f0 (float-fminimum -0f0 0f0))))

(deftest test-float-fmaximum.zeros ()
  (is (eql 0d0 (float-fmaximum 0d0 -0d0)))
  (is (eql 0d0 (float-fmaximum -0d0 0d0)))
  (is (eql 0f0 (float-fmaximum 0f0 -0f0)))
  (is (eql 0f0 (float-fmaximum -0f0 0f0))))

(deftest test-float-fminimum.quiet-nan ()
  (dolist (nan *double-float-quiet-nans*)
    (is (float-nan-p (float-fminimum nan 1d0)))
    (is (float-nan-p (float-fminimum 1d0 nan)))
    (is (float-nan-p (float-fminimum nan nan))))
  (dolist (nan *single-float-quiet-nans*)
    (is (float-nan-p (float-fminimum nan 1f0)))
    (is (float-nan-p (float-fminimum 1f0 nan)))))

(deftest test-float-fmaximum.quiet-nan ()
  (dolist (nan *double-float-quiet-nans*)
    (is (float-nan-p (float-fmaximum nan 1d0)))
    (is (float-nan-p (float-fmaximum 1d0 nan)))
    (is (float-nan-p (float-fmaximum nan nan))))
  (dolist (nan *single-float-quiet-nans*)
    (is (float-nan-p (float-fmaximum nan 1f0)))
    (is (float-nan-p (float-fmaximum 1f0 nan)))))

(deftest test-float-fminimum.signaling-nan ()
  (dolist (nan *double-float-signaling-nans*)
    (signals (floating-point-invalid-operation) (float-fminimum nan 1d0))
    (signals (floating-point-invalid-operation) (float-fminimum 1d0 nan))
    (with-invalid-masked
      (let ((r (float-fminimum nan 1d0)))
        (is (and (float-nan-p r)
                 (not (float-signaling-nan-p r))))))))

(deftest test-float-fmaximum.signaling-nan ()
  (dolist (nan *double-float-signaling-nans*)
    (signals (floating-point-invalid-operation) (float-fmaximum nan 1d0))
    (signals (floating-point-invalid-operation) (float-fmaximum 1d0 nan))
    (with-invalid-masked
      (let ((r (float-fmaximum nan 1d0)))
        (is (and (float-nan-p r)
                 (not (float-signaling-nan-p r))))))))

(defun check-nan-propagates (fn)
  "Check that FN returns a NaN when either argument is a NaN, signals
  invalid for a signaling NaN, and returns a quiet NaN when that trap
  is masked."
  (dolist (nan *double-float-quiet-nans*)
    (is (float-nan-p (funcall fn nan 1d0)))
    (is (float-nan-p (funcall fn 1d0 nan)))
    (is (float-nan-p (funcall fn nan nan))))
  (dolist (nan *double-float-signaling-nans*)
    (signals (floating-point-invalid-operation) (funcall fn nan 1d0))
    (signals (floating-point-invalid-operation) (funcall fn 1d0 nan))
    (with-invalid-masked
      (let ((r (funcall fn nan 1d0)))
        (is (and (float-nan-p r)
                 (not (float-signaling-nan-p r))))))))

(defun check-nan-missing (fn)
  "Check that FN returns the number when exactly one argument is a NaN,
  a NaN when both are, and signals invalid for a signaling NaN while
  still returning the number when that trap is masked."
  (dolist (nan *double-float-quiet-nans*)
    (is (eql 1d0 (funcall fn nan 1d0)))
    (is (eql 1d0 (funcall fn 1d0 nan)))
    (is (eql -0d0 (funcall fn nan -0d0)))
    (is (float-nan-p (funcall fn nan nan))))
  (dolist (nan *double-float-signaling-nans*)
    (signals (floating-point-invalid-operation) (funcall fn nan 1d0))
    (signals (floating-point-invalid-operation) (funcall fn 1d0 nan))
    (with-invalid-masked
      (is (eql 1d0 (funcall fn nan 1d0)))
      (is (eql 1d0 (funcall fn 1d0 nan)))
      (let ((r (funcall fn nan nan)))
        (is (and (float-nan-p r)
                 (not (float-signaling-nan-p r))))))))

;;; -num

(deftest test-float-fminimum-num.numbers ()
  (is (eql 1d0 (float-fminimum-num 1d0 2d0)))
  (is (eql 1d0 (float-fminimum-num 2d0 1d0)))
  (is (eql -1d0 (float-fminimum-num -1d0 1d0)))
  (is (eql -0d0 (float-fminimum-num 0d0 -0d0)))
  (is (eql -0d0 (float-fminimum-num -0d0 0d0))))

(deftest test-float-fmaximum-num.numbers ()
  (is (eql 2d0 (float-fmaximum-num 1d0 2d0)))
  (is (eql 2d0 (float-fmaximum-num 2d0 1d0)))
  (is (eql 1d0 (float-fmaximum-num -1d0 1d0)))
  (is (eql 0d0 (float-fmaximum-num 0d0 -0d0)))
  (is (eql 0d0 (float-fmaximum-num -0d0 0d0))))

(deftest test-float-fminimum-num.nan ()
  (check-nan-missing #'float-fminimum-num))

(deftest test-float-fmaximum-num.nan ()
  (check-nan-missing #'float-fmaximum-num))

;;; -mag

(deftest test-float-fminimum-mag.numbers ()
  (is (eql 2d0 (float-fminimum-mag 2d0 -3d0)))
  (is (eql 2d0 (float-fminimum-mag -3d0 2d0)))
  (is (eql -2d0 (float-fminimum-mag 2d0 -2d0)))
  (is (eql -2d0 (float-fminimum-mag -2d0 2d0)))
  (is (eql -0d0 (float-fminimum-mag 0d0 -0d0)))
  (is (eql -0d0 (float-fminimum-mag -0d0 0d0)))
  (is (eql 1d0 (float-fminimum-mag double-float-negative-infinity 1d0))))

(deftest test-float-fmaximum-mag.numbers ()
  (is (eql -3d0 (float-fmaximum-mag 2d0 -3d0)))
  (is (eql -3d0 (float-fmaximum-mag -3d0 2d0)))
  (is (eql 2d0 (float-fmaximum-mag 2d0 -2d0)))
  (is (eql 2d0 (float-fmaximum-mag -2d0 2d0)))
  (is (eql 0d0 (float-fmaximum-mag 0d0 -0d0)))
  (is (eql 0d0 (float-fmaximum-mag -0d0 0d0)))
  (is (eql double-float-negative-infinity
           (float-fmaximum-mag double-float-negative-infinity 1d0))))

(deftest test-float-fminimum-mag.nan ()
  (check-nan-propagates #'float-fminimum-mag))

(deftest test-float-fmaximum-mag.nan ()
  (check-nan-propagates #'float-fmaximum-mag))

;;; -mag-num

(deftest test-float-fminimum-mag-num.numbers ()
  (is (eql 2d0 (float-fminimum-mag-num 2d0 -3d0)))
  (is (eql 2d0 (float-fminimum-mag-num -3d0 2d0)))
  (is (eql -2d0 (float-fminimum-mag-num 2d0 -2d0)))
  (is (eql -2d0 (float-fminimum-mag-num -2d0 2d0)))
  (is (eql -0d0 (float-fminimum-mag-num 0d0 -0d0)))
  (is (eql -0d0 (float-fminimum-mag-num -0d0 0d0))))

(deftest test-float-fmaximum-mag-num.numbers ()
  (is (eql -3d0 (float-fmaximum-mag-num 2d0 -3d0)))
  (is (eql -3d0 (float-fmaximum-mag-num -3d0 2d0)))
  (is (eql 2d0 (float-fmaximum-mag-num 2d0 -2d0)))
  (is (eql 2d0 (float-fmaximum-mag-num -2d0 2d0)))
  (is (eql 0d0 (float-fmaximum-mag-num 0d0 -0d0)))
  (is (eql 0d0 (float-fmaximum-mag-num -0d0 0d0))))

(deftest test-float-fminimum-mag-num.nan ()
  (check-nan-missing #'float-fminimum-mag-num))

(deftest test-float-fmaximum-mag-num.nan ()
  (check-nan-missing #'float-fmaximum-mag-num))

(defun bits (x)
  (etypecase x
    (single-float (cl-ieee-754::single-float-bits x))
    (double-float (cl-ieee-754::double-float-bits x))))

(defun sign-bit (x)
  "Return the signed-integer sign bit for the format of X."
  (etypecase x
    (single-float (- (ash 1 31)))
    (double-float (- (ash 1 63)))))

(defun magnitude-bits (x)
  (etypecase x
    (single-float (ldb (byte 31 0) (bits x)))
    (double-float (ldb (byte 63 0) (bits x)))))

(defun sign-op-failures (op expected values)
  "Return the elements X of VALUES for which the bits of (OP X) are not
  (EXPECTED X)."
  (remove-if #'(lambda (x)
                 (= (bits (funcall op x)) (funcall expected x)))
             values))

(deftest test-float-negate ()
  (flet ((expected (x)
           (logxor (bits x) (sign-bit x))))
    (is (null (sign-op-failures #'float-negate #'expected
                                *single-float-all*)))
    (is (null (sign-op-failures #'float-negate #'expected
                                *double-float-all*)))))

(deftest test-float-negate.involution ()
  (flet ((expected (x) (bits x)))
    (let ((negate-twice #'(lambda (x) (float-negate (float-negate x)))))
      (is (null (sign-op-failures negate-twice #'expected
                                  *single-float-all*)))
      (is (null (sign-op-failures negate-twice #'expected
                                  *double-float-all*))))))

(deftest test-float-abs ()
  (is (null (sign-op-failures #'float-abs #'magnitude-bits
                              *single-float-all*)))
  (is (null (sign-op-failures #'float-abs #'magnitude-bits
                              *double-float-all*))))

(defun copy-sign-failures (values signs)
  "Return a list of (X Y) for X in VALUES and Y in SIGNS where
  (FLOAT-COPY-SIGN X Y) does not have the magnitude of X and the sign
  of Y."
  (let ((failures '()))
    (dolist (x values)
      (dolist (y signs)
        (let ((expected (if (minusp (bits y))
                            (logior (magnitude-bits x) (sign-bit x))
                            (magnitude-bits x))))
          (unless (= (bits (float-copy-sign x y)) expected)
            (push (list x y) failures)))))
    (nreverse failures)))

(deftest test-float-copy-sign ()
  (let ((single-signs (list 1f0 -1f0 0f0 -0f0
                            (first *single-float-quiet-nans*)
                            (second *single-float-quiet-nans*)
                            (first *single-float-signaling-nans*)
                            (third *single-float-signaling-nans*)))
        (double-signs (list 1d0 -1d0 0d0 -0d0
                            (first *double-float-quiet-nans*)
                            (second *double-float-quiet-nans*)
                            (first *double-float-signaling-nans*)
                            (fourth *double-float-signaling-nans*))))
    (is (null (copy-sign-failures *single-float-all* single-signs)))
    (is (null (copy-sign-failures *double-float-all* double-signs)))))

(defun signed-bits (u width)
  "Convert the unsigned WIDTH-bit pattern U to the signed form used by
  MAKE-SINGLE-FLOAT and MAKE-DOUBLE-FLOAT."
  (if (logbitp (1- width) u)
      (- u (ash 1 width))
      u))

(defun next-failures (fn table width)
  "TABLE is a list of (INPUT EXPECTED) unsigned bit patterns.  Return
  the entries where the bits of (FN INPUT) are not EXPECTED, as
  (INPUT EXPECTED ACTUAL)."
  (let ((make (ecase width
                (32 #'cl-ieee-754::make-single-float)
                (64 #'cl-ieee-754::make-double-float))))
    (loop for (input expected) in table
          for actual = (ldb (byte width 0)
                            (bits (funcall fn (funcall make
                                                       (signed-bits input width)))))
          unless (= actual expected)
            collect (list input expected actual))))

(defparameter *single-float-next-up*
  '((#x00000000 #x00000001)   ; +0 -> least-positive
    (#x80000000 #x00000001)   ; -0 -> least-positive
    (#x00000001 #x00000002)
    (#x007fffff #x00800000)   ; largest subnormal -> least normal
    (#x3f800000 #x3f800001)   ; 1
    (#x7f7fffff #x7f800000)   ; most-positive -> +infinity
    (#x7f800000 #x7f800000)   ; +infinity
    (#xff800000 #xff7fffff)   ; -infinity -> most-negative
    (#xbf800000 #xbf7fffff)   ; -1
    (#x80800000 #x807fffff)   ; -least normal -> -largest subnormal
    (#x80000001 #x80000000))) ; -least-positive -> -0

(defparameter *single-float-next-down*
  '((#x00000000 #x80000001)   ; +0 -> -least-positive
    (#x80000000 #x80000001)   ; -0 -> -least-positive
    (#x00000001 #x00000000)   ; least-positive -> +0
    (#x00800000 #x007fffff)   ; least normal -> largest subnormal
    (#x3f800000 #x3f7fffff)   ; 1
    (#x7f800000 #x7f7fffff)   ; +infinity -> most-positive
    (#xff7fffff #xff800000)   ; most-negative -> -infinity
    (#xff800000 #xff800000)   ; -infinity
    (#xbf800000 #xbf800001)   ; -1
    (#x807fffff #x80800000)   ; -largest subnormal -> -least normal
    (#x80000001 #x80000002)))

(defparameter *double-float-next-up*
  '((#x0000000000000000 #x0000000000000001)
    (#x8000000000000000 #x0000000000000001)
    (#x0000000000000001 #x0000000000000002)
    (#x000fffffffffffff #x0010000000000000)
    (#x3ff0000000000000 #x3ff0000000000001)
    (#x7fefffffffffffff #x7ff0000000000000)
    (#x7ff0000000000000 #x7ff0000000000000)
    (#xfff0000000000000 #xffefffffffffffff)
    (#xbff0000000000000 #xbfefffffffffffff)
    (#x8010000000000000 #x800fffffffffffff)
    (#x8000000000000001 #x8000000000000000)))

(defparameter *double-float-next-down*
  '((#x0000000000000000 #x8000000000000001)
    (#x8000000000000000 #x8000000000000001)
    (#x0000000000000001 #x0000000000000000)
    (#x0010000000000000 #x000fffffffffffff)
    (#x3ff0000000000000 #x3fefffffffffffff)
    (#x7ff0000000000000 #x7fefffffffffffff)
    (#xffefffffffffffff #xfff0000000000000)
    (#xfff0000000000000 #xfff0000000000000)
    (#xbff0000000000000 #xbff0000000000001)
    (#x800fffffffffffff #x8010000000000000)
    (#x8000000000000001 #x8000000000000002)))

(defparameter *quiet-comparisons*
  ;; Each predicate and its result when either argument is a NaN.
  (list (cons #'float-quiet-< nil)
        (cons #'float-quiet-<= nil)
        (cons #'float-quiet-> nil)
        (cons #'float-quiet->= nil)
        (cons #'float-quiet-= nil)
        (cons #'float-quiet-/= t)
        (cons #'float-quiet-unordered t)))

(defparameter *quiet-comparison-numbers*
  ;; X, Y, then the expected results of <, <=, >, >=, =, /= and
  ;; unordered, in the order of *QUIET-COMPARISONS*.
  (list (list 1d0 2d0 t t nil nil nil t nil)
        (list 2d0 1d0 nil nil t t nil t nil)
        (list 1d0 1d0 nil t nil t t nil nil)
        (list 0d0 -0d0 nil t nil t t nil nil)
        (list -0f0 0f0 nil t nil t t nil nil)
        (list double-float-negative-infinity
              double-float-positive-infinity
              t t nil nil nil t nil)
        (list double-float-positive-infinity
              double-float-positive-infinity
              nil t nil t t nil nil)
        (list 1f0 1d0 nil t nil t t nil nil)
        (list 1f0 2d0 t t nil nil nil t nil)))

(defparameter *double-float-round-ties-away*
  (list (list 0d0 0d0)
        (list 1d0 1d0)
        (list 0.5d0 1d0)
        (list 1.5d0 2d0)
        (list 2.5d0 3d0)
        (list -0.5d0 -1d0)
        (list -2.5d0 -3d0)
        (list 2.4d0 2d0)
        (list 2.6d0 3d0)
        (list (float-next-down 0.5d0) 0d0)
        (list least-positive-double-float 0d0)
        (list 4503599627370495.5d0 4503599627370496d0)
        (list -4503599627370495.5d0 -4503599627370496d0)
        (list 4503599627370496d0 4503599627370496d0)
        (list 4503599627370497d0 4503599627370497d0)
        (list most-positive-double-float most-positive-double-float)
        (list most-negative-double-float most-negative-double-float)
        (list double-float-positive-infinity
              double-float-positive-infinity)
        (list double-float-negative-infinity
              double-float-negative-infinity)))

(defparameter *single-float-round-ties-away*
  (list (list 0f0 0f0)
        (list 0.5f0 1f0)
        (list 2.5f0 3f0)
        (list -2.5f0 -3f0)
        (list (float-next-down 0.5f0) 0f0)
        (list 8388607.5f0 8388608f0)
        (list -8388607.5f0 -8388608f0)
        (list 8388609f0 8388609f0)
        (list most-positive-single-float most-positive-single-float)
        (list single-float-negative-infinity
              single-float-negative-infinity)))

;; Negative values that round to zero.  These are separate because
;; FTRUNCATE loses the sign of -0 on CMUCL (issue #761), CCL and ECL.
(defparameter *double-float-round-ties-away-negative-zero*
  (list (list -0d0 -0d0)
        (list -0.4d0 -0d0)
        (list (- (float-next-down 0.5d0)) -0d0)
        (list least-negative-double-float -0d0)))

(defparameter *single-float-round-ties-away-negative-zero*
  (list (list -0f0 -0f0)
        (list -0.4f0 -0f0)
        (list least-negative-single-float -0f0)))

(defparameter *round-exact-cases*
  ;; X, then the result rounding to nearest, toward zero, toward
  ;; +infinity and toward -infinity.
  (list (list 0.3d0 0d0 0d0 1d0 0d0)
        (list -0.3d0 -0d0 -0d0 -0d0 -1d0)
        (list 0.5d0 0d0 0d0 1d0 0d0)
        (list 1.5d0 2d0 1d0 2d0 1d0)
        (list 2.5d0 2d0 2d0 3d0 2d0)
        (list -2.5d0 -2d0 -2d0 -2d0 -3d0)
        (list 2.7d0 3d0 2d0 3d0 2d0)
        (list 3d0 3d0 3d0 3d0 3d0)
        (list 0d0 0d0 0d0 0d0 0d0)
        (list -0d0 -0d0 -0d0 -0d0 -0d0)
        (list 4503599627370495.5d0
              4503599627370496d0 4503599627370495d0
              4503599627370496d0 4503599627370495d0)
        (list 4503599627370497d0
              4503599627370497d0 4503599627370497d0
              4503599627370497d0 4503599627370497d0)
        (list least-negative-double-float -0d0 -0d0 -0d0 -1d0)
        (list 2.5f0 2f0 2f0 3f0 2f0)
        (list -0.3f0 -0f0 -0f0 -0f0 -1f0)))

(deftest test-float-next-up.values ()
  (is (null (next-failures #'float-next-up *single-float-next-up* 32)))
  (is (null (next-failures #'float-next-up *double-float-next-up* 64))))

(deftest test-float-next-down.values ()
  (is (null (next-failures #'float-next-down *single-float-next-down* 32)))
  (is (null (next-failures #'float-next-down *double-float-next-down* 64))))

(deftest test-float-next-up.nan ()
  (check-next-nan #'float-next-up))

(deftest test-float-next-down.nan ()
  (check-next-nan #'float-next-down))

(defun check-next-nan (fn)
  "Check that FN returns a quiet NaN for a quiet NaN without signaling,
  and signals invalid for a signaling NaN, returning a quiet NaN when
  that trap is masked."
  (dolist (nan (append *single-float-quiet-nans* *double-float-quiet-nans*))
    (let ((r (funcall fn nan)))
      (is (and (float-nan-p r)
               (not (float-signaling-nan-p r))))))
  (dolist (nan (append *single-float-signaling-nans*
                       *double-float-signaling-nans*))
    (signals (floating-point-invalid-operation) (funcall fn nan))
    (with-invalid-masked
      (let ((r (funcall fn nan)))
        (is (and (float-nan-p r)
                 (not (float-signaling-nan-p r))))))))

;;; float-logb

(deftest test-float-logb.values ()
  (is (eql 0f0 (float-logb 1f0)))
  (is (eql 0d0 (float-logb 1d0)))
  (is (eql 1d0 (float-logb 2d0)))
  (is (eql -1d0 (float-logb 0.5d0)))
  (is (eql -1d0 (float-logb 0.75d0)))
  (is (eql 2d0 (float-logb 5d0)))
  (is (eql 3d0 (float-logb -8d0)))
  (is (eql 2f0 (float-logb 5f0))))

(deftest test-float-logb.limits ()
  (is (eql 127f0 (float-logb most-positive-single-float)))
  (is (eql -126f0 (float-logb least-positive-normalized-single-float)))
  (is (eql -127f0 (float-logb (cl-ieee-754::make-single-float #x007fffff))))
  (is (eql -149f0 (float-logb least-positive-single-float)))
  (is (eql -149f0 (float-logb least-negative-single-float)))
  (is (eql 1023d0 (float-logb most-positive-double-float)))
  (is (eql -1022d0 (float-logb least-positive-normalized-double-float)))
  (is (eql -1023d0 (float-logb (cl-ieee-754::make-double-float
                                #x000fffffffffffff))))
  (is (eql -1074d0 (float-logb least-positive-double-float)))
  (is (eql -1074d0 (float-logb least-negative-double-float))))

(deftest test-float-logb.infinity ()
  (is (eql single-float-positive-infinity
           (float-logb single-float-positive-infinity)))
  (is (eql single-float-positive-infinity
           (float-logb single-float-negative-infinity)))
  (is (eql double-float-positive-infinity
           (float-logb double-float-positive-infinity)))
  (is (eql double-float-positive-infinity
           (float-logb double-float-negative-infinity))))

(deftest test-float-logb.zero ()
  (signals (division-by-zero) (float-logb 0d0))
  (signals (division-by-zero) (float-logb -0d0))
  (signals (division-by-zero) (float-logb 0f0))
  (with-traps-masked (:divide-by-zero)
    (is (eql double-float-negative-infinity (float-logb 0d0)))
    (is (eql double-float-negative-infinity (float-logb -0d0)))
    (is (eql single-float-negative-infinity (float-logb 0f0)))
    (is (eql single-float-negative-infinity (float-logb -0f0)))))

(deftest test-float-logb.nan ()
  (check-next-nan #'float-logb))

;;; float-scalb

(deftest test-float-scalb.values ()
  (is (eql 2d0 (float-scalb 1d0 1)))
  (is (eql 1.25d0 (float-scalb 5d0 -2)))
  (is (eql 5d0 (float-scalb 5d0 0)))
  (is (eql -0.5f0 (float-scalb -1f0 -1)))
  (is (eql least-positive-normalized-double-float (float-scalb 1d0 -1022)))
  (is (eql (scale-float 1d0 1023) (float-scalb 1d0 1023))))

(deftest test-float-scalb.subnormal ()
  (with-traps-masked (:underflow :inexact)
    (is (eql least-positive-double-float (float-scalb 1d0 -1074)))
    (is (eql least-positive-single-float (float-scalb 1f0 -149)))
    ;; 1.5 and 2.5 times the least subnormal are ties; round to even.
    (is (eql (* 2 least-positive-double-float) (float-scalb 1.5d0 -1074)))
    (is (eql (* 2 least-positive-double-float) (float-scalb 2.5d0 -1074)))
    (is (eql (* 2 least-positive-single-float) (float-scalb 1.5f0 -149)))))

(deftest test-float-scalb.large-n ()
  ;; These need more than one scaling step.
  (is (eql (scale-float 1d0 1023)
           (float-scalb least-positive-double-float 2097)))
  (is (eql least-positive-double-float
           (float-scalb (scale-float 1d0 1023) -2097)))
  (is (eql (scale-float 1f0 127)
           (float-scalb least-positive-single-float 276)))
  (is (eql least-positive-single-float
           (float-scalb (scale-float 1f0 127) -276))))

(deftest test-float-scalb.overflow ()
  (signals (floating-point-overflow) (float-scalb 1d0 1024))
  (signals (floating-point-overflow) (float-scalb 1f0 128))
  (with-traps-masked (:overflow :inexact)
    (is (eql double-float-positive-infinity (float-scalb 1d0 1024)))
    (is (eql double-float-negative-infinity (float-scalb -1d0 5000)))
    (is (eql double-float-positive-infinity
             (float-scalb 1d0 (expt 10 30))))
    (is (eql single-float-positive-infinity (float-scalb 1f0 128)))))

(deftest test-float-scalb.underflow-to-zero ()
  (with-traps-masked (:underflow :inexact)
    (is (eql 0d0 (float-scalb 1d0 -5000)))
    (is (eql -0d0 (float-scalb -1d0 -5000)))
    (is (eql 0d0 (float-scalb 1d0 (- (expt 10 30)))))
    (is (eql -0f0 (float-scalb -1f0 -500)))))

(deftest test-float-scalb.special ()
  (is (eql double-float-positive-infinity
           (float-scalb double-float-positive-infinity -5000)))
  (is (eql double-float-negative-infinity
           (float-scalb double-float-negative-infinity 5000)))
  (is (eql 0d0 (float-scalb 0d0 5000)))
  (is (eql -0d0 (float-scalb -0d0 -5000)))
  (is (eql -0f0 (float-scalb -0f0 1000))))

(deftest test-float-scalb.nan ()
  (check-next-nan #'(lambda (x) (float-scalb x 3))))


(deftest test-float-next-after.direction ()
  (is (eql (float-next-up 1d0) (float-next-after 1d0 2d0)))
  (is (eql (float-next-down 1d0) (float-next-after 1d0 0d0)))
  (is (eql (float-next-up 1f0) (float-next-after 1f0 2f0)))
  (is (eql (float-next-up 1d0)
           (float-next-after 1d0 double-float-positive-infinity)))
  (is (eql most-positive-double-float
           (float-next-after double-float-positive-infinity 0d0)))
  (is (eql least-positive-double-float (float-next-after 0d0 1d0)))
  (is (eql least-negative-double-float (float-next-after 0d0 -1d0)))
  (is (eql least-negative-double-float (float-next-after -0d0 -1d0))))

(deftest test-float-next-after.equal ()
  (is (eql 1d0 (float-next-after 1d0 1d0)))
  (is (eql -0d0 (float-next-after 0d0 -0d0)))
  (is (eql 0d0 (float-next-after -0d0 0d0)))
  (is (eql -0f0 (float-next-after 0f0 -0f0)))
  (is (eql double-float-positive-infinity
           (float-next-after double-float-positive-infinity
                             double-float-positive-infinity))))

(deftest test-float-next-after.overflow ()
  (signals (floating-point-overflow)
    (float-next-after most-positive-double-float
                      double-float-positive-infinity))
  (signals (floating-point-overflow)
    (float-next-after most-negative-double-float
                      double-float-negative-infinity))
  (signals (floating-point-overflow)
    (float-next-after most-positive-single-float
                      single-float-positive-infinity))
  (with-traps-masked (:overflow :inexact)
    (is (eql double-float-positive-infinity
             (float-next-after most-positive-double-float
                               double-float-positive-infinity)))
    (is (eql double-float-negative-infinity
             (float-next-after most-negative-double-float
                               double-float-negative-infinity)))))

(deftest test-float-next-after.underflow ()
  (with-traps-masked (:underflow :inexact)
    (let ((largest-subnormal (cl-ieee-754::make-double-float
                              #x000fffffffffffff)))
      (is (eql largest-subnormal
               (float-next-after least-positive-normalized-double-float 0d0)))
      (is (eql 0d0 (float-next-after least-positive-double-float 0d0)))
      (is (eql -0d0 (float-next-after least-negative-double-float 0d0)))
      (is (eql (* 2 least-positive-double-float)
               (float-next-after least-positive-double-float 1d0)))
      (dolist (args (list (list least-positive-normalized-double-float 0d0)
                          (list least-positive-double-float 0d0)
                          (list least-positive-double-float 1d0)
                          (list least-positive-single-float 0f0)
                          (list 0d0 1d0)))
        (let ((flags (accrued-exceptions
                      #'(lambda () (apply #'float-next-after args)))))
          (is (member :underflow flags))
          (is (member :inexact flags)))))))

(deftest test-float-next-after.no-exceptions ()
  (dolist (args (list (list 1d0 2d0)
                      (list 1d0 0d0)
                      (list least-positive-normalized-double-float 1d0)
                      (list double-float-positive-infinity 0d0)
                      (list 1d0 1d0)))
    (is (null (accrued-exceptions
               #'(lambda () (apply #'float-next-after args)))))))

(deftest test-float-next-after.nan ()
  (dolist (nan *double-float-quiet-nans*)
    (is (float-nan-p (float-next-after nan 1d0)))
    (is (float-nan-p (float-next-after 1d0 nan))))
  (dolist (nan *double-float-signaling-nans*)
    (signals (floating-point-invalid-operation) (float-next-after nan 1d0))
    (signals (floating-point-invalid-operation) (float-next-after 1d0 nan))
    (with-invalid-masked
      (let ((r (float-next-after nan 1d0)))
        (is (and (float-nan-p r)
                 (not (float-signaling-nan-p r))))))))


(deftest test-float-quiet-comparison.numbers ()
  (dolist (entry *quiet-comparison-numbers*)
    (destructuring-bind (x y &rest expected) entry
      (loop for (fn) in *quiet-comparisons*
            for e in expected
            do (is (eq e (not (not (funcall fn x y))))
                   :ctx ("~A ~S ~S should be ~S" fn x y e))))))

(deftest test-float-quiet-comparison.quiet-nan ()
  (dolist (nan (append *double-float-quiet-nans* *single-float-quiet-nans*))
    (let ((one (float 1 nan)))
      (loop for (fn . nan-result) in *quiet-comparisons*
            do (is (eq nan-result (not (not (funcall fn nan one)))))
               (is (eq nan-result (not (not (funcall fn one nan)))))
               (is (eq nan-result (not (not (funcall fn nan nan)))))))))

(deftest test-float-quiet-comparison.signaling-nan ()
  (dolist (nan (append *double-float-signaling-nans*
                       *single-float-signaling-nans*))
    (let ((one (float 1 nan)))
      (loop for (fn . nan-result) in *quiet-comparisons*
            do (signals (floating-point-invalid-operation) (funcall fn nan one))
               (signals (floating-point-invalid-operation) (funcall fn one nan))
               (with-invalid-masked
                 (is (eq nan-result (not (not (funcall fn nan one)))))
                 (is (eq nan-result (not (not (funcall fn one nan))))))))))

(defun round-failures (fn table)
  "Return the entries (X EXPECTED) of TABLE where (FN X) is not EQL to
  EXPECTED, as (X EXPECTED ACTUAL)."
  (loop for (x expected) in table
        for actual = (funcall fn x)
        unless (eql actual expected)
          collect (list x expected actual)))

(deftest test-float-round-ties-away.values ()
  (is (null (round-failures #'float-round-ties-away
                            *double-float-round-ties-away*)))
  (is (null (round-failures #'float-round-ties-away
                            *single-float-round-ties-away*))))

(deftest test-float-round-ties-away.negative-zero ()
  (with-failure-expected-on (:cmucl :ccl :ecl)
    (is (null (round-failures #'float-round-ties-away
                              *double-float-round-ties-away-negative-zero*)))
    (is (null (round-failures #'float-round-ties-away
                              *single-float-round-ties-away-negative-zero*)))))

(deftest test-float-round-ties-away.nan ()
  (check-next-nan #'float-round-ties-away))

(deftest test-float-round-exact.values ()
  (loop for mode in '(:nearest :zero :positive-infinity :negative-infinity)
        for i from 0
        do (with-rounding-mode (mode)
             (with-traps-masked (:inexact)
               (dolist (case *round-exact-cases*)
                 (let ((x (first case))
                       (expected (nth i (rest case))))
                   (is (eql expected (float-round-exact x))
                       :ctx ("~S rounding ~S should be ~S"
                             mode x expected))))))))

;; On ECL 24.5.10 this fails: compiled floating-point operations clear
;; the accrued exception flags before running, so the inexact flag from
;; the rounding addition is cleared by the exact subtraction after it.
;; ECL 21.2.1 keeps the flag.  The failure is expected on ECL.
(deftest test-float-round-exact.inexact ()
  (with-failure-expected-on (:ecl)
    (dolist (x (list 0.3d0 -0.3d0 2.5d0 -2.5d0 4503599627370495.5d0
                     least-positive-double-float 2.5f0))
      (is (member :inexact (accrued-exceptions
                            #'(lambda () (float-round-exact x))))
          :ctx ("~S should signal inexact" x))))
  (dolist (x (list 0d0 -0d0 3d0 -3d0 4503599627370497d0
                   most-positive-double-float
                   double-float-positive-infinity 3f0))
    (is (null (accrued-exceptions
               #'(lambda () (float-round-exact x)))))))

(deftest test-float-round-exact.nan ()
  (check-next-nan #'float-round-exact))

(defun remainder-oracle (x y)
  "IEEE remainder of the finite X and the finite nonzero Y, computed
  exactly with rationals."
  (let* ((rx (rational x))
         (ry (rational y))
         (r (- rx (* #-ccl (round rx ry)
                     #+ccl (round (/ rx ry))
                     ry))))
    (if (zerop r)
        (float-copy-sign (float 0 x) x)
        (float r x))))

(defparameter *double-float-remainder-cases*
  ;; X, Y, expected
  (list (list 5d0 3d0 -1d0)          ; 5/3 -> n = 2
        (list 5d0 2d0 1d0)           ; 2.5 tie -> n = 2
        (list 7d0 2d0 -1d0)          ; 3.5 tie -> n = 4
        (list 3d0 2d0 -1d0)          ; 1.5 tie -> n = 2
        (list 1d0 2d0 1d0)           ; 0.5 tie -> n = 0
        (list 0.5d0 1d0 0.5d0)       ; tie -> n = 0
        (list 1.5d0 1d0 -0.5d0)      ; tie -> n = 2
        (list 2.5d0 1d0 0.5d0)       ; tie -> n = 2
        (list -5d0 3d0 1d0)
        (list 5d0 -3d0 -1d0)
        (list -5d0 -3d0 1d0)
        (list 4d0 2d0 0d0)
        (list -4d0 2d0 -0d0)         ; zero result has the sign of x
        (list -2d0 1d0 -0d0)
        (list 0d0 3d0 0d0)
        (list -0d0 3d0 -0d0)
        (list 3d0 double-float-positive-infinity 3d0)
        (list -3d0 double-float-negative-infinity -3d0)
        ;; Huge quotient.
        (list most-positive-double-float least-positive-double-float 0d0)
        ;; Tiny P, where the fix-up doubles AX instead of halving P.
        (list (* 3 least-positive-double-float)
              (* 2 least-positive-double-float)
              least-negative-double-float)
        (list (* 5 least-positive-double-float)
              (* 2 least-positive-double-float)
              least-positive-double-float)
        ;; Huge P, where 2P would overflow.
        (list most-positive-double-float most-positive-double-float 0d0)
        (list most-positive-double-float
              (* 0.75d0 most-positive-double-float)
              (- most-positive-double-float
                 (* 0.75d0 most-positive-double-float)))))

(defparameter *single-float-remainder-cases*
  (list (list 5f0 3f0 -1f0)
        (list 5f0 2f0 1f0)
        (list 7f0 2f0 -1f0)
        (list -4f0 2f0 -0f0)
        (list most-positive-single-float least-positive-single-float 0f0)
        (list (* 3 least-positive-single-float)
              (* 2 least-positive-single-float)
              least-negative-single-float)))

(defun remainder-failures (fn cases)
  "Return (X Y EXPECTED ACTUAL) for each case where (FN X Y) is not EQL
  to EXPECTED."
  (loop for (x y expected) in cases
        for actual = (funcall fn x y)
        unless (eql actual expected)
          collect (list x y expected actual)))

(deftest test-float-remainder.values ()
  (is (null (remainder-failures #'float-remainder
                                *double-float-remainder-cases*)))
  (is (null (remainder-failures #'float-remainder
                                *single-float-remainder-cases*))))

(deftest test-float-remainder.oracle-agrees ()
  (is (null (remainder-failures
             #'remainder-oracle
             (remove-if #'(lambda (case)
                            (float-infinity-p (second case)))
                        (append *double-float-remainder-cases*
                                *single-float-remainder-cases*))))))

(defun remainder-oracle-failures (xs ys)
  "Return (X Y EXPECTED ACTUAL) for each X in XS and Y in YS where
  FLOAT-REMAINDER disagrees with REMAINDER-ORACLE."
  (let ((failures '()))
    (dolist (x xs)
      (dolist (y ys)
        (let ((expected (remainder-oracle x y))
              (actual (float-remainder x y)))
          (unless (eql actual expected)
            (push (list x y expected actual) failures)))))
    (nreverse failures)))

(deftest test-float-remainder.oracle ()
  (let ((double-xs (append *double-float-zeros*
                           *double-float-subnormals*
                           *double-float-normals*
                           (list 1.5d0 2.5d0 3d0 7d0
                                 (float pi 1d0)
                                 (- (float pi 1d0))
                                 1d300 -1d300 1d-300 4503599627370495.5d0)))
        (double-ys (append *double-float-subnormals*
                           *double-float-normals*
                           (list 1.5d0 2d0 3d0 -3d0 0.1d0
                                 (float pi 1d0)
                                 1d-300 1d300)))
        (single-xs (append *single-float-zeros*
                           *single-float-subnormals*
                           *single-float-normals*
                           (list 1.5f0 2.5f0 3f0 7f0 1f30 1f-30)))
        (single-ys (append *single-float-subnormals*
                           *single-float-normals*
                           (list 1.5f0 2f0 -3f0 0.1f0 1f-30 1f30))))
    (is (null (remainder-oracle-failures double-xs double-ys)))
    (is (null (remainder-oracle-failures single-xs single-ys)))))

(deftest test-float-remainder.invalid ()
  (signals (floating-point-invalid-operation)
    (float-remainder double-float-positive-infinity 1d0))
  (signals (floating-point-invalid-operation)
    (float-remainder double-float-negative-infinity 1d0))
  (signals (floating-point-invalid-operation)
    (float-remainder 1d0 0d0))
  (signals (floating-point-invalid-operation)
    (float-remainder 1d0 -0d0))
  (signals (floating-point-invalid-operation)
    (float-remainder 0d0 0d0))
  (signals (floating-point-invalid-operation)
    (float-remainder double-float-positive-infinity 0d0))
  (signals (floating-point-invalid-operation)
    (float-remainder single-float-positive-infinity 1f0))
  (signals (floating-point-invalid-operation)
    (float-remainder 1f0 0f0))
  (with-invalid-masked
    (is (float-nan-p (float-remainder double-float-positive-infinity 1d0)))
    (is (float-nan-p (float-remainder 1d0 0d0)))
    (is (float-nan-p (float-remainder 1d0 -0d0)))
    (is (float-nan-p (float-remainder single-float-positive-infinity 1f0)))
    (is (float-nan-p (float-remainder 1f0 0f0)))))

(deftest test-float-remainder.nan ()
  (check-nan-propagates #'float-remainder))

(defun unsigned-bits (x)
  (etypecase x
    (single-float (ldb (byte 32 0) (bits x)))
    (double-float (ldb (byte 64 0) (bits x)))))

(deftest test-float-nan-get-payload ()
  (is (eql 5d0 (float-nan-get-payload
                (cl-ieee-754::make-double-float #x7ff8000000000005))))
  (is (eql 5d0 (float-nan-get-payload
                (cl-ieee-754::make-double-float #x7ff0000000000005))))
  (is (eql 5d0 (float-nan-get-payload
                (cl-ieee-754::make-double-float
                 (- #xfff8000000000005 (ash 1 64))))))
  (is (eql 0d0 (float-nan-get-payload
                (cl-ieee-754::make-double-float #x7ff8000000000000))))
  (is (eql (float (1- (ash 1 51)) 1d0)
           (float-nan-get-payload
            (cl-ieee-754::make-double-float #x7fffffffffffffff))))
  (is (eql 7f0 (float-nan-get-payload
                (cl-ieee-754::make-single-float #x7fc00007))))
  (is (eql 7f0 (float-nan-get-payload
                (cl-ieee-754::make-single-float #x7f800007))))
  (is (eql -1d0 (float-nan-get-payload 1d0)))
  (is (eql -1d0 (float-nan-get-payload 0d0)))
  (is (eql -1d0 (float-nan-get-payload double-float-positive-infinity)))
  (is (eql -1f0 (float-nan-get-payload 1f0))))

(deftest test-float-nan-set-payload ()
  (is (= #x7ff8000000000005 (unsigned-bits (float-nan-set-payload 5d0))))
  (is (= #x7ff8000000000000 (unsigned-bits (float-nan-set-payload 0d0))))
  (is (= #x7fffffffffffffff
         (unsigned-bits (float-nan-set-payload (float (1- (ash 1 51)) 1d0)))))
  (is (= #x7fc00007 (unsigned-bits (float-nan-set-payload 7f0))))
  (is (= #x7fc00000 (unsigned-bits (float-nan-set-payload 0f0)))))

(deftest test-float-nan-set-payload-signaling ()
  (is (= #x7ff0000000000005
         (unsigned-bits (float-nan-set-payload-signaling 5d0))))
  (is (= #x7ff7ffffffffffff
         (unsigned-bits (float-nan-set-payload-signaling
                         (float (1- (ash 1 51)) 1d0)))))
  (is (= #x7f800007 (unsigned-bits (float-nan-set-payload-signaling 7f0))))
  (is (float-signaling-nan-p (float-nan-set-payload-signaling 5d0))))

(deftest test-float-nan-set-payload.invalid ()
  (dolist (fn (list #'float-nan-set-payload #'float-nan-set-payload-signaling))
    (is (eql 0d0 (funcall fn 1.5d0)))
    (is (eql 0d0 (funcall fn -1d0)))
    (is (eql 0d0 (funcall fn (float (ash 1 51) 1d0))))
    (is (eql 0d0 (funcall fn 1d300)))
    (is (eql 0d0 (funcall fn double-float-positive-infinity)))
    (is (eql 0d0 (funcall fn (cl-ieee-754::make-double-float
                              #x7ff8000000000000))))
    (is (eql 0f0 (funcall fn 2.25f0)))
    (is (eql 0f0 (funcall fn (float (ash 1 22) 1f0)))))
  ;; A zero payload is invalid only for a signaling NaN, which would
  ;; otherwise be an infinity.
  (is (eql 0d0 (float-nan-set-payload-signaling 0d0)))
  (is (eql 0f0 (float-nan-set-payload-signaling 0f0))))

(deftest test-float-payload.round-trip ()
  (dolist (p (list 1d0 2d0 12345d0 (float (1- (ash 1 51)) 1d0)))
    (is (eql p (float-nan-get-payload (float-nan-set-payload p))))
    (is (eql p (float-nan-get-payload (float-nan-set-payload-signaling p)))))
  (dolist (p (list 1f0 99f0 (float (1- (ash 1 22)) 1f0)))
    (is (eql p (float-nan-get-payload (float-nan-set-payload p))))
    (is (eql p (float-nan-get-payload (float-nan-set-payload-signaling p))))))

(deftest test-float-payload.no-exceptions ()
  (dolist (thunk (list #'(lambda () (float-nan-get-payload
                                     (cl-ieee-754::make-double-float
                                      #x7ff0000000000005)))
                       #'(lambda () (float-nan-get-payload 1d0))
                       #'(lambda () (float-nan-set-payload 5d0))
                       #'(lambda () (float-nan-set-payload 1.5d0))
                       #'(lambda () (float-nan-set-payload-signaling 5d0))
                       #'(lambda () (float-nan-set-payload-signaling 2.25f0))))
    (is (null (accrued-exceptions thunk)))))

(defun run-tests ()
  "Run all the tests, printing only unexpected results and expected
  failures."
  (try (find-package "IEEE754-TESTS")
       :debug nil
       :print '(or unexpected (and expected failure))))
