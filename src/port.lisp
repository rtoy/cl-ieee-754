;;;; IEEE-754 portability layer

(in-package #:cl-ieee-754)

;;; The following functions are implementation-specific and need to be
;;; updated to support each Lisp.

;;; SINGLE-FLOAT-BITS
;;;
;;;   Return the bits of a single-float as an integer
;;;
;;; MAKE-SINGLE-FLOAT
;;;
;;;   Create a single-float from a 32-bit signed integer.
;;;
;;; DOUBLE-FLOAT-BITS
;;;
;;;   Return the bits of a double-float as an integer
;;;
;;; MAKE-DOUBLE-FLOAT
;;;
;;;   Create a single-float from a 64-bit signed integer.

#+cmucl
(progn
  (defun single-float-bits (x)
    (kernel::single-float-bits x))
  (defun double-float-bits (x)
    (multiple-value-bind (hi lo)
        (kernel::double-float-bits x)
      (logior (ash hi 32) lo)))
  (defun make-single-float (bits)
    (kernel:make-single-float bits))
  (defun make-double-float (bits)
    (kernel:make-double-float (ash bits -32)
                              (ldb (byte 32 0) bits))))

#+ccl
(progn
  (defun single-float-bits (x)
    (let ((u (ccl::single-float-bits x)))
      (if (logbitp 31 u)
          (- u (ash 1 32))
          u)))
  (defun double-float-bits (x)
    (multiple-value-bind (hi lo)
        (ccl::double-float-bits x)
      (let ((u (logior (ash hi 32) lo)))
        (if (logbitp 63 u)
            (- u (ash 1 64))
            u))))
  (defun make-single-float (bits)
    (ccl::host-single-float-from-unsigned-byte-32
     (ldb (byte 32 0) bits)))
  (defun make-double-float (bits)
    (ccl::double-float-from-bits (ldb (byte 32 32) bits)
                                 (ldb (byte 32 0) bits))))

;; Leave this code here for now.  The idea is basically correct, but
;; (si:bits-single-float #x7f800001) quietly sets the invalid
;; exception while returning the correct NaN.
;;
;; The code below for ecl doesn't have this problem.
#+(and ecl nil)
(progn
  ;; ECL 24.5 and later.  These functions take and return unsigned
  ;; integers.
  (defun single-float-bits (x)
    (declare (single-float x))
    (let ((bits (si:single-float-bits x)))
      (if (logbitp 31 bits)
          (- bits (ash 1 32))
          bits)))
  (defun double-float-bits (x)
    (declare (double-float x))
    (let ((bits (si:double-float-bits x)))
      (if (logbitp 63 bits)
          (- bits (ash 1 64))
          bits)))
  (defun make-single-float (bits)
    (si:bits-single-float (ldb (byte 32 0) bits)))
  (defun make-double-float (bits)
    (si:bits-double-float (ldb (byte 64 0) bits))))

;;#+(and ecl #.(cl:if (cl:and (cl:find-package "SI")
;;                             (cl:find-symbol "BITS-SINGLE-FLOAT" "SI"))
;;                     '(:or) '(:and)))
#+ecl
(progn
  (ffi:clines "#include <fenv.h>")
  (defun single-float-bits (x)
    (declare (single-float x))
    (ffi:c-inline (x) (:float) :int32-t
      "{ union { float f; int32_t i; } u; u.f = #0; @(return) = u.i; }"))
  (defun double-float-bits (x)
    (declare (double-float x))
    (ffi:c-inline (x) (:double) :int64-t
      "{ union { double d; int64_t i; } u; u.d = #0; @(return) = u.i; }"))
  ;; ECL's float boxing compares the value with zero, which signals
  ;; invalid for a signaling NaN, so box with the traps held.
  (defun make-single-float (bits)
    (let ((b (ldb (byte 32 0) bits)))
      (ffi:c-inline (b) (:uint32-t) :object
        "{ union { float f; uint32_t i; } u; fenv_t env;
           u.i = #0;
           feholdexcept(&env);
           @(return) = ecl_make_single_float(u.f);
           fesetenv(&env); }")))
  (defun make-double-float (bits)
    (let ((b (ldb (byte 64 0) bits)))
      (ffi:c-inline (b) (:uint64-t) :object
        "{ union { double d; uint64_t i; } u; fenv_t env;
           u.i = #0;
           feholdexcept(&env);
           @(return) = ecl_make_double_float(u.d);
           fesetenv(&env); }"))))

#+sbcl
(progn
  (defun single-float-bits (x)
    (sb-kernel:single-float-bits x))
  (defun double-float-bits (x)
    (logior (ash (sb-kernel:double-float-high-bits x) 32)
            (sb-kernel:double-float-low-bits x)))
  (defun make-single-float (bits)
    (sb-kernel:make-single-float bits))
  (defun make-double-float (bits)
    (sb-kernel:make-double-float (ash bits -32)
                                 (ldb (byte 32 0) bits))))
