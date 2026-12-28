;;;; IEEE-754 portability layer

(in-package #:cl-ieee-754)

(defmacro define-constant (name value &optional doc)
  "Like DEFCONSTANT, but keep the existing value of NAME if it is
  already bound.  For values such as byte specifiers that are not EQL
  when recomputed."
  `(defconstant ,name (if (boundp ',name) (symbol-value ',name) ,value)
     ,@(when doc (list doc))))

;;; IEEE 754 binary32 constants describing the format.
(defconstant +binary32-k+ 32
  "Number of bits in a 32-bit float")
(defconstant +binary32-p+ 24
  "Precision of single-float, including hidden bit")
(defconstant +binary32-emax+ 127
  "Maximum exponent for 32-bit float")
(defconstant +binary32-emin+ (- 1 +binary32-emax+)
  "Minimum exponent for 32-bit float")
(defconstant +binary32-bias+ 127
  "Exponent bias for 32-bit float")
(defconstant +binary32-w+ 8
  "Number of bits in the exponent of a 32-bit float")
(defconstant +binary32-t+ 23
  "Number of bits in the significand of a 32-bit float excluding the
  hidden bit")

(define-constant +binary32-sign-byte+ (byte 1 31)
  "The sign bit of a 32-bit float")
(define-constant +binary32-exponent-byte+ (byte 8 23)
  "The bits of the exponent for a 32-bit float")
(define-constant +binary32-significand-byte+ (byte 23 0)
  "The bits of the significand for a 32-bit float")
(define-constant +binary32-quiet-bit-byte+ (byte 1 22)
  "The quiet bit for NaN for a 32-bit float")

(defconstant +binary32-biased-exponent-max+
  (1- (ash 1 +binary32-w+))
  "The maximum biased exponent for a 32-bit float")

;;; IEEE 754 binary64 constants describing the format.
(defconstant +binary64-k+ 64
  "Number of bits in a 64-bit float")
(defconstant +binary64-p+ 53
  "Precision of single-float, including hidden bit")
(defconstant +binary64-emax+ 1023
  "Maximum exponent for 64-bit float")
(defconstant +binary64-emin+ (- 1 +binary64-emax+)
  "Minimum exponent for 64-bit float")
(defconstant +binary64-bias+ 1023
  "Exponent bias for 64-bit float")
(defconstant +binary64-w+ 11
  "Number of bits in the exponent of a 64-bit float")
(defconstant +binary64-t+ 52
  "Number of bits in the significand of a 64-bit float excluding the
  hidden bit")

(define-constant +binary64-sign-byte+ (byte 1 63)
  "The sign bit of a 64-bit float")
(define-constant +binary64-exponent-byte+ (byte 11 52)
  "The bits of the exponent for a 64-bit float")
(define-constant +binary64-significand-byte+ (byte 52 0)
  "The bits of the significand for a 64-bit float")
(define-constant +binary64-quiet-bit-byte+ (byte 1 51)
  "The quiet bit for NaN for a 64-bit float")

(defconstant +binary64-biased-exponent-max+
  (1- (ash 1 +binary64-w+))
  "The maximum biased exponent for a 64-bit float")

;; Note: IEEE754-2008 recomments 1 for quiet NaN and 0 for signaling
;; NaN, but this isn't required.  For x86, sparc, ppc, and arm, 1 is
;; used, But Old MIPS and PA-RISC used 0.
(defconstant +float-quiet-bit-value+ 1
  "The value of the NaN quiet bit that denots a quiet NaN")

(declaim (notinline %signal-invalid))
(defun %signal-invalid (x)
  "Return (+ X X), so that a signaling NaN X signals invalid."
  (+ x x))
    
(declaim (notinline %signal-underflow))
(defun %signal-underflow (tiny)
  "Signal underflow.  TINY MUST be the least positive float."
  ;; Doing it this way prevents smart compilers from constant-folding
  ;; away this multiplication.
  (* tiny (float 1/2 tiny)))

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
;;;   Create a single-float from a 32-bit signed integer.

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

  
