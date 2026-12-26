;;;; IEEE-754 portability layer

(in-package #:cl-ieee-754)

;;; IEEE 754 binary32 constants describing the format.
(defconstant +binary32-k+ 32)                 ; storage width
(defconstant +binary32-p+ 24
  "Precision of single-float, including hidden bit")
(defconstant +binary32-emax+ 127
  "Maximum exponent for single-float")
(defconstant +binary32-emin+ (- 1 +binary32-emax+)
  "Minimum exponent for single-float")
(defconstant +binary32-bias+ 127
  "Exponent bias")
(defconstant +binary32-w+ 8)                  ; exponent field width
(defconstant +binary32-t+ 23)                 ; trailing significand width, p - 1

(defconstant +binary32-sign-byte+ (byte 1 31))
(defconstant +binary32-exponent-byte+ (byte 8 23))
(defconstant +binary32-significand-byte+ (byte 23 0))
(defconstant +binary32-quiet-bit-byte+ (byte 1 22))

(defconstant +binary32-biased-exponent-max+
  (1- (ash 1 +binary32-w+)))

;;; IEEE 754 binary64 constants describing the format.
(defconstant +binary64-k+ 64)
(defconstant +binary64-p+ 53)
(defconstant +binary64-emax+ 1023)
(defconstant +binary64-emin+ -1022)
(defconstant +binary64-bias+ 1023)
(defconstant +binary64-w+ 11)
(defconstant +binary64-t+ 52)

(defconstant +binary64-sign-byte+ (byte 1 63))
(defconstant +binary64-exponent-byte+ (byte 11 52))
(defconstant +binary64-significand-byte+ (byte 52 0))
(defconstant +binary64-quiet-bit-byte+ (byte 1 51))

(defconstant +binary64-biased-exponent-max+
  (1- (ash 1 +binary64-w+)))

;; Note: IEEE754-2008 recomments 1 for quiet NaN and 0 for signaling
;; NaN, but this isn't required.  For x86, sparc, ppc, and arm, 1 is
;; used, But Old MIPS and PA-RISC used 0.
(defconstant +float-quiet-bit-value+ 1
  "The value of the NaN quiet bit that denots a quiet NaN")

;;; SINGLE-FLOAT-BITS
;;;
;;;   Return the bits of a single-float as an integer
(defun single-float-bits (x)
  (declare (single-float x))
  (kernel::single-float-bits x))

(defun make-single-float (bits)
  (declare (type (signed-byte 32) bits))
  (kernel::make-single-float bits))

;;; DOUBLE-FLOAT-BITS
;;;
;;;   Return the bits of a double-float as an integer
(defun double-float-bits (x)
  (declare (double-float x))
  (multiple-value-bind (hi lo)
      (kernel::double-float-bits x)
    (logior (ash hi 32)
            lo)))

(defun make-double-float (bits)
  (declare (type (signed-byte 64) bits))
  (let ((lo (ldb (byte 32 0) bits))
        (hi (ash bits -32)))
    (kernel::make-double-float hi lo)))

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

