;;;; IEEE 754 format constants

(in-package #:cl-ieee-754)

;; Like DEFCONSTANT, but keep the existing value of NAME if it is
;; already bound.  For values such as byte specifiers that are not EQL
;; when recomputed.
;;
;; This works around an issue with sbcl complaining about redefining
;; constants.
(defmacro define-constant (name value &optional doc)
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

;;; Values returned by FLOAT-ILOGB for a zero and a NaN, as C's
;;; FP_ILOGB0 and FP_ILOGBNAN are on x86-64 with glibc.
(defconstant +fp-ilogb0+ (- (expt 2 31))
  "The value of FLOAT-ILOGB for a zero")
(defconstant +fp-ilogbnan+ (- (expt 2 31))
  "The value of FLOAT-ILOGB for a NaN")
