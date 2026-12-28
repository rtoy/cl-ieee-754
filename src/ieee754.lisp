;;;; IEEE-754 utilities

(in-package #:cl-ieee-754)

(declaim (notinline %signal-invalid))
(defun %signal-invalid (x)
  "Return (+ X X), so that a signaling NaN X signals invalid."
  (+ x x))

(declaim (notinline %signal-invalid-operation))
(defun %signal-invalid-operation (inf)
  "Return (- INF INF).  INF must be an infinity, so that this signals
  invalid."
  (- inf inf))

(declaim (notinline %signal-underflow))
(defun %signal-underflow (tiny)
  "Signal underflow.  TINY MUST be the least positive float."
  ;; Doing it this way prevents smart compilers from constant-folding
  ;; away this multiplication.
  (* tiny (float 1/2 tiny)))

;;; FLOAT-NAN-P -- Public
(defun float-nan-p (x)
  "Return non-NIL when X is a quiet or signaling NaN"
  (declare (float x))
  ;; The exponent must be all ones, and the significand cannot be 0.
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       (and (= (ldb +binary32-exponent-byte+ bits)
               (ldb (byte +binary32-w+ 0) -1))
            (not (zerop (ldb +binary32-significand-byte+ bits))))))
    (double-float
     (let ((bits (double-float-bits x)))
       (and (= (ldb +binary64-exponent-byte+ bits)
               (ldb (byte +binary64-w+ 0) -1))
            (not (zerop (ldb +binary64-significand-byte+ bits))))))))

;;; FLOAT-SIGNALING-NAN-P -- Public
(defun float-signaling-nan-p (x)
  "Return non-NIL when X is a signaling NaN"
  (declare (float x))
  ;; The exponent must be all ones, and the significand cannot be 0,
  ;; like a general NaN, but the quiet bit must have the quiet bit
  ;; value.  The quiet bit value depends on the architecture.
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       (and (= (ldb +binary32-exponent-byte+ bits)
               (ldb (byte +binary32-w+ 0) -1))
            (not (zerop (ldb +binary32-significand-byte+ bits)))
            (/= (ldb +binary32-quiet-bit-byte+ bits)
               +float-quiet-bit-value+))))
    (double-float
     (let ((bits (double-float-bits x)))
       (and (= (ldb +binary64-exponent-byte+ bits)
               (ldb (byte +binary64-w+ 0) -1))
            (not (zerop (ldb +binary64-significand-byte+ bits)))
            (/= (ldb +binary64-quiet-bit-byte+ bits)
               +float-quiet-bit-value+))))))

;;; FLOAT-INFINITY-P -- Public
(defun float-infinity-p (x)
  "Return non-NIL when X is a positive or negative infinity value"
  (declare (float x))
  ;; The exponent must be all ones, and the significand must be 0
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       (and (= (ldb +binary32-exponent-byte+ bits)
               (ldb (byte +binary32-w+ 0) -1))
            (zerop (ldb +binary32-significand-byte+ bits)))))
    (double-float
     (let ((bits (double-float-bits x)))
       (and (= (ldb +binary64-exponent-byte+ bits)
               (ldb (byte +binary64-w+ 0) -1))
            (zerop (ldb +binary64-significand-byte+ bits)))))))

;;; FLOAT-FINITE-P -- Public
(defun float-finite-p (x)
  "Returns non-NIL if X is not a NaN nor infinity"
  (declare (float x))
  ;; Exponent field is not all ones.
  (etypecase x
    (single-float
     (let ((e (ldb +binary32-exponent-byte+ (single-float-bits x))))
       (not (= e (ldb (byte +binary32-w+ 0) -1)))))
    (double-float
     (let ((e (ldb +binary64-exponent-byte+ (double-float-bits x))))
       (not (= e (ldb (byte +binary64-w+ 0) -1)))))))

;;; FLOAT-NORMAL-P -- Public
(defun float-normal-p (x)
  "Returns non-NIL if X is an IEEE-754 normal number.  That is X is not
  zero, subnormal, NaN, or infinity."
  (declare (float x))
  ;; Exponent field is neither all zeroes nor all ones.
  (etypecase x
    (single-float
     (let ((e (ldb +binary32-exponent-byte+ (single-float-bits x))))
       (not (or (zerop e)
                (= e
                   (ldb (byte +binary32-w+ 0) -1))))))
    (double-float
     (let ((e (ldb +binary64-exponent-byte+ (double-float-bits x))))
       (not (or (zerop e)
                (= e
                   (ldb (byte +binary64-w+ 0) -1))))))))

;;; FLOAT-SUBNORMAL-P -- Public
(defun float-subnormal-p (x)
  "Return non-NIL if X is a subnormal (denormal) number"
  (declare (float x))
  ;; Exponent is all zeroes, but significand is not zero.
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       (and (zerop (ldb +binary32-exponent-byte+ bits))
            (not (zerop (ldb +binary32-significand-byte+ bits))))))
    (double-float
     (let ((bits (double-float-bits x)))
       (and (zerop (ldb +binary64-exponent-byte+ bits))
            (not (zerop (ldb +binary64-significand-byte+ bits))))))))


;;; FLOAT-CLASS -- Public
(defun float-class (x)
  "Return the IEEE 754 class of the float X as a keyword.  The value is
  one of

    :SIGNALING-NAN       a signaling NaN
    :QUIET-NAN           a quiet NaN
    :NEGATIVE-INFINITY   negative infinity
    :NEGATIVE-NORMAL     a negative normal number
    :NEGATIVE-SUBNORMAL  a negative subnormal number
    :NEGATIVE-ZERO       negative zero
    :POSITIVE-ZERO       positive zero
    :POSITIVE-SUBNORMAL  a positive subnormal number
    :POSITIVE-NORMAL     a positive normal number
    :POSITIVE-INFINITY   positive infinity

  The sign of a NaN does not affect its class.  X is examined by its
  bit pattern only, so no floating-point exception is signaled, even
  for a signaling NaN."
  (declare (float x))
  (flet ((classify (bits exponent-byte significand-byte exponent-max quiet-bit-byte)
           (let ((e (ldb exponent-byte bits))
                 (sig (ldb significand-byte bits))
                 (minusp (minusp bits)))
             (cond ((= e exponent-max)
                    ;; Exponent is the max value.  Hence, the float is
                    ;; a NaN or an infinity.
                    (cond ((not (zerop sig))
                           ;; Significand is not 0, so it's a quiet or signaling NaN.
                           (if (= (ldb quiet-bit-byte bits)
                                  +float-quiet-bit-value+)
                               :quiet-nan
                               :signaling-nan))
                          (minusp
                           ;; Significand is 0 and the number is
                           ;; negative.  It's negative infinity.
                           :negative-infinity)
                          (t
                           ;; Otherwise, it's positive infinity.
                           :positive-infinity)))
                   ((plusp e)
                    ;; Exponent is strictly positive.  It's a normal
                    ;; number, either positive or negative.
                    (if minusp
                        :negative-normal
                        :positive-normal))
                   ((not (zerop sig))
                    ;; Exponent is 0, and the significand is not 0.
                    ;; Hence it is a subnormal number.
                    (if minusp
                        :negative-subnormal
                        :positive-subnormal))
                   (t
                    ;; Exponent is 0 and significand is 0.  It's a
                    ;; signed zero.
                    (if minusp
                        :negative-zero
                        :positive-zero))))))
    (etypecase x
      (single-float
       (classify (single-float-bits x)
                 +binary32-exponent-byte+
                 +binary32-significand-byte+
                 +binary32-biased-exponent-max+
                 +binary32-quiet-bit-byte+))
      (double-float
       (classify (double-float-bits x)
                 +binary64-exponent-byte+
                 +binary64-significand-byte+
                 +binary64-biased-exponent-max+
                 +binary64-quiet-bit-byte+)))))

(defun float-total-order (x y)
  "Return true if X precedes or equals Y in the IEEE 754 total order
  (totalOrder).  X and Y must be floats of the same format.  The order
  is

    -NaN < -infinity < negative numbers < -0 < +0
         < positive numbers < +infinity < +NaN

  Among NaNs of the same sign, signaling NaNs are nearer to zero than
  quiet NaNs, and otherwise NaNs are ordered by payload.  The
  comparison uses only the bit patterns, so no floating-point exception
  is signaled, even for a signaling NaN."
  (declare (float x y))
  (assert (eq (type-of x)
              (type-of y)))
  (flet ((order-key (f)
           ;; Given the bits of a float as a signed integer, we have:
           ;;
           ;;   * Positive floats already sort correctly because a
           ;;     larger magnitude means a larger integer.
           ;;   * Negative floats have the sign bit set, so the bits
           ;;     form a negative integers.  This makes them all less
           ;;     than the positive floats.  But among themselves,
           ;;     they're in the wrong order.  To fix this, flip all
           ;;     the bits.  Then they compare correctly.
           (etypecase f
             (single-float
              (let ((bits (single-float-bits f)))
                (if (minusp bits)
                    (logxor bits #x7fffffff)
                    bits)))
             (double-float
              (let ((bits (double-float-bits f)))
                (if (minusp bits)
                    (logxor bits #x7fffffffffffffff)
                    bits))))))
    (<= (order-key x)
        (order-key y))))

(defun float-total-order-mag (x y)
  "Return true if the absolute value of X precedes or equals the
  absolute value of Y in the IEEE 754 total order (totalOrderMag).
  This is (FLOAT-TOTAL-ORDER (FLOAT-ABS X) (FLOAT-ABS Y)), so the order
  is

    0 < subnormals < normals < infinity < signaling NaNs < quiet NaNs

  and X and its negation compare equal.  X and Y must be floats of the
  same format.  No floating-point exception is signaled, even for a
  signaling NaN."
  (declare (float x y))
  (assert (eq (type-of x)
              (type-of y)))
  (flet ((order-key (f)
           ;; We get the sorting of the magnitude by extracting the
           ;; bits, excluding the sign bit so the answer is an
           ;; unsigned integer.  This compares magnitudes correctly.
           (etypecase f
             (single-float
              (ldb (byte 31 0)
                   (single-float-bits f)))
             (double-float
              (ldb (byte 63 0)
                   (double-float-bits f))))))
    (<= (order-key x)
        (order-key y))))

(defun float-fminimum (x y)
  "Return the lesser of the floats X and Y (IEEE 754 minimum, C
  fminimum).  -0 is treated as less than +0.  If either argument is a
  NaN, return a quiet NaN, signaling invalid if either is a signaling
  NaN."
  (declare (float x y))
  (if (or (float-nan-p x)
          (float-nan-p y))
      (+ x y)
      (if (float-total-order x y)
          x y)))

(defun float-fminimum-mag (x y)
  "Return whichever of the floats X and Y has the lesser absolute value
  (IEEE 754 minimumMagnitude, C fminimum_mag).  If the absolute values
  are equal, return (FLOAT-FMINIMUM X Y), so that the negative value is
  chosen.  If either argument is a NaN, return a quiet NaN, signaling
  invalid if either is a signaling NaN."
  (declare (float x y))
  (if (or (float-nan-p x)
          (float-nan-p y))
      (+ x y)
      (let ((x<=y (float-total-order-mag x y))
            (y<=x (float-total-order-mag y x)))
        ;; Need to handle ties specially.  So call total-order-mag
        ;; twice.  Then if x<=y and y<=x, we know that they're equal,
        ;; and use fminimum to decide.  Otherwise the comparison tells
        ;; us already which number to choose for the minimum.
        (cond ((and x<=y y<=x)
               (float-fminimum x y))
              (x<=y
               x)
              (t
               y)))))

(defun float-fminimum-num (x y)
  "Return the lesser of the floats X and Y, treating a NaN as missing
  data (IEEE 754 minimumNumber, C fminimum_num).  -0 is treated as less
  than +0.  If exactly one argument is a NaN, return the other.  If
  both are NaNs, return a quiet NaN.  Signal invalid if either argument
  is a signaling NaN, even when the other argument is returned."
  (declare (float x y))
  (let ((x-nan-p (float-nan-p x))
        (y-nan-p (float-nan-p y)))
    (cond ((and x-nan-p y-nan-p)
           (+ x y))
          (x-nan-p
           (%signal-invalid x)
           y)
          (y-nan-p
           (%signal-invalid y)
           x)
          (t
           (if (float-total-order x y)
               x y)))))

(defun float-fminimum-mag-num (x y)
  "Return whichever of the floats X and Y has the lesser absolute value,
  treating a NaN as missing data (IEEE 754 minimumMagnitudeNumber, C
  fminimum_mag_num).  If the absolute values are equal, return
  (FLOAT-FMINIMUM X Y), so that the negative value is chosen.  If
  exactly one argument is a NaN, return the other.  If both are NaNs,
  return a quiet NaN.  Signal invalid if either argument is a signaling
  NaN, even when the other argument is returned."
  (declare (float x y))
  (let ((x-nan-p (float-nan-p x))
        (y-nan-p (float-nan-p y)))
    (cond ((and x-nan-p y-nan-p)
           (+ x y))
          (x-nan-p
           (%signal-invalid x)
           y)
          (y-nan-p
           (%signal-invalid y)
           x)
          (t
           (float-fminimum-mag x y)))))

(defun float-fmaximum (x y)
  "Return the greater of the floats X and Y (IEEE 754 maximum, C
  fmaximum).  -0 is treated as less than +0.  If either argument is a
  NaN, return a quiet NaN, signaling invalid if either is a signaling
  NaN."
  (declare (float x y))
  (if (or (float-nan-p x)
          (float-nan-p y))
      (+ x y)
      (if (float-total-order x y)
          y x)))

(defun float-fmaximum-mag (x y)
  "Return whichever of the floats X and Y has the greater absolute value
  (IEEE 754 maximumMagnitude, C fmaximum_mag).  If the absolute values
  are equal, return (FLOAT-FMAXIMUM X Y), so that the positive value is
  chosen.  If either argument is a NaN, return a quiet NaN, signaling
  invalid if either is a signaling NaN."
  (declare (float x y))
  (if (or (float-nan-p x)
          (float-nan-p y))
      (+ x y)
      (let ((x<=y (float-total-order-mag x y))
            (y<=x (float-total-order-mag y x)))
        (cond ((and x<=y y<=x)
               (float-fmaximum x y))
              (x<=y
               y)
              (t
               x)))))

(defun float-fmaximum-num (x y)
  "Return the greater of the floats X and Y, treating a NaN as missing
  data (IEEE 754 maximumNumber, C fmaximum_num).  -0 is treated as less
  than +0.  If exactly one argument is a NaN, return the other.  If
  both are NaNs, return a quiet NaN.  Signal invalid if either argument
  is a signaling NaN, even when the other argument is returned."
  (declare (float x y))
  (let ((x-nan-p (float-nan-p x))
        (y-nan-p (float-nan-p y)))
    (cond ((and x-nan-p y-nan-p)
           (+ x y))
          (x-nan-p
           (%signal-invalid x)
           y)
          (y-nan-p
           (%signal-invalid y)
           x)
          (t
           (if (float-total-order x y)
               y x)))))

(defun float-fmaximum-mag-num (x y)
  "Return whichever of the floats X and Y has the greater absolute value,
  treating a NaN as missing data (IEEE 754 maximumMagnitudeNumber, C
  fmaximum_mag_num).  If the absolute values are equal, return
  (FLOAT-FMAXIMUM X Y), so that the positive value is chosen.  If
  exactly one argument is a NaN, return the other.  If both are NaNs,
  return a quiet NaN.  Signal invalid if either argument is a signaling
  NaN, even when the other argument is returned."
  (declare (float x y))
  (let ((x-nan-p (float-nan-p x))
        (y-nan-p (float-nan-p y)))
    (cond ((and x-nan-p y-nan-p)
           (+ x y))
          (x-nan-p
           (%signal-invalid x)
           y)
          (y-nan-p
           (%signal-invalid y)
           x)
          (t
           (float-fmaximum-mag x y)))))

(defun float-negate (x)
  "Return the float X with its sign bit inverted (IEEE 754 negate).
  Unlike (- X), this changes only the sign bit, even for a NaN, so the
  payload is preserved and no floating-point exception is signaled,
  even for a signaling NaN.  (FLOAT-NEGATE 0d0) is -0d0."
  (declare (float x))
  ;; Just flip the sign bit of the float.
  (etypecase x
    (single-float
     (let* ((bits (single-float-bits x)))
       (make-single-float
        (logxor bits (- (ash 1 (1- +binary32-k+)))))))
    (double-float
     (let* ((bits (double-float-bits x)))
       (make-double-float
        (logxor bits (- (ash 1 (1- +binary64-k+)))))))))

(defun float-abs (x)
  "Return the float X with its sign bit cleared (IEEE 754 abs).  Unlike
  (ABS X), this changes only the sign bit, even for a NaN, so the
  payload is preserved and no floating-point exception is signaled,
  even for a signaling NaN.  (FLOAT-ABS -0d0) is 0d0."
  (declare (float x))
  ;; Just get the bits of the float, excluding the sign bit, which
  ;; makes the sign bit effectively 0.  Use that to create the
  ;; corresponding float.
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       (make-single-float (ldb (byte (1- +binary32-k+) 0)
                               bits))))
    (double-float
     (let ((bits (double-float-bits x)))
       (make-double-float (ldb (byte (1- +binary64-k+) 0)
                               bits))))))

;;; Copy the sign of Y to X
(defun float-copy-sign (x y)
 "Return the float X with the sign bit of Y (IEEE 754 copySign, C
  copysign).  The result has the format of X.  Only the sign bit
  changes, even for a NaN, so the payload of X is preserved and no
  floating-point exception is signaled, even if X or Y is a signaling
  NaN.  The sign of Y is taken from its sign bit, so it can be a zero
  or a NaN: (FLOAT-COPY-SIGN 1d0 -0d0) is -1d0."
  (declare (float x y))
  (assert (eq (type-of x)
              (type-of y)))
  ;; Get the magnitude of X.  If Y is negative, set the sign bit of X
  ;; to be 1.
  (etypecase x
    (single-float
     (let ((mag (ldb (byte (1- +binary32-k+) 0)
                     (single-float-bits x))))
       (make-single-float
        (if (minusp (single-float-bits y))
            (logior mag (- (ash 1 (1- +binary32-k+))))
            mag))))
    (double-float
     (let ((mag (ldb (byte (1- +binary64-k+) 0)
                     (double-float-bits x))))
       (make-double-float
        (if (minusp (double-float-bits y))
            (logior mag (- (ash 1 (1- +binary64-k+))))
            mag))))))

(defun float-next-up (x)
  "Return the least float of the format of X that is greater than X
  (IEEE 754 nextUp).  (FLOAT-NEXT-UP -0d0) and (FLOAT-NEXT-UP 0d0) are
  both LEAST-POSITIVE-DOUBLE-FLOAT.  The next float after the largest
  finite value is +infinity, +infinity is returned unchanged, and the
  next float after -infinity is the most negative finite value.  No
  exception is signaled, except that a signaling NaN signals invalid.
  A NaN returns a quiet NaN."
  (declare (float x))
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       (cond ((float-nan-p x)
              ;; Return NaN, possibly signaling invalid
              (+ x x))
             ((and (plusp bits) (float-infinity-p x))
              ;; Positive infinity stays positive-infinity.
              x)
             ((= bits (- (ash 1 (1- +binary32-k+))))
              ;; -0.0 becomes least-positive float
              (make-single-float 1))
             ((minusp bits)
              ;; If the number is negative, subtract 1 to make it more
              ;; positive.
              (make-single-float (1- bits)))
             (t
              ;; If the number is positive, add one to get the next
              ;; number.
              (make-single-float (1+ bits))))))
    (double-float
     (let ((bits (double-float-bits x)))
       (cond ((float-nan-p x)
              (+ x x))
             ((and (plusp bits) (float-infinity-p x))
              x)
             ((= bits (- (ash 1 (1- +binary64-k+))))
              (make-double-float 1))
             ((minusp bits)
              (make-double-float (1- bits)))
             (t
              (make-double-float (1+ bits))))))))

(defun float-next-down (x)
  "Return the greatest float of the format of X that is less than X
  (IEEE 754 nextDown).  (FLOAT-NEXT-DOWN 0d0) and (FLOAT-NEXT-DOWN
  -0d0) are both LEAST-NEGATIVE-DOUBLE-FLOAT.  The next float below
  the most negative finite value is -infinity, -infinity is returned
  unchanged, and the next float below +infinity is the largest finite
  value.  No exception is signaled, except that a signaling NaN
  signals invalid.  A NaN returns a quiet NaN."
  (declare (float x))
  (float-negate (float-next-up (float-negate x))))

(defun float-next-after (x y)
  "Return the next float after X in the direction of Y, as C99
  nextafter does.  If X and Y are equal, return Y, so that
  (FLOAT-NEXT-AFTER 0d0 -0d0) is -0d0.  If either argument is a NaN,
  return a quiet NaN, signaling invalid if either is a signaling NaN.
  Unlike FLOAT-NEXT-UP and FLOAT-NEXT-DOWN, this signals overflow and
  inexact when X is finite and the result is infinite, and underflow
  and inexact when the result is subnormal or zero."
  (declare (float x y))
  (cond ((or (float-nan-p x)
             (float-nan-p y))
         ;; If either is NaN, return a NaN, possibly signaling invalid.
         (+ x y))
        ((= x y)
         ;; If they're equal, return Y.  This handles the case of
         ;; nextAfter(0.0, -0.0) being -0.0 and nextAfter(-0.0, 0.0)
         ;; being +0.0.  This follows C.  The IEEE754-1985 appendix
         ;; returned X instead.  That doesn't seem quite right.
         y)
        (t
         ;; Compute a tentative result R, using nextUp or nextDown
         ;; depending on whether X < Y or not.  Basically the sign of
         ;; X - Y determines whether we want to go down (negative) or
         ;; up (positive).
         (let ((r (if (< x y)
                      (float-next-up x)
                      (float-next-down x))))
           (cond ((and (float-infinity-p r)
                       (not (float-infinity-p x)))
                  ;; X is the largest finite value, so this overflows
                  ;; to the same infinity as R.
                  (* x 2))
                 ((or (zerop r)
                      (float-subnormal-p r))
                  ;; Signal underflow (if enabled) if the result is a
                  ;; subnormal.  Otherwise, just return the value.
                  (%signal-underflow (etypecase x
                                       (single-float least-positive-single-float)
                                       (double-float least-positive-double-float)))
                  r)
                 (t
                  ;; Non-exceptional case:  return R.
                  r))))))

(defun %float-exponent (x)
  "Return the unbiased exponent of the finite, nonzero float X as an
  integer, as if its significand were normalized to [1, 2)."
  (etypecase x
    (single-float
     (let* ((bits (single-float-bits x))
            (e (ldb +binary32-exponent-byte+ bits)))
       ;; For non-zero (biased) exponent, return the unbiased
       ;; exponent.  Otherwise we have a subnormal number and need to
       ;; adjust the exponent by the number of significant bits in the
       ;; significand.
       (if (zerop e)
           (- (integer-length (ldb +binary32-significand-byte+ bits))
              (- +binary32-p+ +binary32-emin+))
           (- e +binary32-bias+))))
    (double-float
     (let* ((bits (double-float-bits x))
            (e (ldb +binary64-exponent-byte+ bits)))
       (if (zerop e)
           (- (integer-length (ldb +binary64-significand-byte+ bits))
              (- +binary64-p+ +binary64-emin+))
           (- e +binary64-bias+))))))

(defun float-logb (x)
  "Return the exponent of the float X as a float of the same format
  (IEEE 754 logB, C logb).  This is the unbiased exponent of X, as if
  its significand were normalized to [1, 2) and its exponent range were
  unbounded, so it is the floor of log2 |X|.  (FLOAT-LOGB 1d0) is 0d0,
  (FLOAT-LOGB 5d0) is 2d0, and (FLOAT-LOGB LEAST-POSITIVE-DOUBLE-FLOAT)
  is -1074d0.  The logb of infinity is +infinity, and the logb of zero
  is -infinity, signaling division-by-zero.  A NaN returns a quiet NaN,
  signaling invalid for a signaling NaN."
  (declare (float x))
  (cond ((float-nan-p x)
         ;; Return NaN, possibly signaling invalid.
         (+ x x))
        ((float-infinity-p x)
         ;; For infinities, return +infinity
         (float-abs x))
        ((zerop x)
         ;; For zero (of either sign), return -infinity if overflows
         ;; are disabled.
         (/ -1 (float-abs x)))
        (t
         (float (%float-exponent x) x))))

(defun float-ilogb (x)
  "Return the exponent of the float X as an integer (IEEE 754 logB with
  an integer result, C ilogb).  This is the same value as FLOAT-LOGB
  for a finite, nonzero X: from -126 to 127 for a normal single-float,
  from -149 to -127 for a subnormal single-float, from -1022 to 1023
  for a normal double-float, and from -1074 to -1023 for a subnormal
  double-float.  For a zero, an infinity or a NaN, signal invalid and
  return +FP-ILOGB0+ for a zero, (1- (EXPT 2 31)) for an infinity, and
  +FP-ILOGBNAN+ for a NaN, as C does.  These are all outside the range
  for finite values."
  (declare (float x))
  (cond ((or (float-nan-p x) (float-infinity-p x) (zerop x))
         (%signal-invalid-operation
          (etypecase x
            (single-float (make-single-float #x7f800000))
            (double-float (make-double-float #x7ff0000000000000))))
         (cond ((float-nan-p x) +fp-ilogbnan+)
               ((float-infinity-p x) (1- (expt 2 31)))
               (t +fp-ilogb0+)))
        (t
         (%float-exponent x))))

(defun float-scalb (x n)
  "Return X * 2^N for the float X and the integer N, rounded once to
  the format of X in the current rounding mode (IEEE 754 scaleB, C
  scalbn).  N can be any integer.  Overflow, underflow and inexact are
  signaled as for a single multiplication, so the result is exact
  unless it overflows or is subnormal.  Infinities and zeros are
  returned unchanged.  A NaN returns a quiet NaN, signaling invalid for
  a signaling NaN."
  (declare (float x) (integer n))
  (etypecase x
    (single-float
     (let ((y x))
       ;; Compute X * 2^N with one rounding, multiplying only by
       ;; powers of two that are normal floats.  If N > EMAX, multiply
       ;; by 2^EMAX up to twice, then clamp N to EMAX.  If N < EMIN,
       ;; multiply by 2^(EMIN + P) up to twice, then clamp N to EMIN;
       ;; these steps keep intermediate results out of the subnormal
       ;; range, so they are exact and there is no double rounding.
       ;; The final multiplication by 2^N does the only rounding and
       ;; raises the IEEE exceptions.  (Same as musl's scalbn.)
       ;;
       ;; Clamping N is safe: after two steps, any N still out of range
       ;; overflows or underflows, and so does the clamped N, to the same
       ;; result with the same exceptions.
       (cond ((> n +binary32-emax+)
              ;; Scale Y by 2^emax, and decrement N.
              (setf y (* y (scale-float 1f0 +binary32-emax+))
                    n (- n +binary32-emax+))
              ;; If N is still big, scale again.
              (when (> n +binary32-emax+)
                (setf y (* y (scale-float 1f0 +binary32-emax+))
                      n (- n +binary32-emax+))
                ;; If N is still big, clamp to emax.
                (when (> n +binary32-emax+)
                  (setf n +binary32-emax+))))
             ((< n +binary32-emin+)
              ;; Scale Y by 2^(emin+32), which is a normal number.
              ;; Adjust N by this scaling.
              (setf y (* y (scale-float 1f0 (+ +binary32-emin+ +binary32-p+)))
                    n (- n (+ +binary32-emin+ +binary32-p+)))
              ;; If N is still too small, scale again.
              (when (< n +binary32-emin+)
                (setf y (* y (scale-float 1f0 (+ +binary32-emin+ +binary32-p+)))
                      n (- n (+ +binary32-emin+ +binary32-p+)))
                ;; If N is still negative, clamp to min.
                (when (< n +binary32-emin+)
                  (setf n +binary32-emin+)))))
       ;; Finally scaling, possibly causing underflow or overflow.
       ;; This last scaling can introduce rounding.
       (* y (scale-float 1f0 n))))
    (double-float
     (let ((y x))
       (cond ((> n +binary64-emax+)
              (setf y (* y (scale-float 1d0 +binary64-emax+))
                    n (- n +binary64-emax+))
              (when (> n +binary64-emax+)
                (setf y (* y (scale-float 1d0 +binary64-emax+))
                      n (- n +binary64-emax+))
                (when (> n +binary64-emax+)
                  (setf n +binary64-emax+))))
             ((< n +binary64-emin+)
              (setf y (* y (scale-float 1d0 (+ +binary64-emin+ +binary64-p+)))
                    n (- n (+ +binary64-emin+ +binary64-p+)))
              (when (< n +binary64-emin+)
                (setf y (* y (scale-float 1d0 (+ +binary64-emin+ +binary64-p+)))
                      n (- n (+ +binary64-emin+ +binary64-p+)))
                (when (< n +binary64-emin+)
                  (setf n +binary64-emin+)))))
       (* y (scale-float 1d0 n))))))

(defun %unordered-p (x y)
  "Return true if X or Y is a NaN, signaling invalid if either is a
  signaling NaN."
  (let ((x-nan-p (float-nan-p x))
        (y-nan-p (float-nan-p y)))
    (when (and x-nan-p (float-signaling-nan-p x))
      (%signal-invalid x))
    (when (and y-nan-p (float-signaling-nan-p y))
      (%signal-invalid y))
    (or x-nan-p y-nan-p)))

;;; The following functions do quiet comparisons so that NaN values
;;; don't signal unless it's a signaling NaN.

(defun float-quiet-< (x y)
  "Return true if X is less than Y.  Return false if either is a NaN,
  signaling invalid only for a signaling NaN (IEEE compareQuietLess)."
  (declare (float x y))
  (and (not (%unordered-p x y))
       (< x y)))

(defun float-quiet-<= (x y)
  "Return true if X is less than or equal to Y.  Return false if either
  is a NaN, signaling invalid only for a signaling NaN (IEEE
  compareQuietLessEqual)."
  (declare (float x y))
  (and (not (%unordered-p x y))
       (<= x y)))

(defun float-quiet-> (x y)
  "Return true if X is greater than Y.  Return false if either is a
  NaN, signaling invalid only for a signaling NaN (IEEE
  compareQuietGreater)."
  (declare (float x y))
  (and (not (%unordered-p x y))
       (> x y)))

(defun float-quiet->= (x y)
  "Return true if X is greater than or equal to Y.  Return false if
  either is a NaN, signaling invalid only for a signaling NaN (IEEE
  compareQuietGreaterEqual)."
  (declare (float x y))
  (and (not (%unordered-p x y))
       (>= x y)))

(defun float-quiet-= (x y)
  "Return true if X equals Y.  Return false if either is a NaN,
  signaling invalid only for a signaling NaN (IEEE
  compareQuietEqual)."
  (declare (float x y))
  (and (not (%unordered-p x y))
       (= x y)))

(defun float-quiet-/= (x y)
  "Return true if X does not equal Y.  Return true if either is a NaN,
  signaling invalid only for a signaling NaN (IEEE
  compareQuietNotEqual)."
  (declare (float x y))
  (or (%unordered-p x y)
      (/= x y)))

(defun float-quiet-unordered (x y)
  "Return true if X or Y is a NaN, signaling invalid only for a
  signaling NaN (IEEE compareQuietUnordered)."
  (declare (float x y))
  (%unordered-p x y))

(defun float-round-ties-away (x)
  "Round the float X to the nearest integer, rounding ties away from
  zero (IEEE 754 roundToIntegralTiesToAway, C round).  Return a float
  of the same format with the sign of X, so (FLOAT-ROUND-TIES-AWAY
  2.5d0) is 3d0 and (FLOAT-ROUND-TIES-AWAY -0.4d0) is -0d0.  Infinities
  are returned unchanged.  A NaN returns a quiet NaN, signaling invalid
  for a signaling NaN.  Unlike IEEE roundToIntegralTiesToAway, this may
  signal inexact when X is not an integer."
  (declare (float x))
  (cond ((float-nan-p x)
         ;; NaN is returned for NaN, possibly signaling invalid.
         (+ x x))
        ((float-infinity-p x)
         ;; For infinity values, the same infinity is returned.
         x)
        (t
         (multiple-value-bind (tr r)
             (ftruncate x)
           ;; We're depending on FTRUNCATE to compute everything accurately.
           ;;
           ;; Truncationg moves toward 0, so if the remainder is >=
           ;; 0.5, we want to increment TR for positive X and
           ;; decrement for negative X.
           (if (>= (abs r) (float 1/2 x))
               (+ tr (float-copy-sign (float 1 x) x))
               tr)))))

(defun float-round-exact (x)
  "Round the float X to an integer in the current rounding mode,
  signaling inexact if the result differs from X (IEEE 754
  roundToIntegralExact, C rint).  Return a float of the same format
  with the sign of X.  In the default round-to-nearest mode, ties are
  rounded to even, so (FLOAT-ROUND-EXACT 2.5d0) is 2d0 and
  (FLOAT-ROUND-EXACT -0.3d0) is -0d0.  Infinities are returned
  unchanged.  A NaN returns a quiet NaN, signaling invalid for a
  signaling NaN."
  (declare (float x))
  (flet ((round-exact (x c)
           (cond ((>= (abs x) c)
                  x)
                 ((plusp x)
                  (float-copy-sign (- (+ x c) c) x))
                 (t
                  (float-copy-sign (+ (- x c) c) x)))))
    (cond ((float-nan-p x)
           ;; Return NaN, possibly signaling invalid
           (+ x x))
          ((float-infinity-p x)
           ;; Return the same infinite value for infinities
           x)
          (t
           ;; Similar to Ertl's idea, but we want to add a large power
           ;; of two so that the sum has no fraction bits left.  This
           ;; makes the addition round X to an integer in the current
           ;; rounding mode.  Then subtract it again exactly.
           (etypecase x
             (single-float
              (round-exact x (scale-float 1f0 (1- +binary32-p+))))
             (double-float
              (round-exact x (scale-float 1d0 (1- +binary64-p+)))))))))

;; Remainder of X and Y: X - N*Y, where N is an integer nearest X/Y,
;; with ties rounded to even.
;;
;; This can all be done using Lisp's rational arithmetic.
#+nil
(defun float-remainder (x y)
  (declare (float x y))
  (let ((proto (if (or (typep x 'double-float) (typep y 'double-float))
                   1d0
                   1f0)))
    (cond ((or (float-nan-p x) (float-nan-p y))
           (+ x y))
          ((float-infinity-p x)
           (- x x))
          ((zerop y)
           (/ y y))
          ((float-infinity-p y)
           (float x proto))
          (t
           (let* ((rx (rational x))
                  (ry (rational y))
                  (r (- rx (* (round rx ry) ry))))
             (if (zerop r)
                 (float-copy-sign (float 0 proto) x)
                 (float r proto)))))))

;; The following routines (%fmod-abs and float-remainder) are
;; basically fdlibm's approach.
(defun %fmod-abs (x y)
  "Return X mod Y exactly, for positive finite X and Y."
  ;; Binary long-division.  Each step subtracts the largest copy of Y,
  ;; shifted by a power of two, that fits in X.  Repeat until X < Y.
  ;;
  ;; This works because each subtraction is exact by Sterbenz's lemma
  ;; because we're subtracting a number within a factor of 2 of X.
  (loop while (>= x y)
        do (let* ((k (- (truncate (float-logb x))
                        (truncate (float-logb y))))
                  (tt (float-scalb y k)))
             (when (> tt x)
               (setf tt (float-scalb y (1- k))))
             (setf x (- x tt))))
  x)

;; The closes CL equivalent is the second value of the two-argument
;; ROUND.
(defun float-remainder (x y)
  "Return the IEEE 754 remainder of the floats X and Y (C remainder).
  This is X - N*Y, where N is the integer nearest X/Y, with ties
  rounded to even, so (FLOAT-REMAINDER 5d0 3d0) is -1d0 and
  (FLOAT-REMAINDER 5d0 2d0) is 1d0.  The result is always exact, and
  its absolute value is at most |Y|/2.  A zero result has the sign of
  X.  If Y is infinite and X is finite, return X.  If X is infinite or
  Y is zero, return a quiet NaN, signaling invalid.  If either argument
  is a NaN, return a quiet NaN, signaling invalid if either is a
  signaling NaN."
  (declare (float x y))
  (cond ((or (float-nan-p x) (float-nan-p y))
         ;; Return NaN if either is NaN and possibly signal invalid.
         (+ x y))
        ((float-infinity-p x)
         ;; X is infinite, return a quiet NaN, signaling invalid.
         (- x x))
        ((zerop y)
         ;; Signal divide-by-zero and return a quiet NaN.
         (/ y y))
        ((float-infinity-p y)
         ;; Y is infinity so just return X
         x)
        (t
         (let* ((p (abs y))
                (ax (abs x))
                (two (float 2 x))
                (half (float 1/2 x)))
           ;; Reduce to 0 <= AX < 2P, unless 2P would overflow, in
           ;; which case AX < 2P already.
           (when (< p (/ (if (typep x 'double-float)
                             most-positive-double-float
                             most-positive-single-float)
                         2))
             (setf ax (%fmod-abs ax (* two p))))
           ;; Move AX to the nearest multiple of P, ties to even.
           (if (< p (* two (if (typep x 'double-float)
                               least-positive-normalized-double-float
                               least-positive-normalized-single-float)))
               ;; P is tiny, so halving it could round; double AX instead.
               (when (> (* two ax) p)
                 (decf ax p)
                 (when (>= (* two ax) p)
                   (decf ax p)))
               (let ((p/2 (* half p)))
                 (when (> ax p/2)
                   (decf ax p)
                   (when (>= ax p/2)
                     (decf ax p)))))
           (if (minusp (float-sign x))
               (- ax)
               ax)))))


;;;; Extraneous functions for getting or setting the payload from a
;;;; NaN.  The payload is everything in the significand after the
;;;; quiet bit.

(defun float-nan-get-payload (x)
  "Return the payload of the NaN X as a float of the same format, or
  -1 if X is not a NaN (IEEE 754 getPayload).  Signals nothing, even
  for a signaling NaN."
  (declare (float x))
  (if (float-nan-p x)
      (etypecase x
        (single-float
         (float (ldb (byte (1- +binary32-t+) 0) (single-float-bits x)) x))
        (double-float
         (float (ldb (byte (1- +binary64-t+) 0) (double-float-bits x)) x)))
      (float -1 x)))

(defun %make-nan (p quiet-p)
  "Return a positive NaN with payload P in the format of P, or +0 if P
  is not a valid payload for it."
  (flet ((make (width quiet-bit-byte make-float)
           (let* ((n (and (float-finite-p p)
                          (let ((r (rational p)))
                            (and (integerp r) r))))
                  ;; Set the bit for a quiet NaN where quiet NaNs have it
                  ;; set, and for a signaling NaN where they don't.
                  (set-bit-p (eq quiet-p (= +float-quiet-bit-value+ 1))))
             (if (and n
                      (<= 0 n (1- (ash 1 (1- width))))
                      ;; With the bit clear, a zero payload would be infinity.
                      (or set-bit-p (plusp n)))
                 (funcall make-float
                          (dpb (if set-bit-p 1 0) quiet-bit-byte n))
                 (float 0 p)))))
    (etypecase p
      (single-float
       (make +binary32-t+ +binary32-quiet-bit-byte+
             #'(lambda (sig)
                 (make-single-float
                  (logior sig (dpb -1 +binary32-exponent-byte+ 0))))))
      (double-float
       (make +binary64-t+ +binary64-quiet-bit-byte+
             #'(lambda (sig)
                 (make-double-float
                  (logior sig (dpb -1 +binary64-exponent-byte+ 0)))))))))

(defun float-nan-set-payload (p)
  "Return a positive quiet NaN whose payload is the integer value of the
  float P, in the format of P, or +0 if P is not a valid payload (IEEE
  754 setPayload).  Signals nothing."
  (declare (float p))
  (%make-nan p t))

(defun float-nan-set-payload-signaling (p)
  "Return a positive signaling NaN whose payload is the integer value of
  the float P, in the format of P, or +0 if P is not a valid payload
  (IEEE 754 setPayloadSignaling).  A payload of 0 is not valid, since
  that would be an infinity.  Signals nothing."
  (declare (float p))
  (%make-nan p nil))
