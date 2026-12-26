;;;; IEEE-754 utilities

(in-package #:cl-ieee-754)

;;; FLOAT-NAN-P -- Public
(defun float-nan-p (x)
  (declare (float x))
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       ;; The exponent must be all ones, and the significand cannot be 0.
       (and (= (ldb +binary32-exponent-byte+ bits)
               (ldb (byte +binary32-w+ 0) -1))
            (not (zerop (ldb +binary32-significand-byte+ bits))))))
    (double-float
     (let ((bits (double-float-bits x)))
       ;; The exponent must be all ones, and the significand cannot be 0.
       (and (= (ldb +binary64-exponent-byte+ bits)
               (ldb (byte +binary64-w+ 0) -1))
            (not (zerop (ldb +binary64-significand-byte+ bits))))))))

;;; FLOAT-SIGNALING-NAN-P -- Public
(defun float-signaling-nan-p (x)
  (declare (float x))
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       ;; The exponent must be all ones, and the significand cannot be 0.
       (and (= (ldb +binary32-exponent-byte+ bits)
               (ldb (byte +binary32-w+ 0) -1))
            (not (zerop (ldb +binary32-significand-byte+ bits)))
            (/= (ldb +binary32-quiet-bit-byte+ bits)
               +float-quiet-bit-value+))))
    (double-float
     (let ((bits (double-float-bits x)))
       ;; The exponent must be all ones, and the significand cannot be 0.
       (and (= (ldb +binary64-exponent-byte+ bits)
               (ldb (byte +binary64-w+ 0) -1))
            (not (zerop (ldb +binary64-significand-byte+ bits)))
            (/= (ldb +binary64-quiet-bit-byte+ bits)
               +float-quiet-bit-value+))))))

;;; FLOAT-INFINITY-P -- Public
(defun float-infinity-p (x)
  (declare (float x))
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       ;; The exponent must be all ones, and the significand must be 0
       (and (= (ldb +binary32-exponent-byte+ bits)
               (ldb (byte +binary32-w+ 0) -1))
            (zerop (ldb +binary32-significand-byte+ bits)))))
    (double-float
     (let ((bits (double-float-bits x)))
       ;; The exponent must be all ones, and the significand must be 0.
       (and (= (ldb +binary64-exponent-byte+ bits)
               (ldb (byte +binary64-w+ 0) -1))
            (zerop (ldb +binary64-significand-byte+ bits)))))))

;;; FLOAT-FINITE-P -- Public
(defun float-finite-p (x)
  "Returns non-NIL if X is not a NaN or infinity"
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
  (declare (float x))
  (flet ((classify (bits exponent-byte significand-byte exponent-max quiet-bit-byte)
           (let ((e (ldb exponent-byte bits))
                 (sig (ldb significand-byte bits))
                 (minusp (minusp bits)))
             (cond ((= e exponent-max)
                    (cond ((not (zerop sig))
                           (if (= (ldb quiet-bit-byte bits)
                                  +float-quiet-bit-value+)
                               :quiet-nan
                               :signaling-nan))
                          (minusp
                           :negative-infinity)
                          (t
                           :positive-infinity)))
                   ((plusp e)
                    (if minusp
                        :negative-normal
                        :positive-normal))
                   ((not (zerop sig))
                    (if minusp
                        :negative-subnormal
                        :positive-subnormal))
                   (t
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
  (declare (float x y))
  (assert (eq (type-of x)
              (type-of y)))
  (flet ((order-key (f)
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
  (declare (float x y))
  (assert (eq (type-of x)
              (type-of y)))
  (flet ((order-key (f)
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
  (declare (float x y))
  (if (or (float-nan-p x)
          (float-nan-p y))
      (+ x y)
      (if (float-total-order x y)
          x y)))

(defun float-fminimum-mag (x y)
  (declare (float x y))
  (if (or (float-nan-p x)
          (float-nan-p y))
      (+ x y)
      (let ((x<=y (float-total-order-mag x y))
            (y<=x (float-total-order-mag y x)))
        (cond ((and x<=y y<=x)
               (float-fminimum x y))
              (x<=y
               x)
              (t
               y)))))

(defun float-fminimum-num (x y)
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
  (declare (float x y))
  (if (or (float-nan-p x)
          (float-nan-p y))
      (+ x y)
      (if (float-total-order x y)
          y x)))

(defun float-fmaximum-mag (x y)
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
  (declare (float x))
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
  (declare (float x))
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
  (declare (float x y))
  (assert (eq (type-of x)
              (type-of y)))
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
  (declare (float x))
  (etypecase x
    (single-float
     (let ((bits (single-float-bits x)))
       (cond ((float-nan-p x)
              (+ x x))
             ((and (plusp bits) (float-infinity-p x))
              x)
             ((= bits (- (ash 1 (1- +binary32-k+))))
              (make-single-float 1))
             ((minusp bits)
              (make-single-float (1- bits)))
             (t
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
  (declare (float x))
  (float-negate (float-next-up (float-negate x))))

(declaim (notinline %signal-underflow))
(defun %signal-underflow (tiny)
  (* tiny (float 1/2 tiny)))

(defun float-next-after (x y)
  (declare (float x y))
  (cond ((or (float-nan-p x)
             (float-nan-p y))
         (+ x y))
        ((= x y)
         y)
        (t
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
                  (%signal-underflow (etypecase x
                                       (single-float least-positive-single-float)
                                       (double-float least-positive-double-float)))
                  r)
                 (t
                  r))))))

(defun float-logb (x)
  (declare (float x))
  (cond ((float-nan-p x)
         (+ x x))
        ((float-infinity-p x)
         (float-abs x))
        ((zerop x)
         (/ -1 (float-abs x)))
        (t
         (etypecase x
           (single-float
            (let* ((bits (single-float-bits x))
                   (e (ldb +binary32-exponent-byte+ bits)))
              (float (if (zerop e)
                         (- (integer-length
                             (ldb +binary32-significand-byte+ bits))
                            (- +binary32-p+ +binary32-emin+))
                         (- e +binary32-bias+))
                     1f0)))
           (double-float
            (let* ((bits (double-float-bits x))
                   (e (ldb +binary64-exponent-byte+ bits)))
              (float (if (zerop e)
                         (- (integer-length
                             (ldb +binary64-significand-byte+ bits))
                            (- +binary64-p+ +binary64-emin+))
                         (- e +binary64-bias+))
                     1d0)))))))

(defun float-scalb (x n)
  "Return X * 2^N, correctly rounded in the current rounding mode,
  with the IEEE 754 exceptions signaled by the multiplication."
  (declare (float x) (integer n))
  (etypecase x
    (single-float
     (let ((y x))
       (cond ((> n +binary32-emax+)
              (setf y (* y (scale-float 1f0 +binary32-emax+))
                    n (- n +binary32-emax+))
              (when (> n +binary32-emax+)
                (setf y (* y (scale-float 1f0 +binary32-emax+))
                      n (- n +binary32-emax+))
                (when (> n +binary32-emax+)
                  (setf n +binary32-emax+))))
             ((< n +binary32-emin+)
              (setf y (* y (scale-float 1f0 (+ +binary32-emin+ +binary32-p+)))
                    n (- n (+ +binary32-emin+ +binary32-p+)))
              (when (< n +binary32-emin+)
                (setf y (* y (scale-float 1f0 (+ +binary32-emin+ +binary32-p+)))
                      n (- n (+ +binary32-emin+ +binary32-p+)))
                (when (< n +binary32-emin+)
                  (setf n +binary32-emin+)))))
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
  (declare (float x))
  (cond ((float-nan-p x)
         (+ x x))
        ((float-infinity-p x)
         x)
        (t
         (let* ((tr (ftruncate x))
                (r (- x tr)))
           (if (>= (abs r) (float 1/2 x))
               (+ tr (float-copy-sign (float 1 x) x))
               tr)))))

(defun float-round-exact (x)
  (declare (float x))
  (flet ((round-exact (x c)
           (cond ((>= (abs x) c)
                  x)
                 ((plusp x)
                  (float-copy-sign (- (+ x c) c) x))
                 (t
                  (float-copy-sign (+ (- x c) c) x)))))
    (cond ((float-nan-p x)
           (+ x x))
          ((float-infinity-p x)
           x)
          (t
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

;; This is basically fdlibm's approach
(defun %fmod-abs (x y)
  "Return X mod Y exactly, for positive finite X and Y."
  (loop while (>= x y)
        do (let* ((k (- (truncate (float-logb x)) (truncate (float-logb y))))
                  (tt (float-scalb y k)))
             (when (> tt x)
               (setf tt (float-scalb y (1- k))))
             (setf x (- x tt))))
  x)

(defun float-remainder (x y)
  (declare (float x y))
  (cond ((or (float-nan-p x) (float-nan-p y))
         (+ x y))
        ((float-infinity-p x)
         (- x x))
        ((zerop y)
         (/ y y))
        ((float-infinity-p y)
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
