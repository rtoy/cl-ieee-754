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
