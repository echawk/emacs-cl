(cl:in-package #:quaviver)

;; Emacs stores every CL float format in a binary64. For a NaN, the host
;; exposes its sign but not its payload through Lisp arithmetic.
(defun emacs-float-bits (value)
  (let* ((negative (minusp (el:|copysign| 1.0 value)))
         (magnitude (abs value))
         (bits (cond ((el:|isnan| magnitude) #x7ff8000000000000)
                     ((> magnitude most-positive-double-float) #x7ff0000000000000)
                     ((< magnitude least-positive-normalized-double-float)
                      (truncate (el:|ldexp| magnitude 1074)))
                     (t
                      (let* ((parts (el:|frexp| magnitude))
                             (exponent (+ (cdr parts) 1022))
                             (fraction (- (truncate (el:|ldexp| (car parts) 53))
                                          (ash 1 52))))
                        (logior (ash exponent 52) fraction))))))
    (if negative (logior (ash 1 63) bits) bits)))

(defun emacs-bits-float (bits)
  (let* ((exponent (ldb (byte 11 52) bits))
         (fraction (ldb (byte 52 0) bits))
         (value (cond ((zerop exponent) (el:|ldexp| (float fraction) -1074))
                      ((= exponent #x7ff)
                       (el:|read| (if (zerop fraction) "1.0e+INF" "0.0e+NaN")))
                      (t (el:|ldexp| (float (+ (ash 1 52) fraction))
                                    (- exponent 1075))))))
    (el:|copysign| value (if (logbitp 63 bits) -1.0 1.0))))

(defmethod float-bits-form ((type (eql 'single-float)) value)
  `(emacs-float-bits ,value))

(defmethod float-bits-form ((type (eql 'double-float)) value)
  `(emacs-float-bits ,value))

(defmethod bits-float-form ((type (eql 'single-float)) value)
  `(emacs-bits-float ,value))

(defmethod bits-float-form ((type (eql 'double-float)) value)
  `(emacs-bits-float ,value))
