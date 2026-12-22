;;;; The part of Quaviver the printing libraries use, computed by the host.
;;;;
;;;; Emacs prints a float with the shortest digits that read back equal, which
;;;; is what Quaviver's Schubfach client computes, and its integers have no
;;;; size limit. Loading Quaviver itself takes much longer than loading all
;;;; three printing libraries. Its system can still be loaded later, and
;;;; replaces these definitions.

(cl:in-package #:quaviver.math)

(defun count-digits (base value)
  (cond ((zerop value) 1)
        ((= base 10) (length (el:|number-to-string| value)))
        (t (do ((count 0 (1+ count))
                (rest value (floor rest base)))
               ((zerop rest) count)))))

(defun ceiling-log-expt (log-base expt-base exponent)
  (count-digits log-base (1- (cl:expt expt-base exponent))))

(cl:in-package #:quaviver)

(defgeneric float-triple (client base value))

(defclass quaviver/schubfach:client () ())

(defun decimal-triple (value)
  "The integer and power of ten that Emacs's digits for a positive float denote."
  (let* ((text (el:|number-to-string| value))
         (mark (position #\e text))
         (end (or mark (length text)))
         (point (or (position #\. text :end end) end))
         (digits (concatenate 'string (subseq text 0 point)
                              (subseq text (min end (1+ point)) end)))
         (last (position #\0 digits :test-not #'eql :from-end t)))
    (values (el:|string-to-number| (subseq digits 0 (1+ last)))
            (+ (if mark (el:|string-to-number| (subseq text (1+ mark))) 0)
               (- point (1+ last))))))

(defmethod float-triple ((client quaviver/schubfach:client) base value)
  (let ((sign (if (minusp (el:|copysign| 1.0 value)) -1 1))
        (magnitude (abs value)))
    (cond ((el:|isnan| value) (values 0 :quiet-nan sign))
          ((> magnitude most-positive-double-float) (values 0 :infinity sign))
          ((zerop magnitude) (values 0 0 sign))
          ((eql base 2) (integer-decode-float value))
          (t (multiple-value-bind (significand exponent)
                 (decimal-triple magnitude)
               (values significand exponent sign))))))
