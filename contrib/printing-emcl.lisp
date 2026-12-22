;;;; Connects Incless, Inravina and Invistra to the emacs-cl printer.
;;;;
;;;; lisp/cl-printer.el prints objects, detects circularity and holds the
;;;; standard functions. It calls the functions in this file for pretty
;;;; printing, and lisp/cl-format.el does so for control strings it does not
;;;; interpret itself. See emacs-cl-require-printing in lisp/bootstrap-cl.el.

(cl:defpackage #:emacs-cl-printing
  (:use #:common-lisp))

(cl:in-package #:invistra)

;;; Upstream tests for infinities and NaNs with implementation specific
;;; functions, and without one treats every float like them.
(defun %format-float (client func value)
  (if (or (not (realp value))
          (and (floatp value) (el:|float-non-finite-p| value)))
      (let ((*print-base* 10)
            (*print-escape* nil)
            (*print-readably* nil))
        (incless:write-object client value *format-output*))
      (let ((coerced-value (if (floatp value)
                               value
                               (coerce value 'single-float))))
        (multiple-value-call func
          client coerced-value
          (quaviver:float-triple client 10 coerced-value)))))

;;; Upstream takes the exponent of the integer significand for the N by which
;;; section 22.3.3.3 chooses between fixed and exponential notation, so ~G
;;; printed 1234.5 as 1.234500e+3.
(defun %format-general-float
    (client colon-p at-sign-p w d e k overflowchar padchar exponentchar value significand
     exponent sign)
  (let* ((digit-count (quaviver.math:count-digits 10 significand))
         (n (if (zerop significand) 0 (+ digit-count exponent)))
         (d (or d (max digit-count (min n 7))))
         (ee (if e (+ e 2) 4))
         (ww (if w (- w ee) nil))
         (dd (- d n)))
    (cond ((<= 0 dd d)
           (let ((char (if (%format-fixed-format-float client colon-p at-sign-p ww dd 0
                                                       overflowchar padchar value significand
                                                       exponent sign)
                           overflowchar
                           #\space)))
             (dotimes (i ee) (write-char char *format-output*))))
          (t
           (%format-exponential-float client colon-p at-sign-p w d e k overflowchar padchar
                                      exponentchar value significand exponent sign)))))

;;; Upstream loses a digit when an amount rounds to zero: 0.001 was 0.0.
(defun %format-monetary-float
    (client colon-p at-sign-p d n w padchar value significand exponent sign)
  (let* ((sign-char (cond ((minusp sign) #\-)
                          ((and at-sign-p (plusp sign)) #\+)))
         (digit-count (quaviver.math:count-digits 10 significand))
         (fractional-position (if (zerop significand) 1 (+ digit-count exponent)))
         (leading-zeros 0)
         (my-significand significand))
    (flet ((compute-width ()
             (+ (if sign-char 2 1)
                leading-zeros
                digit-count)))
      (multiple-value-setq (my-significand digit-count fractional-position)
        (trim-fractional client value my-significand exponent sign digit-count fractional-position d))
      (when (zerop my-significand)
        (setf fractional-position (- d)))
      (setf leading-zeros (max 0 (- n (max 0 fractional-position))))
      (cond ((> (compute-width) (if w (max w 100) 100))
             (%format-exponential-float client value significand exponent sign
                                        colon-p at-sign-p w (+ d n -1) nil 1
                                        #\Space padchar nil))
            (t
             (when (and colon-p sign-char)
               (write-char sign-char *format-output*))
             (when w
               (loop repeat (max 0 (- w (compute-width)))
                     do (write-char padchar *format-output*)))
             (when (and (not colon-p) sign-char)
               (write-char sign-char *format-output*))
             (quaviver:write-digits 10 my-significand *format-output*
                                    :leading-zeros leading-zeros
                                    :fractional-position (if (zerop my-significand)
                                                             (1+ fractional-position)
                                                             fractional-position)
                                    :fractional-marker #\.))))))

(cl:in-package #:emacs-cl-printing)

(defclass client
    (inravina:client invistra:client incless:client quaviver/schubfach:client)
  ())

(defvar *client* (make-instance 'client))

(defmethod trinsic:client-form ((client client))
  '*client*)

(defmethod trinsic:intrinsicp ((client client))
  t)

;;; The host does the printing the libraries ask for.

(defmethod incless:print-object ((client client) object stream)
  (print-object object stream))

(defmethod incless:write-object ((client client) object stream)
  (el:|write-object| object stream)
  object)

(defmethod incless:handle-circle ((client client) object stream function)
  (el:|handle-circle| object stream function))

(defmethod incless:circle-check ((client client) object stream)
  (declare (ignore stream))
  (el:|circle-check| object))

(defmethod incless:circle-detection-p ((client client) stream)
  (declare (ignore stream))
  (el:|circle-detection-p|))

;;; FORMAT

(defun parse-control-string (control)
  (invistra::parse-control-string *client* control))

(defun format-items (stream items arguments)
  "Interpret the parsed control string ITEMS. Return the unused arguments."
  (let ((invistra:*format-output* stream)
        (remaining nil))
    (invistra::with-arguments (*client* arguments)
      (setf remaining invistra::*pop-remaining-arguments*)
      (invistra::interpret-items *client* items))
    (funcall remaining)))

;;; Pretty printing

;;; The standard entries call a function of a client, a stream and an object.
(defmethod inravina::make-dispatch-function
    ((client client) (pattern (eql :client-stream-object)) function rest)
  (lambda (stream object)
    (apply function client stream object rest)))

(defmethod inravina::make-dispatch-function
    ((client client) (pattern (eql :client-object-stream)) function rest)
  (lambda (stream object)
    (apply function client object stream rest)))

(defun pprint-backquote (stream object)
  (write-char #\` stream)
  (el:|write-object| (second object) stream))

(defun pprint-comma (stream object)
  (write-char #\, stream)
  (let ((form (second object)))
    ;; ", .foo" and ", @foo" must not read as ",." and ",@".
    (when (and (symbolp form)
               (find (char (concatenate 'string (symbol-name form) " ") 0) ".@"))
      (write-char #\Space stream))
    (el:|write-object| form stream)))

(defun pprint-comma-at (stream object)
  (write-string ",@" stream)
  (el:|write-object| (second object) stream))

(defun pprint-comma-dot (stream object)
  (write-string ",." stream)
  (el:|write-object| (second object) stream))

(defun make-table ()
  (let ((table (inravina:copy-pprint-dispatch *client* nil)))
    (loop for (name function) in '((el:|BACKQUOTE| pprint-backquote)
                                   (el:|COMMA| pprint-comma)
                                   (el:|COMMA-AT| pprint-comma-at)
                                   (el:|COMMA-DOT| pprint-comma-dot))
          do (inravina:set-pprint-dispatch
              *client* table `(cons (eql ,name) (cons t null)) function -20))
    table))

(defun copy-table (table)
  (inravina:copy-pprint-dispatch *client* table))

(defun dispatch (object table)
  (inravina:pprint-dispatch *client* table object))

(defun set-dispatch (table type function priority)
  (inravina:set-pprint-dispatch *client* table type function priority))

(defun newline (kind stream)
  (inravina:pprint-newline *client* stream kind))

(defun indent (relative-to n stream)
  (inravina:pprint-indent *client* stream relative-to n))

(defun tab (kind column increment stream)
  (inravina:pprint-tab *client* stream kind column increment))

(defun fill-list (stream object colon-p at-sign-p)
  (inravina:pprint-fill *client* stream object colon-p at-sign-p))

(defun linear-list (stream object colon-p at-sign-p)
  (inravina:pprint-linear *client* stream object colon-p at-sign-p))

(defun tabular-list (stream object colon-p at-sign-p tab-size)
  (inravina:pprint-tabular *client* stream object colon-p at-sign-p tab-size))

(defun logical-block (stream object function prefix per-line-prefix-p suffix)
  (inravina:execute-logical-block *client* stream object function
                                  :prefix prefix
                                  :per-line-prefix-p per-line-prefix-p
                                  :suffix suffix))
