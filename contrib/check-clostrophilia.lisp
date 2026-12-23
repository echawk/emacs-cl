;;; Run the ANSI suite's tests of objects on Clostrophilia's CLOS, to see how
;;; far it is from replacing Closette. See clostrophilia-environment-emcl.lisp.

(require :asdf)
(asdf:load-system "clostrophilia-environment")

(defpackage #:regression-test
  (:nicknames #:rt)
  (:use #:cl)
  (:export #:*compile-tests*))
(defpackage #:cl-test
  (:use #:cl)
  (:shadow #:handler-case #:handler-bind))

(in-package #:clostrophilia-environment)

(defvar *suite* (merge-pathnames "../ansi-test/" *load-truename*))
(defvar *clos* (make-clos (make-clostrophilia)))
(defvar *passed* 0)
(defvar *failed* 0)

(defun report (condition)
  (let ((text (handler-case (princ-to-string condition)
                (error () "no report"))))
    (format nil "~S ~A" (type-of condition)
            (substitute #\Space #\Newline (subseq text 0 (min 160 (length text)))))))

(defmacro reporting ((control &rest arguments) &body body)
  `(handler-case (handler-bind ((warning #'muffle-warning)) ,@body)
     (serious-condition (condition)
       (format t "~&~@? ~A~%" ,control ,@arguments (report condition)))))

(defun run-file (name)
  (let ((*package* (find-package '#:cl-test)))
    (with-open-file (stream (merge-pathnames name *suite*))
      (loop for form = (handler-case (read stream nil stream)
                         (reader-error (condition)
                           (format t "~&Can't read on in ~A: ~A~%" name
                                   (report condition))
                           stream))
            until (eq form stream)
            do (cond ((typep form '(cons (member in-package))))
                     ((and (consp form) (string= (first form) "DEFTEST"))
                      (destructuring-bind (name . rest) (rest form)
                        (loop while (keywordp (first rest))
                              do (setf rest (cddr rest)))
                        (let ((passedp nil))
                          (reporting ("FAIL ~A" name)
                            (let ((values (multiple-value-list
                                           (evaluate (first rest) *clos*))))
                              (if (equalp values (rest rest))
                                  (setf passedp t)
                                  (format t "~&FAIL ~A ~S~%" name values))))
                          (if passedp (incf *passed*) (incf *failed*)))))
                     (t
                      (reporting ("Skipped ~S"
                                  (if (consp (rest form))
                                      (list (first form) (second form))
                                      form))
                        (evaluate form *clos*))))))))

(evaluate '(defvar regression-test:*compile-tests* nil) *clos*)
(dolist (name '("ansi-aux-macros" "ansi-aux" "defclass-aux"))
  (run-file (format nil "auxiliary/~A.lsp" name)))
(run-file "objects/defgeneric-method-combination-aux.lsp")

;;; The suite's own list of the files is in the order that they need.
(with-open-file (stream (merge-pathnames "objects/load.lsp" *suite*))
  (loop for form = (read stream nil stream)
        until (eq form stream)
        do (when (typep form '(cons (eql let)))
             (loop for (nil name) in (cddr form)
                   do (let ((passed *passed*) (failed *failed*))
                        (run-file (concatenate 'string "objects/" name))
                        (format t "~&~40A ~4D passed ~4D failed~%" name
                                (- *passed* passed) (- *failed* failed))
                        (finish-output))))))
(format t "~&~40A ~4D passed ~4D failed~%" "total" *passed* *failed*)
