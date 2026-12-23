;;; Run the ANSI suite's tests of objects, and some more, on Clostrophilia's
;;; CLOS. See clostrophilia-environment-emcl.lisp.

(require :asdf)
(asdf:load-system "clostrophilia-environment")

(dolist (name '("rt-package" "rt"))
  (load (merge-pathnames (format nil "../ansi-test/~A.lsp" name)
                         *load-truename*)))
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

(defun run-test (name &rest rest)
  (loop while (keywordp (first rest))
        do (setf rest (cddr rest)))
  (let ((passedp nil))
    (reporting ("FAIL ~A" name)
      (let ((values (multiple-value-list (evaluate (first rest) *clos*))))
        (if (regression-test::equalp-with-case values (rest rest))
            (setf passedp t)
            (format t "~&FAIL ~A ~S~%" name values))))
    (if passedp (incf *passed*) (incf *failed*))))

(defun run-file (name)
  (let ((*package* (find-package '#:cl-test)))
    (with-open-file (stream (merge-pathnames name *suite*))
      (loop for form = (handler-case (read stream nil stream)
                         (reader-error (condition)
                           (format t "~&Can't read on in ~A: ~A~%" name
                                   (report condition))
                           stream))
            until (eq form stream)
            unless (typep form '(cons (member in-package)))
              do (reporting ("Skipped ~S"
                             (if (consp (rest form))
                                 (list (first form) (second form))
                                 form))
                   (evaluate form *clos*))))))

(evaluate `(defmacro cl-test::deftest (&rest arguments)
             (list* 'funcall ',#'run-test
                    (mapcar (lambda (argument) (list 'quote argument))
                            arguments)))
          *clos*)
(evaluate '(defun cl-test::compile-and-load (file) file) *clos*)
(evaluate '(defvar regression-test:*compile-tests* nil) *clos*)
(dolist (name '("auxiliary/ansi-aux-macros" "universe" "cl-symbol-names"
                "auxiliary/ansi-aux" "auxiliary/defclass-aux"))
  (run-file (format nil "~A.lsp" name)))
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
;;; The suite has no tests of these.

(dolist (form
         '((defclass point () ((x :initform 1 :initarg :x :accessor x)
                               (origin :allocation :class :initform 0
                                       :accessor origin)
                               (name :initform 'p)))
           (defclass point-3d (point) ((z :initform 3 :reader z)))
           (defvar *updates* ())
           (defvar *point* (make-instance 'point :x 7))
           (defvar *point-3d* (make-instance 'point-3d :x 8))
           (defmethod update-instance-for-redefined-class :before
               ((point point) added discarded property-list &rest initargs)
             (push (list (class-name (class-of point)) added discarded
                         property-list initargs)
                   *updates*))
           (defclass circle () ((radius :initform 2 :initarg :radius)))
           (defmethod update-instance-for-different-class :after
               ((point point) (circle circle) &key scale)
             (setf (slot-value circle 'radius)
                   (* scale (slot-value point 'x))))
           (defclass left () ())
           (defclass right () ())
           (defclass both (left right) ())
           (defvar *both* (make-instance 'both))
           (defgeneric side (object)
             (:method ((object left)) 'left)
             (:method ((object right)) 'right))))
  (evaluate form *clos*))

(loop for (name . rest)
        in '((redefined-class
              (progn
                (setf (origin *point*) 5)
                (defclass point () ((x :accessor x) (y :initform 2 :reader y)
                                    (origin :allocation :class :initform 0
                                            :accessor origin)))
                (list (y *point-3d*) (x *point-3d*) (z *point-3d*)
                      (origin *point-3d*) (slot-exists-p *point-3d* 'name)
                      *updates*))
              (2 8 3 5 nil ((point-3d (y) (name) (name p) ()))))
             (local-slot-made-shared
              (progn
                (setf *updates* ())
                (defclass point () ((x :allocation :class :initform 0
                                       :accessor x)))
                (list (x *point*) *updates*))
              (0 ((point () (name x) (name p x 7) ()))))
             (obsolete-instances
              (progn
                (setf *updates* ())
                (make-instances-obsolete 'point)
                (list (x *point*) *updates*))
              (0 ((point () () () ()))))
             (changed-class
              (let ((point *point*))
                (list (eq point (change-class point 'circle :scale 3))
                      (progn (setf (x *point-3d*) 4)
                             (change-class *point-3d* 'circle :scale 3)
                             (slot-value *point-3d* 'radius))
                      (typep point 'circle) (typep point 'point)
                      (handler-case (change-class point 'circle :size 3)
                        (error () 'invalid))))
              (t 12 t nil invalid))
             (redefined-precedence
              (list (side *both*)
                    (progn (defclass both (right left) ())
                           (side *both*)))
              (left right))
             (circular-superclasses
              (handler-case (defclass left (both) ())
                (error () 'circular))
              circular)
             (built-in-superclass
              (handler-case (defclass number-class (integer) ())
                (error () 'built-in))
              built-in)
             (subtypes
              (list (multiple-value-list (subtypep 'both 'left))
                    (multiple-value-list (subtypep 'left 'both)))
              ((t t) (nil t))))
      do (apply #'run-test name rest))

(format t "~&~40A ~4D passed ~4D failed~%" "total" *passed* *failed*)
(finish-output)
(el:|kill-emacs| (if (zerop *failed*) 0 1))
