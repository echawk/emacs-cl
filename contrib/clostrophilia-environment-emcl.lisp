;;; Clostrophilia defines classes named T, CLASS and STANDARD-CLASS, among
;;; others, so its source can't be loaded where Common Lisp's own classes live.
;;; This does what SICL's first bootstrapping phase does: it evaluates the
;;; source in an environment that has Clostrophilia's classes under those
;;; names. Closette supplies the classes, generic functions and methods, so
;;; Clostrophilia's metaobjects are instances of ordinary classes here.
;;;
;;; Extrinsicl fills the environment, a Clostrum one, with Common Lisp, and
;;; Maclina evaluates code in it.

(defpackage #:clostrophilia-environment
  (:use #:common-lisp)
  (:local-nicknames (#:mop #:closer-mop))
  (:export #:make-environment #:evaluate #:load-source #:load-clostrophilia
           #:environment-class #:environment-function))

(in-package #:clostrophilia-environment)

(defclass client (maclina.vm-cross:client) ())

(defvar *client* (make-instance 'client))

(defvar *stack-size* 20000)

;;; A keyword gets its value in the environment when code first refers to it.
(defmethod trucler:describe-variable
    ((client client) (environment clostrum:environment) (name symbol))
  (when (and (keywordp name)
             (null (clostrum:variable-status client environment name)))
    (clostrum:make-constant
     client (maclina.compile:run-time-environment client environment)
     name name))
  (call-next-method))

(defclass environment ()
  ((run-time :initform (make-instance 'clostrum-basic:run-time-environment)
             :reader run-time)
   (compilation :accessor compilation)
   ;; The generic functions that belong to the environment.
   (generic-functions :initform () :accessor generic-functions)))

(defun environment-function (name environment)
  (clostrum:fdefinition *client* (run-time environment) name))
(defun (setf environment-function) (function name environment)
  (setf (clostrum:fdefinition *client* (run-time environment) name) function))

(defun environment-class (name environment &optional (errorp t))
  (clostrum:find-class *client* (run-time environment) name errorp))
(defun (setf environment-class) (class name environment)
  (setf (clostrum:find-class *client* (run-time environment) name) class))

(defun evaluate (form environment)
  (let ((maclina.machine:*client* *client*))
    (maclina.compile:eval form (compilation environment))))

(defun load-source (file environment)
  "Evaluate the forms of FILE in ENVIRONMENT."
  (let ((*package* *package*))
    (with-open-file (stream file)
      (loop for form = (read stream nil stream)
            until (eq form stream)
            do (if (typep form '(cons (eql in-package)))
                   (eval form)
                   (evaluate form environment))))))

;;; DEFGENERIC, DEFMETHOD and DEFCLASS

(defun ensure-function (name lambda-list environment)
  "The generic function that NAME has in ENVIRONMENT. One that Extrinsicl took
from Common Lisp gives way to a DEFGENERIC form, but not to a DEFMETHOD form,
for which LAMBDA-LIST is NIL."
  (let ((old (and (clostrum:fboundp *client* (run-time environment) name)
                  (environment-function name environment))))
    (cond ((and old (or (null lambda-list)
                        (member old (generic-functions environment))))
           old)
          (t
           (let ((new (make-instance 'standard-generic-function
                                     :name name :lambda-list lambda-list)))
             (push new (generic-functions environment))
             (setf (environment-function name environment) new))))))

(defun expand-defgeneric (environment name lambda-list options)
  (declare (ignore options))
  `(funcall ',#'ensure-function ',name ',lambda-list ',environment))

(defun generic-lambda-list (lambda-list)
  "A lambda list for the generic function of a method with LAMBDA-LIST."
  (let ((key (position '&key lambda-list))
        (aux (position '&aux lambda-list)))
    (append (subseq lambda-list 0 (or key aux))
            (if key '(&key) ()))))

(defun find-specializer (specializer environment)
  (cond ((typep specializer 'class) specializer)
        ;; An argument may be anything, such as a symbol, that has a class of
        ;; Common Lisp and not of the environment.
        ((eq specializer 't) (find-class 't))
        ((consp specializer)
         (mop:intern-eql-specializer (evaluate (second specializer) environment)))
        (t (environment-class specializer environment))))

(defun ensure-method (environment name lambda-list qualifiers specializers
                      function)
  (unless (clostrum:fboundp *client* (run-time environment) name)
    (ensure-function name (generic-lambda-list lambda-list) environment))
  (let ((generic-function (ensure-function name nil environment))
        (method (make-instance
                 'standard-method
                 :lambda-list lambda-list :qualifiers qualifiers
                 :specializers (mapcar (lambda (specializer)
                                         (find-specializer specializer
                                                           environment))
                                       specializers)
                 :function function)))
    (add-method generic-function method)
    method))

(defun call-next (arguments next-methods)
  (when (null next-methods)
    (error "There is no next method."))
  (funcall (mop:method-function (first next-methods))
           arguments (rest next-methods)))

(defun method-parameters (specialized-lambda-list)
  "The lambda list, and the names of the specializers."
  (let ((specializers ())
        (rest specialized-lambda-list)
        (required ()))
    (loop until (or (null rest) (member (first rest) lambda-list-keywords))
          do (let ((parameter (pop rest)))
               (push (if (consp parameter) (first parameter) parameter) required)
               (push (if (consp parameter) (second parameter) 't) specializers)))
    (values (append (reverse required)
                    ;; Another applicable method may take a keyword argument.
                    (if (and (member '&key rest)
                             (not (member '&allow-other-keys rest)))
                        (let ((aux (or (position '&aux rest) (length rest))))
                          (append (subseq rest 0 aux) '(&allow-other-keys)
                                  (subseq rest aux)))
                        rest))
            (reverse specializers))))

(defun expand-defmethod (environment name rest)
  (let ((qualifiers (loop until (listp (first rest)) collect (pop rest)))
        (arguments (gensym "ARGUMENTS"))
        (next-methods (gensym "NEXT-METHODS")))
    (multiple-value-bind (lambda-list specializers)
        (method-parameters (pop rest))
      `(funcall ',#'ensure-method ',environment ',name ',lambda-list
                ',qualifiers ',specializers
                (lambda (,arguments ,next-methods)
                  (flet ((next-method-p ()
                           (not (null ,next-methods)))
                         (call-next-method (&rest arguments)
                           (funcall ',#'call-next (or arguments ,arguments)
                                    ,next-methods)))
                    (declare (ignorable #'next-method-p #'call-next-method))
                    (block ,(if (consp name) (second name) name)
                      (apply (lambda ,lambda-list ,@rest) ,arguments))))))))

(defun ensure-accessor (environment class slot-name name writerp)
  (let ((lambda-list (if writerp '(new-value object) '(object))))
    (add-method
     (ensure-function name lambda-list environment)
     (make-instance
      'standard-method
      :lambda-list lambda-list :qualifiers ()
      :specializers (if writerp (list (find-class 't) class) (list class))
      :function (if writerp
                    (lambda (arguments next-methods)
                      (declare (ignore next-methods))
                      (setf (slot-value (second arguments) slot-name)
                            (first arguments)))
                    (lambda (arguments next-methods)
                      (declare (ignore next-methods))
                      (slot-value (first arguments) slot-name)))))))

(defun ensure-environment-class (environment name superclass-names metaclass-name
                                 slots readers writers default-initargs)
  "Make a class that ENVIRONMENT knows by NAME. Its metaclass is one of Common
Lisp's, because it's only later that Clostrophilia's own classes can have
instances that are classes."
  (let* ((callablep (eq metaclass-name 'mop:funcallable-standard-class))
         (superclasses
           (append (mapcar (lambda (name) (environment-class name environment))
                           superclass-names)
                   (when callablep
                     (list (find-class 'mop:funcallable-standard-object)))))
         (class (make-instance (if callablep
                                   'mop:funcallable-standard-class
                                   'standard-class)
                               :name name
                               :direct-superclasses superclasses
                               :direct-slots slots
                               :direct-default-initargs default-initargs)))
    (setf (environment-class name environment) class)
    (loop for (slot-name . function-name) in readers
          do (ensure-accessor environment class slot-name function-name nil))
    (loop for (slot-name . function-name) in writers
          do (ensure-accessor environment class slot-name function-name t))
    class))

(defun expand-defclass (environment name superclass-names slots options)
  (let ((metaclass (second (assoc :metaclass options)))
        (default-initargs (rest (assoc :default-initargs options)))
        (readers ())
        (writers ()))
    (flet ((slot-form (slot)
             (let ((slot-name (if (consp slot) (first slot) slot))
                   (initargs ())
                   (rest-form ()))
               (loop for (key value) on (if (consp slot) (rest slot) ())
                       by #'cddr
                     do (ecase key
                          (:initarg (push value initargs))
                          (:reader (push (cons slot-name value) readers))
                          (:writer (push (cons slot-name value) writers))
                          (:accessor
                           (push (cons slot-name value) readers)
                           (push (cons slot-name `(setf ,value)) writers))
                          (:initform
                           (setf rest-form
                                 (list* :initform `',value
                                        :initfunction `(lambda () ,value)
                                        rest-form)))
                          ((:type :allocation :documentation)
                           (setf rest-form
                                 (list* key `',value rest-form)))))
               `(list :name ',slot-name :initargs ',(reverse initargs)
                      ,@rest-form))))
      (let ((slot-forms (mapcar #'slot-form slots)))
        `(progn
           (funcall ',#'ensure-environment-class ',environment ',name
                    ',superclass-names
                    ',(if (string= (string metaclass)
                                   "FUNCALLABLE-STANDARD-CLASS")
                          'mop:funcallable-standard-class
                          metaclass)
                    (list ,@slot-forms) ',readers ',writers
                    (list ,@(loop for (key value) on default-initargs by #'cddr
                                  collect `(list ',key ',value
                                                 (lambda () ,value)))))
           ',name)))))

(defun ensure-report (environment name report)
  (let ((class (environment-class name environment)))
    (add-method #'print-object
                (make-instance
                 'standard-method
                 :lambda-list '(condition stream) :qualifiers ()
                 :specializers (list class (find-class 't))
                 :function (lambda (arguments next-methods)
                             (cond (*print-escape*
                                    (call-next arguments next-methods))
                                   ((stringp report)
                                    (write-string report (second arguments)))
                                   (t
                                    (apply report arguments))))))))

(defun expand-define-condition (environment name superclass-names slots options)
  (let ((report (second (assoc :report options))))
    `(progn
       (defclass ,name ,(or superclass-names '(condition)) ,slots
         ,@(remove :report options :key #'first))
       ,@(when report
           `((funcall ',#'ensure-report ',environment ',name
                      ,(if (stringp report) report `(function ,report)))))
       ',name)))

(defun make-environment ()
  "An environment with Common Lisp."
  (let* ((maclina.machine:*client* *client*)
         (environment (make-instance 'environment))
         (run-time (run-time environment)))
    (setf (compilation environment)
          (make-instance 'clostrum-basic:compilation-environment
                         :parent run-time))
    (maclina.vm-cross:initialize-vm *stack-size*)
    (extrinsicl:install-cl *client* run-time)
    (extrinsicl.maclina:install-eval *client* run-time)
    (flet ((define-macro (name function)
             (setf (clostrum:macro-function *client* run-time name) function)))
      ;; The reader makes forms of this macro.
      (let ((name (first '`(,x))))
        (define-macro name (macro-function name)))
      (define-macro 'defgeneric
        (lambda (form env)
          (declare (ignore env))
          (destructuring-bind (name lambda-list &rest options) (rest form)
            (expand-defgeneric environment name lambda-list options))))
      (define-macro 'defmethod
        (lambda (form env)
          (declare (ignore env))
          (expand-defmethod environment (second form) (cddr form))))
      (define-macro 'defclass
        (lambda (form env)
          (declare (ignore env))
          (destructuring-bind (name superclasses slots &rest options) (rest form)
            (expand-defclass environment name superclasses slots options))))
      (define-macro 'define-condition
        (lambda (form env)
          (declare (ignore env))
          (destructuring-bind (name superclasses slots &rest options) (rest form)
            (expand-define-condition environment name superclasses slots
                                     options)))))
    environment))

;;; What Clostrophilia's code asks of the implementation. The classes and
;;; instances that its classes make belong to the next environment, so names
;;; that mean something there end in +1.

(defstruct (instance (:constructor make-instance-of (class contents)))
  class contents)

(defvar *unbound* (make-symbol "UNBOUND"))

;;; The first two elements are a stamp and the slots of the class, which have
;;; the locations -2 and -1.
(defun allocate-general-instance (class size)
  (make-instance-of class (make-array size :initial-element *unbound*)))

(defun instance-access (instance location)
  (svref (instance-contents instance) (+ location 2)))
(defun (setf instance-access) (value instance location)
  (setf (svref (instance-contents instance) (+ location 2)) value))

(defparameter *source-directory*
  (merge-pathnames "../lib/clostrophilia/Code/"
                   (asdf:system-source-directory "clostrophilia-environment")))

(defparameter *source-files*
  '(("Class-hierarchy" "t" "function" "standard-object" "metaobject" "method"
     "standard-method" "standard-accessor-method" "standard-reader-method"
     "standard-writer-method" "slot-definition" "standard-slot-definition"
     "direct-slot-definition" "effective-slot-definition"
     "standard-direct-slot-definition" "standard-effective-slot-definition"
     "method-combination" "standard-method-combination" "specializer"
     "eql-specializer" "class" "forward-referenced-class" "real-class"
     "regular-class" "standard-class" "funcallable-standard-class"
     "built-in-class" "funcallable-standard-object" "simple-function"
     "generic-function" "standard-generic-function")
    ("Slot-definition-initialization" "condition-types"
     "initialize-instance-methods" "reinitialize-instance-methods")
    ("Method-initialization" "direct-slot-definition-p")
    ("Generic-function-invocation" "classp")
    ("Class-initialization" "condition-types"
     "remove-direct-subclass-defgeneric" "remove-direct-subclass-defmethod"
     "add-direct-subclass-defgeneric" "add-direct-subclass-defmethod"
     "default-superclasses" "direct-slot-definition-class"
     "reader-method-class" "writer-method-class"
     "validate-superclass-defgeneric" "validate-superclass-defmethods"
     "check-direct-default-initargs-defun" "check-superclass-list-defun"
     "add-accessor-method" "special-variables"
     "initialize-instance-defmethods" "reinitialize-instance-defmethods"
     "shared-initialize-methods" "allocate-instance"
     "allocate-instance-using-class")
    ("Class-finalization" "generic-functions" "compute-class-precedence-list"
     "compute-default-initargs" "effective-slot-definition-class"
     "compute-effective-slots" "finalize-inheritance")
    ("Instance-structure" "condition-types" "slot-missing" "slot-unbound"
     "slot-boundp-using-class" "slot-value-using-class"
     "slot-makunbound-using-class" "find-slot"
     "slot-value-etc-using-only-class")
    ("Dependent-maintenance" "generic-functions" "methods")
    ("Standard-object-initialization" "shared-initialize-aux")))

(defun load-clostrophilia (environment)
  "Give ENVIRONMENT Clostrophilia's class hierarchy, and what makes, finalizes
and instantiates classes."
  (flet ((define (name function)
           (setf (environment-function name environment) function)))
    (define 'ecclesia:proper-list-p #'ecclesia:proper-list-p)
    (define 'clostrophilia::allocate-general-instance #'allocate-general-instance)
    (define 'clostrophilia::slot-value-using-location+1 #'instance-access)
    (define '(setf clostrophilia::slot-value-using-location+1)
      #'(setf instance-access))
    (define 'clostrophilia::slot-boundp-using-location+1
      (lambda (instance location)
        (not (eq (instance-access instance location) *unbound*))))
    (define 'clostrophilia::slot-makunbound-using-location+1
      (lambda (instance location)
        (setf (instance-access instance location) *unbound*)
        instance)))
  (handler-bind ((warning #'muffle-warning))
    (loop for (directory . files) in *source-files*
          do (dolist (file files)
               (load-source (merge-pathnames
                             (format nil "~A/~A.lisp" directory file)
                             *source-directory*)
                            environment)))
    (evaluate `(setq clostrophilia::+unbound-slot-value+ ',*unbound*)
              environment))
  environment)
