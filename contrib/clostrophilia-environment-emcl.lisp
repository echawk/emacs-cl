;;; Clostrophilia defines classes named T, CLASS and STANDARD-CLASS, among
;;; others, so its source can't be loaded where Common Lisp's own classes live.
;;; This follows the first phases of SICL's bootstrapping, with two environments
;;; that Extrinsicl fills with Common Lisp and Maclina evaluates code in.
;;;
;;; The first has Clostrophilia's source, and its classes under those names.
;;; Closette supplies the classes, generic functions and methods there, so
;;; Clostrophilia's metaobjects are instances of ordinary classes.
;;;
;;; The second has the CLOS that those metaobjects make up. DEFCLASS, DEFGENERIC
;;; and DEFMETHOD make instances of the classes of the first environment, and
;;; Clostrophilia's code finalizes the classes and dispatches the calls.

(defpackage #:clostrophilia-environment
  (:use #:common-lisp)
  (:local-nicknames (#:mop #:closer-mop))
  (:export #:make-clostrophilia #:make-clos #:evaluate #:load-source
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

;;; Extrinsicl has the expansions of places, but leaves it to the client to tell
;;; SETF and its like of them.
(defmethod common-macro-definitions:get-setf-expansion
    ((client client) place &optional environment)
  (extrinsicl:get-setf-expansion client environment #'funcall place))

;;; Declared types are only for information here. Extrinsicl would expand them,
;;; but knows no types of functions with arguments.
(defmethod extrinsicl:process-type-specifier
    ((client client) environment type)
  (declare (ignore environment))
  type)

;;; Incless prints the identity of an object only on the implementations that it
;;; knows.
(defmethod incless:write-identity
    ((client extrinsicl::extrinsicl-format-client) object stream)
  (format stream "{~D}" (el:|object-identity| object)))

(defclass environment ()
  ((run-time :initform (make-instance 'clostrum-basic:run-time-environment)
             :reader run-time)
   (compilation :accessor compilation)
   ;; The generic functions that belong to the environment.
   (generic-functions :initform () :accessor generic-functions)))

(defclass clostrophilia (environment) ()
  (:documentation "The environment that Clostrophilia's source is loaded in."))

(defclass clos (environment)
  ((clostrophilia :initarg :clostrophilia :reader clostrophilia)
   ;; Clostrophilia's classes for those of Common Lisp, by the latter.
   (built-in-classes :initform (make-hash-table :test #'eq)
                     :reader built-in-classes)
   (eql-specializers :initform (make-hash-table) :reader eql-specializers))
  (:documentation "An environment whose CLOS is Clostrophilia's."))

(defun environment-function (name environment)
  (clostrum:fdefinition *client* (run-time environment) name))
(defun (setf environment-function) (function name environment)
  (setf (clostrum:fdefinition *client* (run-time environment) name) function))

(defun define-functions (environment names-and-functions)
  (loop for (name function) on names-and-functions by #'cddr
        do (setf (environment-function name environment) function)))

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
            do (cond ((typep form '(cons (eql in-package)))
                      (eval form))
                     ;; Clostrophilia sets the documentation of a function with
                     ;; the arguments of Common Lisp's DOCUMENTATION, which
                     ;; its own doesn't take.
                     ((typep form '(cons (eql setf)
                                    (cons (cons (eql clostrophilia::documentation)
                                                (cons t cons))))))
                     (t
                      (evaluate form environment)))))))

;;; DEFGENERIC, DEFMETHOD and DEFCLASS. The two environments share the macros,
;;; and have their own methods to make the metaobjects.

(defgeneric make-generic-function (environment name lambda-list options))
(defgeneric make-method (environment generic-function lambda-list qualifiers
                         specializers function)
  (:documentation "Make a method and add it to GENERIC-FUNCTION."))
(defgeneric find-specializer (environment specializer))
(defgeneric call-next (environment arguments next-methods))
(defgeneric make-class (environment name superclass-names metaclass-name slots
                        default-initargs))

(defun ensure-function (environment name lambda-list &optional options)
  "The generic function that NAME has in ENVIRONMENT. One that Extrinsicl took
from Common Lisp gives way to a DEFGENERIC form, but not to a DEFMETHOD form,
for which LAMBDA-LIST is NIL."
  (let ((old (and (clostrum:fboundp *client* (run-time environment) name)
                  (environment-function name environment))))
    (cond ((and old (or (null lambda-list)
                        (member old (generic-functions environment))))
           old)
          (t
           (let ((new (make-generic-function environment name lambda-list
                                             options)))
             (push new (generic-functions environment))
             (setf (environment-function name environment) new))))))

(defun expand-defgeneric (environment name lambda-list options)
  `(progn
     (funcall ',#'ensure-function ',environment ',name ',lambda-list
              ',(remove :method options :key #'first))
     ,@(loop for (key . arguments) in options
             when (eq key :method)
               collect `(defmethod ,name ,@arguments))
     (function ,name)))

(defun generic-lambda-list (lambda-list)
  "A lambda list for the generic function of a method with LAMBDA-LIST."
  (let ((key (position '&key lambda-list))
        (aux (position '&aux lambda-list)))
    (append (subseq lambda-list 0 (or key aux))
            (if key '(&key) ()))))

(defun ensure-method (environment name lambda-list qualifiers specializers
                      function)
  (unless (clostrum:fboundp *client* (run-time environment) name)
    (ensure-function environment name (generic-lambda-list lambda-list)))
  (make-method environment (ensure-function environment name nil)
               lambda-list qualifiers
               (mapcar (lambda (specializer)
                         (find-specializer
                          environment
                          (if (typep specializer '(cons (eql eql)))
                              (list 'eql (evaluate (second specializer)
                                                   environment))
                              specializer)))
                       specializers)
               function))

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
                           (funcall ',#'call-next ',environment
                                    (or arguments ,arguments)
                                    ,next-methods)))
                    (declare (ignorable #'next-method-p #'call-next-method))
                    (block ,(if (consp name) (second name) name)
                      (apply (lambda ,lambda-list ,@rest) ,arguments))))))))

(defun expand-defclass (environment name superclass-names slots options)
  (flet ((slot-form (slot)
           (let ((slot-name (if (consp slot) (first slot) slot))
                 (initargs ())
                 (readers ())
                 (writers ())
                 (rest-form ()))
             (loop for (key value) on (if (consp slot) (rest slot) ()) by #'cddr
                   do (ecase key
                        (:initarg (push value initargs))
                        (:reader (push value readers))
                        (:writer (push value writers))
                        (:accessor (push value readers)
                                   (push `(setf ,value) writers))
                        (:initform
                         (setf rest-form
                               (list* :initform `',value
                                      :initfunction `(lambda () ,value)
                                      rest-form)))
                        ((:type :allocation :documentation)
                         (setf rest-form (list* key `',value rest-form)))))
             `(list :name ',slot-name :initargs ',(reverse initargs)
                    :readers ',readers :writers ',writers ,@rest-form))))
    `(progn
       (funcall ',#'make-class ',environment ',name ',superclass-names
                ',(second (assoc :metaclass options))
                (list ,@(mapcar #'slot-form slots))
                (list ,@(loop for (key value)
                                on (rest (assoc :default-initargs options))
                                by #'cddr
                              collect `(list ',key ',value
                                             (lambda () ,value)))))
       ',name)))

;;; Conditions stay Common Lisp's in both environments, since its functions
;;; signal them.

(defun ensure-report (environment name report)
  (let ((class (environment-class name environment)))
    (add-method #'print-object
                (make-instance
                 'standard-method
                 :lambda-list '(condition stream) :qualifiers ()
                 :specializers (list class (find-class 't))
                 :function (lambda (arguments next-methods)
                             (cond (*print-escape*
                                    (funcall (mop:method-function
                                              (first next-methods))
                                             arguments (rest next-methods)))
                                   ((stringp report)
                                    (write-string report (second arguments)))
                                   (t
                                    (apply report arguments))))))))

(defun expand-define-condition (environment name superclass-names slots options)
  (let ((report (second (assoc :report options)))
        (class-options (remove :report options :key #'first)))
    `(progn
       ,(subst #'make-closette-class #'make-class
               (expand-defclass environment name
                                (or superclass-names '(condition)) slots
                                class-options))
       ,@(when report
           `((funcall ',#'ensure-report ',environment ',name
                      ,(if (stringp report) report `(function ,report)))))
       ',name)))

(defun call-with-handlers (types-and-handlers function)
  "Call FUNCTION with handlers, each a predicate for conditions and a function."
  (handler-bind ((condition
                   (lambda (condition)
                     (loop for (predicate . handler) in types-and-handlers
                           when (funcall predicate condition)
                             do (funcall handler condition)))))
    (funcall function)))

(defun fill-environment (environment)
  "Give ENVIRONMENT Common Lisp."
  (let* ((maclina.machine:*client* *client*)
         (run-time (run-time environment)))
    (setf (compilation environment)
          (make-instance 'clostrum-basic:compilation-environment
                         :parent run-time))
    (maclina.vm-cross:initialize-vm *stack-size*)
    (extrinsicl:install-cl *client* run-time)
    (extrinsicl.maclina:install-eval *client* run-time)
    (define-functions environment
      (list 'documentation #'documentation
            '(setf documentation) #'(setf documentation)))
    (flet ((define-macro (name function)
             (setf (clostrum:macro-function *client* run-time name) function)))
      ;; The reader makes forms of this macro.
      (let ((name (first '`(,x))))
        (define-macro name (macro-function name)))
      ;; Extrinsicl leaves these out, for want of a portable way to do the
      ;; first in terms of the host.
      (define-macro 'handler-bind
        (lambda (form env)
          (declare (ignore env))
          `(funcall ',#'call-with-handlers
                    (list ,@(loop for (type handler) in (second form)
                                  collect `(cons (lambda (condition)
                                                   (typep condition ',type))
                                                 ,handler)))
                    (lambda () ,@(cddr form)))))
      (define-macro 'assert
        (lambda (form env)
          (declare (ignore env))
          (destructuring-bind (test &optional places datum &rest arguments)
              (rest form)
            (declare (ignore places))
            `(unless ,test
               (error ,@(if datum
                            (cons datum arguments)
                            `("The assertion ~S failed." ',test)))))))
      (define-macro 'with-standard-io-syntax
        (lambda (form env)
          (declare (ignore env))
          `(let ((*package* (find-package '#:common-lisp-user))
                 (*print-array* t) (*print-base* 10) (*print-case* :upcase)
                 (*print-circle* nil) (*print-escape* t) (*print-gensym* t)
                 (*print-length* nil) (*print-level* nil) (*print-lines* nil)
                 (*print-miser-width* nil) (*print-pretty* nil)
                 (*print-radix* nil) (*print-readably* t)
                 (*print-right-margin* nil) (*read-base* 10)
                 (*read-default-float-format* 'single-float) (*read-eval* t)
                 (*read-suppress* nil) (*readtable* (copy-readtable nil)))
             ,@(rest form))))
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

;;; The environment of Clostrophilia's source, with metaobjects from Closette.

(defmethod make-generic-function
    ((environment clostrophilia) name lambda-list options)
  (declare (ignore options))
  (make-instance 'standard-generic-function :name name :lambda-list lambda-list))

(defmethod make-method ((environment clostrophilia) generic-function lambda-list
                        qualifiers specializers function)
  (add-method generic-function
              (make-instance 'standard-method
                             :lambda-list lambda-list :qualifiers qualifiers
                             :specializers specializers :function function)))

(defmethod find-specializer ((environment clostrophilia) specializer)
  (cond ((consp specializer) (mop:intern-eql-specializer (second specializer)))
        ;; An argument may be anything, such as a symbol, that has a class of
        ;; Common Lisp and not of the environment.
        ((eq specializer 't) (find-class 't))
        (t (environment-class specializer environment))))

(defmethod call-next ((environment clostrophilia) arguments next-methods)
  (when (null next-methods)
    (error "There is no next method."))
  (funcall (mop:method-function (first next-methods))
           arguments (rest next-methods)))

(defun ensure-closette-accessor (environment class slot-name name writerp)
  (make-method environment
               (ensure-function environment name
                                (if writerp '(new-value object) '(object)))
               (if writerp '(new-value object) '(object))
               ()
               (if writerp (list (find-class 't) class) (list class))
               (if writerp
                   (lambda (arguments next-methods)
                     (declare (ignore next-methods))
                     (setf (slot-value (second arguments) slot-name)
                           (first arguments)))
                   (lambda (arguments next-methods)
                     (declare (ignore next-methods))
                     (slot-value (first arguments) slot-name)))))

(defun make-closette-class (environment name superclass-names metaclass-name slots
                            default-initargs)
  "Make a class that ENVIRONMENT knows by NAME. Its metaclass is one of Common
Lisp's, because Clostrophilia's own metaclasses are only being defined."
  (let* ((callablep (and metaclass-name
                         (string= (string metaclass-name)
                                  "FUNCALLABLE-STANDARD-CLASS")))
         (superclasses
           (append (mapcar (lambda (name) (environment-class name environment))
                           superclass-names)
                   (when callablep
                     (list (find-class 'mop:funcallable-standard-object)))))
         (class (make-instance
                 (if callablep 'mop:funcallable-standard-class 'standard-class)
                 :name name
                 :direct-superclasses superclasses
                 ;; The accessors belong to the environment.
                 :direct-slots
                 (mapcar (lambda (slot)
                           (list* :readers () :writers () slot))
                         slots)
                 :direct-default-initargs default-initargs)))
    (setf (environment-class name environment) class)
    (dolist (slot slots)
      (dolist (reader (getf slot :readers))
        (ensure-closette-accessor environment class (getf slot :name) reader nil))
      (dolist (writer (getf slot :writers))
        (ensure-closette-accessor environment class (getf slot :name) writer t)))
    class))

(defmethod make-class ((environment clostrophilia) name superclass-names
                       metaclass-name slots default-initargs)
  (make-closette-class environment name superclass-names metaclass-name slots
                       default-initargs))

;;; What Clostrophilia's code asks of the implementation. The classes and
;;; instances that its classes make belong to the second environment, so names
;;; that mean something there end in +1.

(defstruct (instance (:constructor make-instance-of (class contents))
                     (:print-object print-instance))
  class contents)

(defun print-instance (instance stream)
  (print-unreadable-object (instance stream :identity t)
    (prin1 (slot-value (instance-class instance) 'clostrophilia::%name) stream)))

(defvar *unbound* (make-symbol "UNBOUND"))

;;; The first two elements are a stamp and the slots of the class, which have
;;; the locations -2 and -1.
(defun allocate-general-instance (class size)
  (make-instance-of class (make-array size :initial-element *unbound*)))

(defun instance-access (instance location)
  (svref (instance-contents instance) (+ location 2)))
(defun (setf instance-access) (value instance location)
  (setf (svref (instance-contents instance) (+ location 2)) value))

;;; Clostrophilia replaces the methods of readers by faster ones, which don't
;;; check if the slot is bound.
(defun unbound-slot-value (environment instance location)
  (flet ((call (name &rest arguments)
           (apply (environment-function name environment) arguments)))
    (call 'slot-unbound (instance-class instance) instance
          (call 'clostrophilia:slot-definition-name
                (find location
                      (call 'clostrophilia:class-slots (instance-class instance))
                      :key (environment-function
                            'clostrophilia:slot-definition-location
                            environment)
                      :test #'eql)))))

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
    ("Method-initialization" "condition-types" "direct-slot-definition-p"
     "initialize-instance-methods" "reinitialize-instance-methods")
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
    ("Standard-object-initialization" "shared-initialize-aux")
    ("Method-combination" "accessor-defgenerics"
     "method-combination-template-defclass" "ensure-method-combination"
     "condition-types" "method-group-specifier" "method-discriminator"
     "long-form-expansion" "short-form-expansion" "find-method-combination-defun"
     "define-method-combination-defmacro" "standard-method-combination"
     "built-in-method-combinations")
    ("Generic-function-initialization" "condition-types" "check-declarations"
     "check-documentation" "method-combination-p" "initialize-instance-methods"
     "reinitialize-instance-methods" "shared-initialize-methods")
    ("Generic-function-invocation" "condition-types" "classp" "sub-specializer-p"
     "specializer-profile" "compute-applicable-methods-using-classes"
     "compute-applicable-methods" "compute-effective-method"
     "discriminating-automaton" "discriminating-tagbody" "maybe-replace-method"
     "no-applicable-method" "standard-accessor-method-p"
     "compute-discriminating-function" "add-remove-direct-method"
     "invalidate-discriminating-function" "add-remove-method")))

(defun make-clostrophilia ()
  "An environment with Clostrophilia. MAKE-CLOS completes it."
  (let ((environment (fill-environment (make-instance 'clostrophilia)))
        (templates (make-hash-table :test #'eq)))
    (do-external-symbols (name '#:ecclesia)
      (when (and (fboundp name) (not (macro-function name)))
        (define-functions environment (list name (fdefinition name)))))
    (define-functions environment
      (list
       'clostrophilia:small-integer= #'=
       'clostrophilia:small-integer< #'<
       'clostrophilia::subtypep-1 (lambda (class1 class2)
                                    (values (subtypep class1 class2)))
       'clostrophilia:set-funcallable-instance-function
       #'mop:set-funcallable-instance-function
       'clostrophilia::allocate-general-instance #'allocate-general-instance
       'clostrophilia::slot-value-using-location+1
       (lambda (instance location)
         (let ((value (instance-access instance location)))
           (if (eq value *unbound*)
               (unbound-slot-value environment instance location)
               value)))
       '(setf clostrophilia::slot-value-using-location+1) #'(setf instance-access)
       'clostrophilia::slot-boundp-using-location+1
       (lambda (instance location)
         (not (eq (instance-access instance location) *unbound*)))
       'clostrophilia::slot-makunbound-using-location+1
       (lambda (instance location)
         (setf (instance-access instance location) *unbound*)
         instance)
       'clostrophilia::make-method-instance
       (lambda (class &rest initargs)
         (apply #'make-instance class initargs))
       'clostrophilia:find-method-combination-template
       (lambda (client name)
         (declare (ignore client))
         (values (gethash name templates)))
       'clostrophilia::ensure-method-combination-template
       (lambda (name determiner function &key documentation)
         (setf (gethash name templates)
               (make-instance
                (environment-class 'clostrophilia:method-combination-template
                                   environment)
                :name name :variant-signature-determiner determiner
                :effective-method-form-function function
                :documentation documentation)))))
    (handler-bind ((warning #'muffle-warning))
      (loop for (directory . files) in *source-files*
            do (dolist (file files)
                 (load-source (merge-pathnames
                               (format nil "~A/~A.lisp" directory file)
                               *source-directory*)
                              environment)))
      (evaluate `(setq clostrophilia::+unbound-slot-value+ ',*unbound*)
                environment)
      ;; Clostrophilia lets no class be the superclass of a built-in class, but
      ;; ours are all made with its classes, INTEGER and the like included.
      (evaluate '(defmethod clostrophilia::validate-superclass
                     ((class built-in-class) (superclass built-in-class))
                  t)
                environment))
    ;; Clostrophilia adds :ALLOW-OTHER-KEYS T to the arguments, where it can be
    ;; taken for an optional one. The functions that DEFMETHOD makes accept other
    ;; keyword arguments anyway.
    (define-functions environment
      (list 'clostrophilia::funcall-method-function
            (lambda (function arguments lambda-list next-methods)
              (declare (ignore lambda-list))
              (funcall function arguments next-methods))))
    environment))

;;; The environment whose CLOS is Clostrophilia's

(defun call-clostrophilia (environment name &rest arguments)
  "Call the function that NAME has in the environment of Clostrophilia."
  (apply (environment-function name (clostrophilia environment)) arguments))

(defun make-metaobject (environment class-name &rest initargs)
  (apply #'make-instance
         (environment-class class-name (clostrophilia environment)) initargs))

(defun metaclass-p (environment object)
  (call-clostrophilia environment 'clostrophilia:classp object))

(defun built-in-class-for (environment class)
  "Clostrophilia's class for CLASS, one of Common Lisp's."
  (let ((table (built-in-classes environment)))
    (or (gethash class table)
        (setf (gethash class table)
              (make-metaobject
               environment 'built-in-class
               :name (class-name class)
               :direct-superclasses
               (mapcar (lambda (superclass)
                         (built-in-class-for environment superclass))
                       (mop:class-direct-superclasses class)))))))

(defun class-of-object (environment object)
  (if (instance-p object)
      (instance-class object)
      (built-in-class-for environment (class-of object))))

(defun stamp (environment object)
  (if (instance-p object)
      (instance-access object -2)
      (call-clostrophilia environment 'clostrophilia::unique-number
                          (class-of-object environment object))))

(defmethod make-generic-function ((environment clos) name lambda-list options)
  (let ((combination (or (rest (assoc :method-combination options)) '(standard)))
        (order (rest (assoc :argument-precedence-order options))))
    (apply #'make-metaobject environment 'standard-generic-function
           :name name :lambda-list lambda-list
           :method-combination
           (call-clostrophilia environment 'clostrophilia:find-method-combination
                               nil (first combination) (rest combination))
           (if order (list :argument-precedence-order order) ()))))

(defmethod make-method ((environment clos) generic-function lambda-list qualifiers
                        specializers function)
  (let ((method (make-metaobject environment 'standard-method
                                 :lambda-list lambda-list :qualifiers qualifiers
                                 :specializers specializers :function function)))
    (call-clostrophilia environment 'clostrophilia:add-method
                        generic-function method)
    method))

(defmethod find-specializer ((environment clos) specializer)
  (cond ((consp specializer)
         (let ((table (eql-specializers environment))
               (object (second specializer)))
           (or (gethash object table)
               (setf (gethash object table)
                     (make-metaobject environment 'clostrophilia:eql-specializer
                                      :object object)))))
        (t (find-clos-class environment specializer))))

(defun find-clos-method (environment generic-function qualifiers specializers
                         errorp)
  (flet ((get (name object)
           (call-clostrophilia environment name object)))
    (let ((specializers (mapcar (lambda (specializer)
                                  (if (or (consp specializer)
                                          (typep specializer 'class))
                                      (find-specializer environment specializer)
                                      specializer))
                                specializers)))
      (or (find-if (lambda (method)
                     (and (equal qualifiers
                                 (get 'clostrophilia:method-qualifiers method))
                          (equal specializers
                                 (get 'clostrophilia:method-specializers
                                      method))))
                   (get 'clostrophilia::generic-function-methods
                        generic-function))
          (when errorp
            (error "~S has no method with the qualifiers ~S and the ~
                    specializers ~S."
                   generic-function qualifiers specializers))))))

(defun find-clos-class (environment name &optional (errorp t))
  (let ((class (environment-class name environment errorp)))
    (if (typep class 'class)
        (built-in-class-for environment class)
        class)))

(defmethod call-next ((environment clos) arguments next-methods)
  (when (null next-methods)
    (error "There is no next method."))
  (funcall (call-clostrophilia environment 'clostrophilia:method-function
                               (first next-methods))
           arguments (rest next-methods)))

(defmethod make-class ((environment clos) name superclass-names metaclass-name slots
                       default-initargs)
  (let ((class (make-metaobject
                environment (or metaclass-name 'standard-class)
                :name name
                :direct-superclasses
                (mapcar (lambda (name) (find-clos-class environment name))
                        superclass-names)
                :direct-slots slots
                :direct-default-initargs default-initargs)))
    (define-clos-class environment name class)
    ;; Clostrophilia leaves it at making a place for the value.
    (dolist (slot (call-clostrophilia
                   environment 'clostrophilia:class-direct-slots class))
      (when (eq :class (call-clostrophilia
                        environment 'clostrophilia:slot-definition-allocation
                        slot))
        (let ((function (call-clostrophilia
                         environment 'clostrophilia:slot-definition-initfunction
                         slot)))
          (setf (car (call-clostrophilia
                      environment 'clostrophilia::slot-definition-storage slot))
                (if function (funcall function) *unbound*)))))
    class))

;;; TYPEP and the like resolve types to those of Common Lisp, so one of these
;;; classes, or its name, expands to a test.
(defvar *predicates* (make-hash-table :test #'eq)
  "The names of the tests for Clostrophilia's classes.")

(defun define-clos-class (environment name class)
  (let ((predicate (make-symbol (string name))))
    (setf (gethash class *predicates*) predicate)
    (setf (environment-class name environment) class
          (environment-function predicate environment)
          (lambda (object) (instance-of-class-p environment object class))
          (clostrum-sys:type-expander *client* (run-time environment) name)
          (lambda (form environment)
            (declare (ignore form environment))
            `(satisfies ,predicate)))))

;;; Clostrum says that the name of a class has no expansion as a type.
(defmethod clostrum:type-expander ((client client) environment name)
  (or (clostrum-sys:type-expander
       client (maclina.compile:run-time-environment client environment) name)
      (call-next-method)))

(defmethod clostrum:type-expand-1 ((client client) environment type)
  (let ((predicate (and (not (typep type '(or symbol cons class)))
                        (gethash type *predicates*))))
    (if predicate
        (values `(satisfies ,predicate) t)
        (call-next-method))))

(defun instance-of-class-p (environment object class)
  (and (member (if (typep class 'class)
                   (built-in-class-for environment class)
                   class)
               (call-clostrophilia
                      environment 'clostrophilia:class-precedence-list
                      (class-of-object environment object)))
       t))

(defun make-object (environment class &rest initargs)
  (let ((class (if (symbolp class) (environment-class class environment) class)))
    (if (typep class 'class)
        (apply #'make-instance class initargs)
        (multiple-value-bind (instance initargs)
            (apply #'call-clostrophilia environment
                   'clostrophilia:allocate-instance-using-class class initargs)
          (apply (environment-function 'initialize-instance environment)
                 instance initargs)
          instance))))

(defun make-clos (clostrophilia)
  "An environment in which DEFCLASS, DEFGENERIC and DEFMETHOD make instances of
the classes of CLOSTROPHILIA, which can only serve one."
  (let ((environment (fill-environment
                      (make-instance 'clos :clostrophilia clostrophilia))))
    (labels
          ((slot-exists-p (object name)
             (and (find name
                        (call-clostrophilia environment
                                            'clostrophilia:class-slots
                                            (class-of-object environment object))
                        :key (environment-function
                              'clostrophilia:slot-definition-name
                              clostrophilia))
                  t))
           ;; Clostrophilia takes what SLOT-MISSING returns for a slot.
           (slot-operator (name operation result)
             (lambda (object slot-name)
               (let ((class (class-of-object environment object)))
                 (values
                  (if (slot-exists-p object slot-name)
                      (funcall result
                               (call-clostrophilia environment name class object
                                                   slot-name)
                               object)
                      (funcall result
                               (funcall (environment-function 'slot-missing
                                                              environment)
                                        class object slot-name operation)
                               object))))))
           (value (value object) (declare (ignore object)) value)
           (truth (value object) (declare (ignore object)) (if value t nil))
           (object (value object) (declare (ignore value)) object)
           (built-in-class-named (name)
             (built-in-class-for environment (find-class name))))
      (define-functions clostrophilia
        (list
         'clostrophilia::class-of+1
         (lambda (object) (class-of-object environment object))
         'clostrophilia::stamp+1
         (lambda (object) (stamp environment object))
         'clostrophilia::find-class-t (lambda () (built-in-class-named 't))
         'clostrophilia::ensure-generic-function+1
         (lambda (name &key lambda-list)
           (ensure-function environment name lambda-list))
         'slot-value
         (slot-operator 'clostrophilia::slot-value-using-only-class 'slot-value
                        #'value)))
      (evaluate `(setq clostrophilia::*class-t+1* ',(built-in-class-named 't))
                clostrophilia)
      (define-functions environment
        (list
         'class-of (lambda (object) (class-of-object environment object))
         'find-class (lambda (name &optional (errorp t) lexical-environment)
                       (declare (ignore lexical-environment))
                       (find-clos-class environment name errorp))
         'class-name (environment-function 'clostrophilia:class-name
                                           clostrophilia)
         'method-qualifiers (environment-function 'clostrophilia:method-qualifiers
                                                 clostrophilia)
         'compute-applicable-methods
         (environment-function 'compute-applicable-methods clostrophilia)
         'add-method (lambda (generic-function method)
                       (call-clostrophilia environment 'clostrophilia:add-method
                                           generic-function method)
                       generic-function)
         'remove-method (lambda (generic-function method)
                          (when (eq generic-function
                                    (call-clostrophilia
                                     environment
                                     'clostrophilia:method-generic-function
                                     method))
                            (call-clostrophilia
                             environment 'clostrophilia:remove-method
                             generic-function method))
                          generic-function)
         'find-method (lambda (generic-function qualifiers specializers
                               &optional (errorp t))
                        (find-clos-method environment generic-function qualifiers
                                          specializers errorp))
         'ensure-generic-function
         (lambda (name &key (lambda-list '(&rest arguments)))
           (let ((run-time (run-time environment)))
             (when (and (clostrum:fboundp *client* run-time name)
                        (not (member
                              (clostrum:fdefinition *client* run-time name)
                              (generic-functions environment))))
               (error "~S already names something other than a generic function."
                      name)))
           (ensure-function environment name lambda-list))
         'allocate-instance
         (lambda (class &rest initargs)
           (values (apply #'call-clostrophilia environment
                          'clostrophilia:allocate-instance-using-class
                          class initargs)))
         'slot-exists-p #'slot-exists-p
         'make-instance (lambda (class &rest initargs)
                          (apply #'make-object environment class initargs))
         'slot-value
         (slot-operator 'clostrophilia::slot-value-using-only-class 'slot-value
                        #'value)
         '(setf slot-value)
         (lambda (value object name)
           (let ((class (class-of-object environment object)))
             (if (slot-exists-p object name)
                 (call-clostrophilia
                  environment '(setf clostrophilia::slot-value-using-only-class)
                  value class object name)
                 (funcall (environment-function 'slot-missing environment)
                          class object name 'setf value)))
           value)
         'slot-boundp
         (slot-operator 'clostrophilia::slot-boundp-using-only-class 'slot-boundp
                        #'truth)
         'slot-makunbound
         (slot-operator 'clostrophilia::slot-makunbound-using-only-class
                        'slot-makunbound #'object)
         'clostrophilia::shared-initialize-aux-1
         (environment-function 'clostrophilia::shared-initialize-aux
                               clostrophilia)))
      ;; The classes of the metaobjects, which are Clostrophilia's
      (dolist (name '(class built-in-class standard-class generic-function
                      standard-generic-function method standard-method
                      method-combination))
        (define-clos-class environment name
          (environment-class name clostrophilia)))
      (define-clos-class environment 'standard-object
            (make-metaobject environment 'standard-class
                             :name 'standard-object
                             :direct-superclasses
                             (list (built-in-class-named 't))))
      (evaluate `(setq clostrophilia::*standard-object*
                       ',(environment-class 'standard-object environment))
                clostrophilia)
      ;; Programs specialize these, so Clostrophilia calls those of the
      ;; environment.
      (loop for (name lambda-list form)
              in '((slot-unbound (class object name)
                    (error 'unbound-slot :name name :instance object))
                   (slot-missing (class object name operation &optional value)
                    (error "~S has no slot named ~S." object name))
                   (no-applicable-method (function &rest arguments)
                    (error "~S has no applicable method for ~S."
                           function arguments)))
            do (evaluate `(defgeneric ,name ,lambda-list
                            (:method ,lambda-list ,form))
                         environment)
               (setf (environment-function name clostrophilia)
                     (environment-function name environment)))
      (dolist (file '("shared-initialize" "initialize-instance"
                      "reinitialize-instance"))
        (load-source (merge-pathnames
                      (format nil "Standard-object-initialization/~A.lisp" file)
                      *source-directory*)
                     environment)))
    environment))
