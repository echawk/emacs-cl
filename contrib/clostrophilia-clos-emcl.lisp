;;; The second environment of clostrophilia-environment-emcl.lisp, whose CLOS is
;;; Clostrophilia's. What Clostrophilia leaves out is here: classes that aren't
;;; defined yet, redefined classes, CHANGE-CLASS, the checks of forms and
;;; arguments, and the functions of Common Lisp on top of its own.

(in-package #:clostrophilia-environment)

(defun call-clostrophilia (environment name &rest arguments)
  "Call the function that NAME has in the environment of Clostrophilia."
  (apply (environment-function name (clostrophilia environment)) arguments))

(defun call-function (environment name &rest arguments)
  (apply (environment-function name environment) arguments))

(defun make-metaobject (environment class-name &rest initargs)
  (apply #'make-instance
         (environment-class class-name (clostrophilia environment)) initargs))

(defun metaobject-p (environment object class-name)
  (typep object (environment-class class-name (clostrophilia environment))))

(define-condition simple-program-error (simple-condition program-error) ())

(defun check (condition control &rest arguments)
  "Signal a PROGRAM-ERROR unless CONDITION is true."
  (unless condition
    (error 'simple-program-error :format-control control
                                 :format-arguments arguments)))

;;; Classes

(defvar *type-expansions* (make-hash-table :test #'eq)
  "What Clostrophilia's classes expand to as types: tests, or for its built-in
classes those of Common Lisp.")

(defun built-in-class-for (environment class)
  "Clostrophilia's class for CLASS, one of Common Lisp's."
  (let ((table (built-in-classes environment)))
    (or (gethash class table)
        (let ((metaobject
                (make-metaobject
                 environment 'built-in-class
                 :name (class-name class)
                 :direct-superclasses
                 (mapcar (lambda (superclass)
                           (built-in-class-for environment superclass))
                         (mop:class-direct-superclasses class)))))
          (setf (gethash metaobject *type-expansions*) class
                (gethash class table) metaobject)))))

(defun class-metaobject (environment class)
  (if (typep class 'class) (built-in-class-for environment class) class))

(defun find-clos-class (environment name &optional (errorp t))
  (let ((class (environment-class name environment errorp)))
    (and class (class-metaobject environment class))))

(defun class-of-object (environment object)
  (cond ((instance-p object)
         (let ((class (instance-class object)))
           (unless (and (call-clostrophilia
                         environment 'clostrophilia:class-finalized-p class)
                        (= (instance-access object -2)
                           (call-clostrophilia
                            environment 'clostrophilia::unique-number class)))
             (update-obsolete-instance environment object)))
         (instance-class object))
        (t
         (built-in-class-for environment (class-of object)))))

(defun stamp (environment object)
  (if (instance-p object)
      (instance-access object -2)
      (call-clostrophilia environment 'clostrophilia::unique-number
                          (class-of-object environment object))))

(defun class-slot-named (environment class name)
  (find name (call-clostrophilia environment 'clostrophilia:class-slots class)
        :key (environment-function 'clostrophilia:slot-definition-name
                                   (clostrophilia environment))))

(defun precedence-list (environment class)
  (unless (or (metaobject-p environment class 'built-in-class)
              (call-clostrophilia environment 'clostrophilia:class-finalized-p
                                  class))
    (call-clostrophilia environment 'clostrophilia:finalize-inheritance class))
  (call-clostrophilia environment 'clostrophilia:class-precedence-list class))

(defun find-superclass (environment name)
  (or (find-clos-class environment name nil)
      (gethash name (forward-referenced-classes environment))
      (setf (gethash name (forward-referenced-classes environment))
            (make-metaobject environment 'clostrophilia:forward-referenced-class
                             :name name))))

(defun superclass-p (environment class subclass)
  "Whether CLASS is SUBCLASS or a superclass, finalized or not."
  (or (eq class subclass)
      (some (lambda (superclass) (superclass-p environment class superclass))
            (call-clostrophilia environment
                                'clostrophilia:class-direct-superclasses
                                subclass))))

(defun class-with-subclasses (environment class)
  (let ((classes ()))
    (labels ((visit (class)
               (unless (member class classes)
                 (push class classes)
                 (mapc #'visit
                       (call-clostrophilia
                        environment 'clostrophilia:class-direct-subclasses
                        class)))))
      (visit class))
    classes))

(defun finalizable-p (environment class)
  (and (not (metaobject-p environment class
                          'clostrophilia:forward-referenced-class))
       (every (lambda (superclass) (finalizable-p environment superclass))
              (call-clostrophilia environment
                                  'clostrophilia:class-direct-superclasses
                                  class))))

(defun forget-calls (environment)
  "Have the generic functions find their methods again."
  (let ((invalidate (environment-function
                     'clostrophilia::invalidate-discriminating-function
                     (clostrophilia environment))))
    (loop for function being the hash-keys of (generic-functions environment)
          do (call-clostrophilia environment
                                 '(setf clostrophilia::call-history)
                                 () function)
             (funcall invalidate function))))

(defun remove-accessors (environment class)
  "Remove the accessors that the definition of CLASS made."
  (let ((slots (call-clostrophilia environment 'clostrophilia:class-direct-slots
                                   class)))
    (dolist (method (call-clostrophilia
                     environment 'clostrophilia:specializer-direct-methods class))
      (when (and (call-clostrophilia
                  environment 'clostrophilia::standard-accessor-method-p method)
                 (member (call-clostrophilia
                          environment
                          'clostrophilia:accessor-method-slot-definition method)
                         slots))
        (call-clostrophilia environment 'clostrophilia:remove-method
                            (call-clostrophilia
                             environment 'clostrophilia:method-generic-function
                             method)
                            method)))))

(defun redefine-class (environment class &rest initargs)
  (let ((finalized (remove-if-not
                    (environment-function 'clostrophilia:class-finalized-p
                                          (clostrophilia environment))
                    (class-with-subclasses environment class))))
    (remove-accessors environment class)
    (apply #'reinitialize-instance class initargs)
    (dolist (class finalized)
      (call-clostrophilia environment '(setf clostrophilia:class-finalized-p)
                          nil class))
    ;; Each gets a new stamp, so its instances are obsolete.
    (dolist (class finalized)
      (when (finalizable-p environment class)
        (precedence-list environment class)))
    (forget-calls environment)))

(defun initialize-shared-slots (environment class old-slots)
  "Give the shared slots their values, which Clostrophilia only makes a place
for. A slot that was shared among OLD-SLOTS keeps its value."
  (flet ((get (name slot) (call-clostrophilia environment name slot)))
    (dolist (slot (get 'clostrophilia:class-direct-slots class))
      (when (eq :class (get 'clostrophilia:slot-definition-allocation slot))
        (let ((old (find (get 'clostrophilia:slot-definition-name slot) old-slots
                         :key (environment-function
                               'clostrophilia:slot-definition-name
                               (clostrophilia environment))))
              (function (get 'clostrophilia:slot-definition-initfunction slot)))
          (setf (car (get 'clostrophilia::slot-definition-storage slot))
                (cond ((and old
                            (eq :class
                                (get 'clostrophilia:slot-definition-allocation
                                     old)))
                       (car (get 'clostrophilia::slot-definition-storage old)))
                      (function (funcall function))
                      (t *unbound*))))))))

(defmethod make-class ((environment clos) name superclass-names metaclass-name slots
                       default-initargs)
  (let* ((metaclass (environment-class (or metaclass-name 'standard-class)
                                       (clostrophilia environment)))
         (named (find-clos-class environment name nil))
         ;; A class that got another name isn't redefined.
         (old (and named
                   (eq name (call-clostrophilia
                             environment 'clostrophilia:class-name named))
                   named))
         (old-slots (and old (call-clostrophilia
                              environment 'clostrophilia:class-direct-slots old)))
         (forward (and (null old)
                       (gethash name (forward-referenced-classes environment))))
         (superclasses (mapcar (lambda (name) (find-superclass environment name))
                               superclass-names))
         (initargs (list :name name :direct-superclasses superclasses
                         :direct-slots slots
                         :direct-default-initargs default-initargs))
         (class (or old forward)))
    (dolist (superclass superclasses)
      (when (and (metaobject-p environment superclass 'built-in-class)
                 (not (eq superclass (find-clos-class environment 't))))
        (error "~S can't be a superclass of ~S." superclass name)))
    (when old
      (unless (eq metaclass (class-of old))
        (error "~S isn't an instance of ~S, so it can't be redefined." old
               metaclass)))
    (when class
      (when (some (lambda (superclass)
                    (superclass-p environment class superclass))
                  superclasses)
        (error "~S can't be a superclass of itself." name)))
    (when forward
      (change-class forward metaclass)
      (remhash name (forward-referenced-classes environment)))
    (if class
        (apply #'redefine-class environment class initargs)
        (setf class (apply #'make-instance metaclass initargs)))
    (unless old
      (define-clos-class environment name class))
    (initialize-shared-slots environment class old-slots)
    class))

;;; TYPEP and the like resolve types to those of Common Lisp, so one of these
;;; classes, or its name, expands to a test.
(defun define-clos-class (environment name class)
  (let ((predicate (make-symbol (string name))))
    (setf (gethash class *type-expansions*) `(satisfies ,predicate))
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
  (let ((expansion (and (not (typep type '(or symbol cons class)))
                        (gethash type *type-expansions*))))
    (if expansion
        (values expansion t)
        (call-next-method))))

(defun instance-of-class-p (environment object class)
  (and (member (class-metaobject environment class)
               (precedence-list environment (class-of-object environment object)))
       t))

(defun type-class (environment type)
  "The class that the type specifier TYPE is or names, if any."
  (cond ((typep type 'class) (built-in-class-for environment type))
        ((metaobject-p environment type 'class) type)
        ((and type (symbolp type)) (find-clos-class environment type nil))))

(defun make-subtypep (environment)
  "SUBTYPEP for ENVIRONMENT, which knows nothing of the predicates that types
expand to."
  (let ((subtypep (environment-function 'subtypep environment)))
    (lambda (type1 type2 &optional lexical-environment)
      (let ((class1 (type-class environment type1))
            (class2 (type-class environment type2)))
        (if (and class1 class2)
            (values (and (member class2 (precedence-list environment class1)) t)
                    t)
            (funcall subtypep type1 type2 lexical-environment))))))

;;; Instances

(defun check-initarg-list (initargs)
  (check (evenp (length initargs))
         "The initialization arguments ~S are of odd length." initargs)
  (loop for (key) on initargs by #'cddr
        do (check (symbolp key) "The initialization argument ~S isn't a symbol."
                  key)))

(defun check-initargs (environment class initargs &rest names)
  "Check the INITARGS for an instance of CLASS. Besides its slots, the methods of
the generic functions with NAMES can make them valid."
  (check-initarg-list initargs)
  (unless (getf initargs :allow-other-keys)
    (let ((valid (cons :allow-other-keys
                       (loop for slot in (call-clostrophilia
                                          environment 'clostrophilia:class-slots
                                          class)
                             append (call-clostrophilia
                                     environment
                                     'clostrophilia:slot-definition-initargs
                                     slot)))))
      (flet ((invalid ()
               (loop for (key) on initargs by #'cddr
                     unless (member key valid) return key)))
        (when (invalid)
          (dolist (name names)
            (dolist (method (methods-for-instance environment name class))
              (multiple-value-bind (keywords allowedp)
                  (method-keywords environment method)
                (when allowedp
                  (return-from check-initargs))
                (setf valid (append keywords valid)))))
          (when (invalid)
            (error "~S isn't a valid initialization argument for ~S." (invalid)
                   class)))))))

(defun methods-for-instance (environment name class)
  "The methods that may be applicable when the generic function with NAME
initializes an instance of CLASS."
  (let ((position (if (eq name 'update-instance-for-different-class) 1 0))
        (classes (precedence-list environment
                                  (if (eq name 'allocate-instance)
                                      (class-of-object environment class)
                                      class))))
    (remove-if-not
     (lambda (method)
       (let ((specializer (nth position
                               (call-clostrophilia
                                environment 'clostrophilia:method-specializers
                                method))))
         (and (not (member method (system-methods environment)))
              (or (metaobject-p environment specializer
                                'clostrophilia:eql-specializer)
                  (member specializer classes)))))
     (call-clostrophilia environment 'clostrophilia::generic-function-methods
                         (environment-function name environment)))))

(defun make-object (environment class &rest initargs)
  (multiple-value-bind (instance initargs)
      (progn
        (precedence-list environment class)
        (apply #'call-clostrophilia environment
               'clostrophilia:allocate-instance-using-class class initargs))
    (check-initargs environment class initargs 'allocate-instance
                    'initialize-instance 'shared-initialize)
    (apply #'call-function environment 'initialize-instance instance initargs)
    instance))

(defun allocate-object (environment class &rest initargs)
  (values (apply #'call-clostrophilia environment
                 'clostrophilia:allocate-instance-using-class class initargs)))

(defun copy-slots (environment old-slots old-contents instance)
  "Copy the values of OLD-SLOTS in OLD-CONTENTS to the slots of INSTANCE. Return
the names of the slots that are new, the names of the old ones that the instance
no longer has, and a property list of their values."
  (let ((new-slots (instance-access instance -1))
        (source (make-instance-of nil old-contents))
        (added ())
        (discarded ())
        (property-list ()))
    (labels ((name (slot)
               (call-clostrophilia environment 'clostrophilia:slot-definition-name
                                   slot))
             (location (slot)
               (call-clostrophilia environment
                                   'clostrophilia:slot-definition-location slot))
             (counterpart (slot slots)
               (find (name slot) slots :key #'name)))
      (dolist (slot new-slots)
        (when (integerp (location slot))
          (let ((old (counterpart slot old-slots)))
            (if old
                (setf (instance-access instance (location slot))
                      (if (consp (location old))
                          (car (location old))
                          (instance-access source (location old))))
                (push (name slot) added)))))
      (dolist (slot old-slots)
        (when (integerp (location slot))
          (let ((new (counterpart slot new-slots))
                (value (instance-access source (location slot))))
            (unless (and new (integerp (location new)))
              (push (name slot) discarded)
              (unless (eq value *unbound*)
                (setf property-list
                      (list* (name slot) value property-list))))))))
    (values added discarded property-list)))

(defun update-obsolete-instance (environment instance)
  "Give INSTANCE the slots that its class has now."
  (let* ((old-contents (instance-contents instance))
         (old-slots (instance-access instance -1))
         (class (instance-class instance)))
    (precedence-list environment class)
    (setf (instance-contents instance)
          (instance-contents (allocate-object environment class)))
    (multiple-value-bind (added discarded property-list)
        (copy-slots environment old-slots old-contents instance)
      (call-function environment 'update-instance-for-redefined-class
                     instance added discarded property-list))))

(defun change-object-class (environment instance class &rest initargs)
  (precedence-list environment class)
  (check-initargs environment class initargs
                  'update-instance-for-different-class 'shared-initialize)
  (let ((previous (make-instance-of (instance-class instance)
                                    (instance-contents instance))))
    (setf (instance-contents instance)
          (instance-contents (allocate-object environment class))
          (instance-class instance) class)
    (let ((added (copy-slots environment (instance-access previous -1)
                             (instance-contents previous) instance)))
      (apply #'call-function environment 'update-instance-for-different-class
             previous instance initargs))
    instance))

(defun slots-only-in (environment instance previous)
  "The names of the local slots of INSTANCE that PREVIOUS doesn't have."
  (loop for slot in (instance-access instance -1)
        for name = (call-clostrophilia
                    environment 'clostrophilia:slot-definition-name slot)
        unless (or (consp (call-clostrophilia
                           environment 'clostrophilia:slot-definition-location
                           slot))
                   (class-slot-named environment (instance-class previous) name))
          collect name))

(defun make-obsolete (environment class)
  (dolist (class (class-with-subclasses environment class))
    (call-clostrophilia environment '(setf clostrophilia::unique-number)
                        (call-clostrophilia environment
                                            'clostrophilia::new-unique-number)
                        class))
  (forget-calls environment)
  class)

;;; Generic functions

(defun parameters (lambda-list)
  "The numbers of required and optional parameters, whether there may be more
arguments, the keywords, or :NONE, and whether others are allowed. LAMBDA-LIST
is that of a method or a generic function."
  (let ((parsed (ecclesia:parse-ordinary-lambda-list lambda-list)))
    (flet ((parameters (list) (if (eq list :none) () list)))
      (values (length (ecclesia:required parsed))
              (length (parameters (ecclesia:optionals parsed)))
              (not (and (eq (ecclesia:rest-body parsed) :none)
                        (eq (ecclesia:keys parsed) :none)))
              (if (eq (ecclesia:keys parsed) :none)
                  :none
                  (mapcar #'caar (ecclesia:keys parsed)))
              (ecclesia:allow-other-keys parsed)))))

(defun check-congruence (generic-lambda-list lambda-list)
  (multiple-value-bind (required1 optional1 more1p keywords1)
      (parameters generic-lambda-list)
    (multiple-value-bind (required2 optional2 more2p keywords2 allowedp)
        (parameters lambda-list)
      (check (and (= required1 required2)
                  (= optional1 optional2)
                  (eq more1p more2p)
                  (or allowedp
                      (eq keywords1 :none)
                      (eq keywords2 :none)
                      (subsetp keywords1 keywords2)))
             "The lambda list ~S of a method isn't congruent with ~S, that of ~
              the generic function."
             lambda-list generic-lambda-list))))

(defun lambda-list-of (environment generic-function)
  (call-clostrophilia environment 'clostrophilia:generic-function-lambda-list
                      generic-function))

(defun check-methods (environment generic-function lambda-list)
  (dolist (method (call-clostrophilia
                   environment 'clostrophilia::generic-function-methods
                   generic-function))
    (check-congruence lambda-list
                      (call-clostrophilia
                       environment 'clostrophilia:method-lambda-list method))))

(defun method-keywords (environment method)
  (multiple-value-bind (required optional morep keywords allowedp)
      (parameters (call-clostrophilia
                   environment 'clostrophilia:method-lambda-list method))
    (declare (ignore required optional morep))
    (values (if (eq keywords :none) () keywords) allowedp)))

(defmethod make-generic-function ((environment clos) name lambda-list options)
  (let ((order (rest (assoc :argument-precedence-order options))))
    (check (or (null order)
               (let ((required (ldiff lambda-list
                                      (member-if (lambda (parameter)
                                                   (member parameter
                                                           lambda-list-keywords))
                                                 lambda-list))))
                 (and (= (length order) (length required))
                      (null (set-exclusive-or order required)))))
           "~S isn't an order of the required arguments of ~S." order name)
    (apply #'make-metaobject environment 'standard-generic-function
           :name name :lambda-list lambda-list
           :method-combination (find-combination environment options)
           (if order (list :argument-precedence-order order) ()))))

(defun find-combination (environment options)
  (let ((combination (or (rest (assoc :method-combination options))
                         '(standard))))
    (call-clostrophilia environment 'clostrophilia:find-method-combination
                        nil (first combination) (rest combination))))

(defun reinitialize-generic-function (environment function lambda-list
                                      &rest initargs)
  (check-methods environment function lambda-list)
  (apply #'reinitialize-instance function :lambda-list lambda-list initargs)
  (call-clostrophilia environment
                      'clostrophilia::compute-and-set-specializer-profile
                      function)
  (call-clostrophilia environment '(setf clostrophilia::call-history) ()
                      function)
  (call-clostrophilia environment
                      'clostrophilia::invalidate-discriminating-function function))

(defun check-generic-function-name (environment name)
  (let ((run-time (run-time environment)))
    (check (or (environment-generic-function name environment)
               (not (or (clostrum:fboundp *client* run-time name)
                        (and (symbolp name)
                             (or (clostrum:macro-function *client* run-time name)
                                 (clostrum:special-operator-p *client* run-time
                                                              name))))))
           "~S already names something other than a generic function." name)))

(defmethod check-generic-function-form ((environment clos) name lambda-list options)
  (check-generic-function-name environment name)
  (ecclesia:parse-generic-function-lambda-list lambda-list)
  (loop for ((key) . rest) on options
        do (check (member key '(declare :argument-precedence-order :documentation
                                :generic-function-class :method-class
                                :method-combination))
                  "~S isn't an option of DEFGENERIC." key)
           (check (or (eq key 'declare) (not (assoc key rest)))
                  "The option ~S of DEFGENERIC occurs twice." key)))

(defmethod redefine-generic-function
    ((environment clos) generic-function lambda-list options)
  (dolist (method (call-clostrophilia environment 'clostrophilia::initial-methods
                                      generic-function))
    (when (eq generic-function
              (call-clostrophilia environment
                                  'clostrophilia:method-generic-function method))
      (call-clostrophilia environment 'clostrophilia:remove-method
                          generic-function method)))
  (call-clostrophilia environment '(setf clostrophilia::initial-methods) ()
                      generic-function)
  (let ((order (rest (assoc :argument-precedence-order options))))
    (apply #'reinitialize-generic-function environment generic-function
           lambda-list
           :method-combination (find-combination environment options)
           (if order (list :argument-precedence-order order) ()))))

(defmethod note-initial-method ((environment clos) method)
  (let ((function (call-clostrophilia
                   environment 'clostrophilia:method-generic-function method)))
    (call-clostrophilia environment '(setf clostrophilia::initial-methods)
                        (cons method
                              (call-clostrophilia
                               environment 'clostrophilia::initial-methods
                               function))
                        function)
    method))

(defun ensure-clos-function (environment name
                             &key (lambda-list '(&rest arguments) lambda-list-p)
                               argument-precedence-order
                             &allow-other-keys)
  "ENSURE-GENERIC-FUNCTION, whose other arguments are ignored."
  (check-generic-function-name environment name)
  (let ((old (environment-generic-function name environment))
        (order (if argument-precedence-order
                   (list :argument-precedence-order argument-precedence-order)
                   ())))
    (cond ((null old)
           (ensure-function environment name lambda-list
                            (if order (list (cons (first order) (second order)))
                                ())))
          (t
           (when lambda-list-p
             (apply #'reinitialize-generic-function environment old lambda-list
                    order))
           old))))

(defun check-argument-count (environment generic-function arguments)
  (multiple-value-bind (required optional morep)
      (parameters (lambda-list-of environment generic-function))
    (check (and (<= required (length arguments))
                (or morep (<= (length arguments) (+ required optional))))
           "~S got ~D argument~:P." generic-function (length arguments))))

(defun check-keywords (arguments start keywords)
  (let ((arguments (nthcdr start arguments)))
    (check (evenp (length arguments)) "The keyword arguments ~S are of odd length."
           arguments)
    (unless (getf arguments :allow-other-keys)
      (loop for (key) on arguments by #'cddr
            do (check (or (eq key :allow-other-keys) (member key keywords))
                      "~S isn't a keyword that an applicable method accepts."
                      key)))))

(defun add-keyword-check (environment generic-function methods effective-method)
  "EFFECTIVE-METHOD, a lambda expression, with a check of the keyword arguments if
the METHODS call for one."
  (multiple-value-bind (required optional morep keywords allowedp)
      (parameters (lambda-list-of environment generic-function))
    (declare (ignore morep))
    (unless (or allowedp (eq keywords :none))
      (dolist (method methods)
        (multiple-value-bind (more allowedp) (method-keywords environment method)
          (when allowedp
            (return-from add-keyword-check effective-method))
          (setf keywords (union more keywords))))
      (return-from add-keyword-check
        `(lambda (arguments)
           (funcall ',#'check-keywords arguments ,(+ required optional) ',keywords)
           (funcall ,effective-method arguments))))
    effective-method))

;;; Methods

(defmethod function-for-method ((environment clos) name lambda-list)
  (check-generic-function-name environment name)
  (ensure-function environment name (generic-lambda-list lambda-list)))

(defun add-clos-method (environment generic-function method)
  (check-congruence (lambda-list-of environment generic-function)
                    (call-clostrophilia
                     environment 'clostrophilia:method-lambda-list method))
  (call-clostrophilia environment 'clostrophilia:add-method generic-function
                      method)
  generic-function)

(defmethod make-method ((environment clos) generic-function lambda-list qualifiers
                        specializers function)
  (let ((method (make-metaobject environment 'standard-method
                                 :lambda-list lambda-list :qualifiers qualifiers
                                 :specializers specializers :function function)))
    (add-clos-method environment generic-function method)
    method))

(defun remove-clos-method (environment generic-function method)
  (when (eq generic-function
            (call-clostrophilia environment
                                'clostrophilia:method-generic-function method))
    (call-clostrophilia environment 'clostrophilia:remove-method generic-function
                        method))
  generic-function)

(defmethod find-specializer ((environment clos) specializer)
  (cond ((consp specializer)
         (let ((table (eql-specializers environment))
               (object (second specializer)))
           (or (gethash object table)
               (setf (gethash object table)
                     (make-metaobject environment 'clostrophilia:eql-specializer
                                      :object object)))))
        ((symbolp specializer) (find-clos-class environment specializer))
        (t (class-metaobject environment specializer))))

(defun find-clos-method (environment generic-function qualifiers specializers
                         &optional (errorp t))
  (flet ((get (name object)
           (call-clostrophilia environment name object)))
    (let ((specializers (mapcar (lambda (specializer)
                                  (find-specializer environment specializer))
                                specializers)))
      (unless (= (length specializers)
                 (parameters (lambda-list-of environment generic-function)))
        (error "~S is the wrong number of specializers for ~S." specializers
               generic-function))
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

(defun check-next-arguments (environment arguments new-arguments method)
  "Check that NEW-ARGUMENTS have the same applicable methods as ARGUMENTS."
  (let ((function (call-clostrophilia
                   environment 'clostrophilia:method-generic-function method)))
    (when function
      (let ((required (parameters (lambda-list-of environment function))))
        (unless (loop repeat required
                      for old in arguments for new in new-arguments
                      always (eq old new))
          (flet ((methods (arguments)
                   (call-clostrophilia environment 'compute-applicable-methods
                                       function arguments)))
            (unless (equal (methods arguments) (methods new-arguments))
              (error "The applicable methods of ~S for ~S aren't those for ~S."
                     function new-arguments arguments))))))))

(defmethod call-next ((environment clos) arguments new-arguments next-methods)
  (when (null next-methods)
    (error "There is no next method."))
  (when new-arguments
    (check-next-arguments environment arguments new-arguments
                          (first next-methods)))
  (funcall (call-clostrophilia environment 'clostrophilia:method-function
                               (first next-methods))
           (or new-arguments arguments) (rest next-methods)))

;;; The functions of Common Lisp

(defun object-loading-form (environment object
                            &key (slot-names nil slot-names-p)
                              ((:environment lexical-environment)))
  "MAKE-LOAD-FORM-SAVING-SLOTS for an instance of a class of ENVIRONMENT."
  (declare (ignore lexical-environment))
  (let ((class (class-of-object environment object)))
    (values
     `(allocate-instance
       (find-class ',(call-clostrophilia environment 'clostrophilia:class-name
                                         class)))
     `(progn
        ,@(loop for slot in (call-clostrophilia
                             environment 'clostrophilia:class-slots class)
                for name = (call-clostrophilia
                            environment 'clostrophilia:slot-definition-name slot)
                when (and (if slot-names-p
                              (member name slot-names)
                              (eq :instance
                                  (call-clostrophilia
                                   environment
                                   'clostrophilia:slot-definition-allocation
                                   slot)))
                          (call-function environment 'slot-boundp object name))
                  collect `(setf (slot-value ',object ',name)
                                 ',(call-function environment 'slot-value object
                                                  name)))
        ',object))))

(defun define-generic (environment name lambda-list &rest methods)
  "Define a generic function of Common Lisp. METHODS are lists of a specialized
lambda list and a function that takes ENVIRONMENT besides the arguments."
  (clostrum:fmakunbound *client* (run-time environment) name)
  (define-generic-function environment name lambda-list ())
  (loop for (specialized-lambda-list function) in methods
        do (multiple-value-bind (lambda-list function-lambda-list specializers)
               (method-parameters specialized-lambda-list)
             (declare (ignore function-lambda-list))
             (let ((function function))
               (ensure-method environment name lambda-list () specializers
                              (lambda (arguments next-methods)
                                (declare (ignore next-methods))
                                (apply function environment arguments)))))))

(defun define-generics (environment)
  (flet ((clostrophilia-function (name)
           "A function that calls the one of Clostrophilia with NAME."
           (lambda (environment &rest arguments)
             (apply #'call-clostrophilia environment name arguments)))
         (with-class (name)
           "A function that calls the one of ENVIRONMENT with NAME again, with a
class in place of its name."
           (lambda (environment class &rest arguments)
             (apply #'call-function environment name
                    (find-clos-class environment class) arguments)))
         (define (&rest arguments)
           (apply #'define-generic environment arguments)))
    ;; Clostrophilia calls these too, since programs specialize them.
    (loop for (name lambda-list function)
            in (list
                (list 'slot-unbound '(class object name)
                      (lambda (environment class object name)
                        (declare (ignore environment class))
                        (error 'unbound-slot :name name :instance object)))
                (list 'slot-missing '(class object name operation &optional value)
                      (lambda (environment class object name &rest arguments)
                        (declare (ignore environment class arguments))
                        (error "~S has no slot named ~S." object name)))
                (list 'no-applicable-method '(function &rest arguments)
                      (lambda (environment function &rest arguments)
                        (declare (ignore environment))
                        (error "~S has no applicable method for ~S."
                               function arguments))))
          do (define name lambda-list (list lambda-list function))
             (setf (environment-function name (clostrophilia environment))
                   (environment-function name environment)))
    (define 'class-name '(class)
      (list '((class class)) (clostrophilia-function 'clostrophilia:class-name)))
    (define '(setf class-name) '(name class)
      (list '(name (class class))
            (lambda (environment name class)
              (declare (ignore environment))
              (setf (slot-value class 'clostrophilia::%name) name))))
    (define 'method-qualifiers '(method)
      (list '((method method)) (clostrophilia-function 'clostrophilia:method-qualifiers)))
    (define 'compute-applicable-methods '(generic-function arguments)
      (list '((generic-function standard-generic-function) arguments)
            (clostrophilia-function 'compute-applicable-methods)))
    (define 'add-method '(generic-function method)
      (list '((generic-function standard-generic-function) (method method))
            #'add-clos-method))
    (define 'remove-method '(generic-function method)
      (list '((generic-function standard-generic-function) (method method))
            #'remove-clos-method))
    (define 'find-method '(generic-function qualifiers specializers
                           &optional errorp)
      (list '((generic-function standard-generic-function) qualifiers specializers
              &optional (errorp t))
            #'find-clos-method))
    (define 'allocate-instance '(class &rest initargs &key &allow-other-keys)
      (list '((class standard-class) &rest initargs) #'allocate-object)
      ;; Structures and conditions are Common Lisp's.
      (list '((class built-in-class) &rest initargs)
            (lambda (environment class &rest initargs)
              (declare (ignore environment))
              (apply #'allocate-instance (gethash class *type-expansions*)
                     initargs))))
    (define 'make-instance '(class &rest initargs &key &allow-other-keys)
      (list '((class standard-class) &rest initargs) #'make-object)
      (list '((class symbol) &rest initargs) (with-class 'make-instance)))
    (define 'make-instances-obsolete '(class)
      (list '((class standard-class)) #'make-obsolete)
      (list '((class symbol)) (with-class 'make-instances-obsolete)))
    (define 'reinitialize-instance '(instance &rest initargs
                                     &key &allow-other-keys)
      (list '((instance standard-object) &rest initargs)
            (lambda (environment instance &rest initargs)
              (check-initargs environment (instance-class instance) initargs
                              'reinitialize-instance 'shared-initialize)
              (apply #'call-function environment 'shared-initialize instance ()
                     initargs))))
    (define 'update-instance-for-redefined-class
        '(instance added-slots discarded-slots property-list
          &rest initargs &key &allow-other-keys)
      (list '((instance standard-object) added-slots discarded-slots property-list
              &rest initargs)
            (lambda (environment instance added-slots discarded-slots
                     property-list &rest initargs)
              (declare (ignore discarded-slots property-list))
              (check-initargs environment (instance-class instance) initargs
                              'update-instance-for-redefined-class
                              'shared-initialize)
              (apply #'call-function environment 'shared-initialize instance
                     added-slots initargs))))
    (define 'update-instance-for-different-class
        '(previous current &rest initargs &key &allow-other-keys)
      (list '((previous standard-object) (current standard-object) &rest initargs)
            (lambda (environment previous current &rest initargs)
              (check-initargs environment (instance-class current) initargs
                              'update-instance-for-different-class
                              'shared-initialize)
              (apply #'call-function environment 'shared-initialize current
                     (slots-only-in environment current previous) initargs))))
    (define 'change-class '(instance new-class &rest initargs
                            &key &allow-other-keys)
      (list '((instance standard-object) (new-class standard-class)
              &rest initargs)
            #'change-object-class)
      (list '(instance (new-class symbol) &rest initargs)
            (lambda (environment instance name &rest initargs)
              (apply #'call-function environment 'change-class instance
                     (find-clos-class environment name) initargs))))
    (define 'make-load-form '(object &optional environment)
      (list '(object &optional environment)
            (lambda (environment object &rest arguments)
              (declare (ignore environment arguments))
              (error "~S has no load form." object)))
      (list '((class class) &optional environment)
            (lambda (environment class &rest arguments)
              (declare (ignore arguments))
              `(find-class ',(call-function environment 'class-name class)))))))

(defun define-slot-functions (environment)
  (let ((clostrophilia (clostrophilia environment)))
    (labels ((exists-p (object name)
               (if (instance-p object)
                   (and (class-slot-named environment
                                          (class-of-object environment object)
                                          name)
                        t)
                   (slot-exists-p object name)))
             (slot-operator (name operation host-function result)
               "A function that calls the one of Clostrophilia with NAME, or
HOST-FUNCTION for a structure or a condition, and passes the value and the object
to RESULT."
               (lambda (object slot-name)
                 (let ((class (class-of-object environment object)))
                   (values
                    (funcall
                     result
                     ;; Clostrophilia takes what SLOT-MISSING returns for a slot.
                     (cond ((not (exists-p object slot-name))
                            (call-function environment 'slot-missing class object
                                           slot-name operation))
                           ((instance-p object)
                            (call-clostrophilia environment name class object
                                                slot-name))
                           (t
                            (funcall host-function object slot-name)))
                     object))))))
      (let ((slot-value (slot-operator 'clostrophilia::slot-value-using-only-class
                                       'slot-value #'slot-value
                                       (lambda (value object)
                                         (declare (ignore object))
                                         value))))
        (define-functions clostrophilia (list 'slot-value slot-value))
        (define-functions environment
          (list
           'slot-exists-p #'exists-p
           'slot-value slot-value
           '(setf slot-value)
           (lambda (value object name)
             (let ((class (class-of-object environment object)))
               (cond ((not (exists-p object name))
                      (call-function environment 'slot-missing class object name
                                     'setf value))
                     ((instance-p object)
                      (call-clostrophilia
                       environment
                       '(setf clostrophilia::slot-value-using-only-class)
                       value class object name))
                     (t
                      (setf (slot-value object name) value))))
             value)
           'slot-boundp
           (slot-operator 'clostrophilia::slot-boundp-using-only-class
                          'slot-boundp #'slot-boundp
                          (lambda (value object)
                            (declare (ignore object))
                            (if value t nil)))
           'slot-makunbound
           (slot-operator 'clostrophilia::slot-makunbound-using-only-class
                          'slot-makunbound #'slot-makunbound
                          (lambda (value object)
                            (declare (ignore value))
                            object))))))))

(defun make-clos (clostrophilia)
  "An environment in which DEFCLASS, DEFGENERIC and DEFMETHOD make instances of
the classes of CLOSTROPHILIA, which can only serve one."
  (let ((environment (fill-environment
                      (make-instance 'clos :clostrophilia clostrophilia))))
    (flet ((built-in-class-named (name)
             (built-in-class-for environment (find-class name)))
           (function-of (function)
             (lambda (&rest arguments) (apply function environment arguments))))
      (let ((default-discriminating-function
              (environment-function 'clostrophilia::default-discriminating-function
                                    clostrophilia)))
        (define-functions clostrophilia
          (list
           'clostrophilia::class-of+1 (function-of #'class-of-object)
           'clostrophilia::stamp+1 (function-of #'stamp)
           'clostrophilia::find-class-t (lambda () (built-in-class-named 't))
           'clostrophilia::ensure-generic-function+1
           (lambda (name &key lambda-list)
             (check-generic-function-name environment name)
             (ensure-function environment name lambda-list))
           'clostrophilia::default-discriminating-function
           (lambda (generic-function arguments profile)
             (check-argument-count environment generic-function arguments)
             (funcall default-discriminating-function generic-function arguments
                      profile)))))
      (make-method clostrophilia
                   (environment-function 'clostrophilia::compute-effective-method
                                         clostrophilia)
                   '(generic-function method-combination methods) '(:around)
                   (list (environment-class 'standard-generic-function
                                            clostrophilia)
                         (find-class 't) (find-class 't))
                   (lambda (arguments next-methods)
                     (add-keyword-check
                      environment (first arguments) (third arguments)
                      (call-next clostrophilia arguments () next-methods))))
      (evaluate `(setq clostrophilia::*class-t+1* ',(built-in-class-named 't)
                       ;; For a class that is changed from one that was only
                       ;; referred to
                       clostrophilia::*existing-superclasses* ())
                clostrophilia)
      (define-functions environment
        (list
         'class-of (function-of #'class-of-object)
         'find-class (lambda (name &optional (errorp t) lexical-environment)
                       (declare (ignore lexical-environment))
                       (find-clos-class environment name errorp))
         '(setf find-class)
         (lambda (class name &optional errorp lexical-environment)
           (declare (ignore errorp lexical-environment))
           (define-clos-class environment name class)
           class)
         'subtypep (make-subtypep environment)
         'clostrophilia::ensure-method-combination-template
         (environment-function 'clostrophilia::ensure-method-combination-template
                               clostrophilia)
         'ensure-generic-function (function-of #'ensure-clos-function)
         'make-load-form-saving-slots
         (lambda (object &rest arguments)
           (if (instance-p object)
               (apply #'object-loading-form environment object arguments)
               (apply #'make-load-form-saving-slots object arguments)))
         'clostrophilia::shared-initialize-aux-1
         (lambda (instance class slot-names &rest initargs)
           (check-initarg-list initargs)
           (apply #'call-clostrophilia environment
                  'clostrophilia::shared-initialize-aux instance class slot-names
                  initargs))))
      (setf (clostrum:macro-function *client* (run-time environment)
                                     'define-method-combination)
            (clostrum:macro-function *client* (run-time clostrophilia)
                                     'define-method-combination))
      ;; The classes of the metaobjects, which are Clostrophilia's
      (dolist (name '(class built-in-class standard-class generic-function
                      standard-generic-function method standard-method
                      method-combination))
        (define-clos-class environment name
          (environment-class name clostrophilia)))
      (define-clos-class environment 'standard-object
        (make-metaobject environment 'standard-class
                         :name 'standard-object
                         :direct-superclasses (list (built-in-class-named 't))))
      (evaluate `(setq clostrophilia::*standard-object*
                       ',(environment-class 'standard-object environment))
                clostrophilia)
      (define-slot-functions environment)
      (define-generics environment)
      (dolist (name '(shared-initialize initialize-instance))
        (clostrum:fmakunbound *client* (run-time environment) name)
        (load-source (merge-pathnames
                      (format nil "Standard-object-initialization/~(~A~).lisp"
                              name)
                      *source-directory*)
                     environment)
        (setf (system-methods environment)
              (append (call-clostrophilia
                       environment 'clostrophilia::generic-function-methods
                       (environment-function name environment))
                      (system-methods environment)))))
    environment))
