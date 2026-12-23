;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 8, Structures.

(IN-PACKAGE "EMACS-CL")

(defvar *initial-classes* nil)

;;; Redefined later.
(defun ENSURE-CLASS (name &rest keys)
  (unless (memq (kw METACLASS) keys)
    (setq keys (list* (kw METACLASS) 'STANDARD-CLASS keys)))
  (push (cons name keys) *initial-classes*)
  (ensure-type
   name
   (byte-compile `(lambda (obj env)
		    (structure-instance-p obj ',name)))))

;;; A hash table keyed on a structure name.  The data is a list of the
;;; name of the included structure, a list of slot descriptions in the
;;; form `(,name ,initval ,type ,read-only), and, for structures defined
;;; by Common Lisp code, the :TYPE option, the size, a list of the
;;; positions and names of name slots, and a list of the accessors.
(defvar *structure-info* (make-hash-table))

(defun register-structure (name include slots &rest layout)
  (puthash name (list* include slots layout) *structure-info*))

(defun struct-subtypep (type1 type2)
  (while (not (or (null type1) (eq type1 type2)))
    (setq type1 (car (gethash type1 *structure-info*))))
  (if type1 T nil))

(defun structurep (object)
  (and (vectorp object)
       (> (length object) 0)
       (gethash (aref object 0) *structure-info*)))

(defun struct-slots (struct)
  (second (gethash struct *structure-info*)))

(defun slot-name (slot)
  (first slot))

(defun slot-initval (slot)
  (second slot))

(defun slot-type (slot)
  (third slot))

(defun slot-read-only-p (slot)
  (fourth slot))

(defun canonicalize-slot (slot)
  (cond
    ((atom slot)
     (list slot unbound t nil))
    ((= (length slot) 1)
     (list (first slot) unbound t nil))
    (t
     (list (first slot) (second slot)
	   (getf (cddr slot) (kw TYPE) T)
	   (getf (cddr slot) (kw READ-ONLY))))))

(defun param-with-default (param slots)
  (cond
    ((consp param)
     (if (> (length param) 1)
	 param
	 (param-with-default (first param) slots)))
    ((let ((slot (find param slots :key #'slot-name)))
       (when slot
	 (list param (slot-initval slot)))))
    (t
     param)))

(defun lambda-list-with-defaults (lambda-list slots)
  (let ((required t))
    (mapcar
     (lambda (param)
       (cond
	 ;; A lambda list keyword is passed
	 ;; through unchanged.
	 ((member param LAMBDA-LIST-KEYWORDS)
	  (setq required nil)
	  param)
	 ;; A required argument is passed
	 ;; through unchanged.
	 (required
	  param)
	 ;; If a non-required argument
	 ;; doesn't have a default value,
	 ;; supply the default value of the
	 ;; slot.
	 (t
	  (param-with-default param slots))))
     lambda-list)))

(defun emacs-lambda-list (lambda-list)
  (mapcar
   (lambda (parameter)
     (cond
       ((eq parameter '&KEY) '&key)
       ((eq parameter '&OPTIONAL) '&optional)
       ((eq parameter '&REST) '&rest)
       ((eq parameter '&BODY) '&body)
       ((eq parameter '&AUX) '&aux)
       ((eq parameter '&ALLOW-OTHER-KEYS) '&allow-other-keys)
       (t parameter)))
   lambda-list))

(defun emacs-keyword-arguments (arguments)
  (let (result)
    (while arguments
      (let ((key (pop arguments)))
	(unless arguments
	  (error "Missing value for keyword %s" key))
	(push (intern (concat ":" (symbol-name key))) result)
	(push (pop arguments) result)))
    (nreverse result)))

(defun native-constructor-definition (constructor body)
  (let ((name (first constructor))
	(lambda-list (second constructor)))
    (if (eq (first lambda-list) '&KEY)
	(let ((native-name (make-symbol (concat "--" (symbol-name name) "--"))))
	  `(progn
	     (cl-defun ,native-name ,(emacs-lambda-list lambda-list) ,body)
	     (defun ,name (&rest arguments)
	       (apply #',native-name (emacs-keyword-arguments arguments)))))
      `(cl-defun ,name ,(emacs-lambda-list lambda-list) ,body))))

(defun slot-name-or-initval (slot constructor)
  (let ((name (slot-name slot))
	(initval (slot-initval slot))
	(lambda-list (second constructor)))
    (if ;(member name lambda-list)
        (some (lambda (parm)
		(or (eq name parm)
		    (and (consp parm) (eq name (car parm)))))
	      lambda-list)
	name
	initval)))


;;; The defstruct macro proper.
(defmacro DEFSTRUCT (name &rest slots)
  (multiple-value-bind (name options) (if (consp name)
					  (values (first name) (rest name))
					  (values name nil))
    (let ((conc-name		(strcat name "-"))
	  (constructors		nil)
	  (no-constructor	nil)
	  (copier		(symcat "COPY-" name))
	  (include		nil)
	  (initial-offset	nil)
	  (named		nil)
	  (predicate		nil)
	  (print-object		nil)
	  (print-function	nil)
	  (type			nil)
	  (struct-size		nil)
	  (unbound		nil))

      ;; Process structure options.
      (dolist (option options)
	(multiple-value-bind (name args) (if (atom option)
					     (values option nil)
					     (values (first option)
						     (rest option)))
	  (ecase name
	    (:conc-name		(setq conc-name (STRING (or (first args) ""))))
	    (:constructor	(ecase (length args)
				  (0)
				  (1	(if (null (first args))
					    (setq no-constructor t)
					    (push (first args)
						  constructors)))
				  (2	(push args constructors))))
	    (:copier		(setq copier (first args)))
	    (:include		(setq include args))
	    (:initial-offset	(setq initial-offset (first args)))
	    (:named		(setq named t))
	    (:predicate		(setq predicate (first args)))
	    (:print-object	(setq print-object (first args)))
	    (:print-function	(setq print-function (first args)))
	    (:type		(setq type (first args))))))

      ;; Provide a default constructor if appropriate.
      (when (and (null constructors) (not no-constructor))
	(setq constructors (list (symcat "MAKE-" name))))

      ;; Calculate the effective slot list.
      (setq slots (mapcar #'canonicalize-slot slots))
      (when include
	(let ((included-slots (struct-slots (first include))))
	  (dolist (slot (rest include))
	    (setq slot (canonicalize-slot slot))
	    (setq included-slots
		  (nsubstitute
		   slot
		   (find (slot-name slot) included-slots :key #'slot-name)
		   included-slots)))
	  (setq slots (append included-slots slots))))

      ;; Calculate initial-offset and structure size.
      (when (and initial-offset (not type))
	(error ":initial-offset used without :type"))
      (unless initial-offset
	(setq initial-offset 0))
      (setq struct-size (+ initial-offset (length slots)))
      (unless (and type (not named))
	(incf struct-size))

      ;; Provide a default predicate if appropriate.
      (when (and type (not named) predicate)
	(error "error"))
      (unless predicate
	(setq predicate (symcat name "-P")))

      ;; Generate or process the lambda lists of the constructors.
      (setq constructors
	    (mapcar (lambda (constructor)
		      (if (atom constructor)
			  `(,constructor
			    ,(lambda-list-with-defaults
			      `(&KEY ,@(mapcar #'slot-name slots)) slots))
			  `(,(first constructor)
			    ,(lambda-list-with-defaults
			      (second constructor) slots))))
		    constructors))

      ;; Macro expansion.
      `(eval-when (:load-toplevel :execute)

	;; Constructors.
	,@(mapcar
	    (lambda (constructor)
	      (native-constructor-definition
	       constructor
	       (ecase type
		    ((nil)
		     `(let ((object (make-vector ,struct-size ',name)))
		        ,@(let ((index initial-offset))
			    (mapcar (lambda (slot)
				      `(aset object ,(incf index)
					     ,(slot-name-or-initval
					       slot constructor)))
				    slots))
		        object))
		    (vector
		     `(let ((object (MAKE-ARRAY ,struct-size)))
		        ,@(let ((index (1- initial-offset)))
			    `(,@(when named
				  `((setf (AREF object ,(incf index)) ',name)))
			      ,@(mapcar (lambda (slot)
					  `(setf (AREF object ,(incf index))
					         ,(slot-name-or-initval
						   slot constructor)))
					slots)))
		        object))
		    (list
		     `(list ,@(make-list initial-offset nil)
		            ,@(when named (list (list 'quote name)))
			    ,@(mapcar (lambda (slot)
					(slot-name-or-initval
					 slot constructor))
				      slots))))))
	    constructors)

	;; Copier.
	,@(when copier
	   `((defun ,copier (object)
	       (copy-sequence object))))

	;; Predicate.
	,@(when predicate
	    (multiple-value-bind (type-predicate get-type)
		(ecase type
		  ((nil)      (values 'vectorp '(aref object 0)))
		  (vector     (values 'VECTORP `(AREF object ,initial-offset)))
		  (list	      (values 'listp   `(nth ,initial-offset object))))
	      `((defun ,predicate (object)
		  (and (,type-predicate object)
		       (struct-subtypep ,get-type ',name)
		       T)))))

	;; Remember information about the slots.
	(register-structure ',name ',(first include) ',slots)

	;; Define a new class (and type).
	,@(unless type
	   `((ENSURE-CLASS
	       ',name
	       (keyword "METACLASS") 'STRUCTURE-CLASS
	       (keyword "DIRECT-SUPERCLASSES")
	       '(,(if include (first include) 'STRUCTURE-OBJECT)))))

	;; Accessors.
	,@(let ((index initial-offset))
	    (when (or named (not type))
	      (incf index))
	    (mappend
	     (lambda (slot)
	       (multiple-value-bind (getter setter)
		   (ecase type
		     ((nil)
		      (values `(aref object ,index)
			      `(list 'aset object ,index new)))
		     (vector
		      (values `(AREF object ,index)
			      `(list 'setf (list 'AREF object ,index) new)))
		     (list
		      (values `(nth ,index object)
			      `(list 'setf (list 'nth ,index object) new))))
		 (incf index)
		 (let ((name (symcat conc-name (slot-name slot))))
		   `((defun ,name (object) ,getter)
		     ,@(unless (slot-read-only-p slot)
		         `((defsetf ,name (object) (new) ,setter)
		           (DEFSETF ,name (object) (new) ,setter)))))))
	       slots))

	;; Finally, return structure name.
	',name))))

;;; The CL macro.  Slot descriptions are (name initform type read-only).

(defun parse-structure-slot (slot)
  (let ((slot (ensure-list slot)))
    (list (first slot) (second slot)
	  (getf (cddr slot) (kw TYPE) T)
	  (getf (cddr slot) (kw READ-ONLY)))))

(defun include-structure-slots (include)
  "The slots inherited according to an :INCLUDE option."
  (cl-destructuring-bind (name &rest overrides) include
    (unless (gethash name *structure-info*)
      (ERROR "~S isn't a structure to include." name))
    (mapcar
     (lambda (slot)
       (let ((override (cl-find (first slot) overrides
				:key #'first-or-identity
				:test (lambda (x y)
					(equal (SYMBOL-NAME x) (SYMBOL-NAME y))))))
	 (if override
	     (cl-destructuring-bind (name &optional initform &rest options)
		 (ensure-list override)
	       (list name initform
		     (getf options (kw TYPE) (slot-type slot))
		     (or (slot-read-only-p slot)
			 (getf options (kw READ-ONLY)))
		     (nth 4 slot)))
	   slot)))
     (struct-slots name))))

(defun structure-instance-p (object name)
  (and (structurep object)
       (struct-subtypep (aref object 0) name)))

(defun structure-slot-index (object name)
  "The index of the slot called NAME, if OBJECT is a structure that has one."
  (and (structurep object)
       (let ((slots (struct-slots (aref object 0)))
	     (index 1))
	 (while (and slots (not (eq (slot-name (car slots)) name)))
	   (setq slots (cdr slots)
		 index (1+ index)))
	 (and slots index))))

(defun allocate-structure (name)
  (let ((object (make-vector (1+ (length (struct-slots name))) nil)))
    (aset object 0 name)
    object))

(defun structure-ref (object index name)
  "Read a slot, if OBJECT is a structure of type NAME."
  (if (structure-instance-p object name)
      (aref object index)
    (type-error object name)))

(defun structure-set (object index name value)
  (if (structure-instance-p object name)
      (aset object index value)
    (type-error object name)))

(defun typed-structure-p (object index name)
  "Whether OBJECT is a list or vector with NAME at INDEX."
  (cond
    ((consp object)
     (while (and (> index 0) (consp object))
       (setq object (cdr object)
	     index (1- index)))
     (if (and (consp object) (eq (car object) name)) T nil))
    ((and (VECTORP object) (> (LENGTH object) index)
	  (eq (AREF object index) name))
     T)))

(defun define-structure-accessor (accessor index name)
  "Have the compiler make calls of ACCESSOR inline."
  (puthash accessor `(,index (QUOTE ,name)) *structure-accessors*))

(defun define-structure-setter (accessor index name type)
  (puthash accessor
	   (apply-partially #'structure-setf-expansion index name type)
	   *setf-expanders*))

(defun structure-setf-expansion (index name type form env)
  (with-gensyms (object value)
    (cl:values (list object)
	       (list (second form))
	       (list value)
	       (cond
		 ((null type)
		  `(structure-set ,object ,index (QUOTE ,name) ,value))
		 ((eq type 'LIST)
		  `(SETF (NTH ,index ,object) ,value))
		 (t
		  `(SETF (AREF ,object ,index) ,value)))
	       `(,(first form) ,object))))

(defun structure-constructor (constructor slots type size names struct)
  "The definition for a :CONSTRUCTOR option.  NAMES has the index of each
name in the representation."
  (cl-destructuring-bind (name &optional (lambda-list nil boa-p)) constructor
    (let ((initialized nil)
	  (contents (make-list size nil)))
      (cond
	(boa-p
	 (setq initialized
	       (mapcar (lambda (var) (cons var var))
		       (lambda-list-variables lambda-list)))
	 (setq lambda-list
	       (structure-lambda-list-with-initforms lambda-list slots)))
	(t
	 ;; Initforms shouldn't see the parameters.
	 (setq initialized (mapcar (lambda (slot)
				     (cons (slot-name slot) (gensym)))
				   slots)
	       lambda-list
	       `(&KEY ,@(mapcar
			 (lambda (slot)
			   `((,(keyword (SYMBOL-NAME (slot-name slot)))
			      ,(cdr (assq (slot-name slot) initialized)))
			     ,(slot-initval slot)))
			 slots)))))
      (cl-loop for (index . name) in names
	       do (setf (nth index contents) `(QUOTE ,name)))
      (dolist (slot slots)
	(setf (nth (nth 4 slot) contents)
	      (let ((var (assq (slot-name slot) initialized)))
		(if var (cdr var) (slot-initval slot)))))
      `(DEFUN ,name ,lambda-list
	 ,(cond
	    ((null type)
	     `(vector (QUOTE ,struct) ,@(cdr contents)))
	    ((eq type 'LIST)
	     `(LIST ,@contents))
	    ((member type '(VECTOR (VECTOR) (VECTOR T) (VECTOR *)))
	     `(VECTOR ,@contents))
	    (t
	     (with-gensyms (object)
	       (let ((index -1))
		 `(LET ((,object (MAKE-ARRAY ,size
					     ,(kw ELEMENT-TYPE)
					     (QUOTE ,(second type)))))
		    ,@(cl-loop
		       for form in contents
		       do (cl-incf index)
		       when (or (assq index names)
				(cl-find index slots :key #'cl-fifth))
		       collect `(SETF (AREF ,object ,index) ,form))
		    ,object)))))))))

(defun structure-lambda-list-with-initforms (lambda-list slots)
  "Give optional parameters without a default the initform of their slot."
  (let ((kind :required))
    (mapcar
     (lambda (param)
       (cond
	 ((memq param LAMBDA-LIST-KEYWORDS)
	  (setq kind param))
	 ((or (not (memq kind '(&OPTIONAL &KEY)))
	      (cdr-safe param))
	  param)
	 (t
	  (let* ((var (first-or-identity param))
		 (slot (assq (if (consp var) (second var) var) slots)))
	    `(,var ,(slot-initval slot))))))
     lambda-list)))

(cl:defmacro DEFSTRUCT (name &rest slots)
  (cl-destructuring-bind (name &rest options) (ensure-list name)
    (let ((conc-name (concat (SYMBOL-NAME name) "-"))
	  (constructors nil)
	  (copier (cl:symcat "COPY-" name))
	  (predicate (cl:symcat "" name "-P"))
	  (predicate-p nil)
	  include initial-offset named printer type
	  (size 0) (names nil) (accessors nil)
	  (documentation (when (STRINGP (first slots)) (pop slots))))

      (dolist (option options)
	(cl-destructuring-bind (key &rest args) (ensure-list option)
	  (cond
	    ((eq key (kw CONC-NAME))
	     (setq conc-name (when (first args) (STRING (first args)))))
	    ((eq key (kw CONSTRUCTOR))
	     (push args constructors))
	    ((eq key (kw COPIER))
	     (when args
	       (setq copier (first args))))
	    ((eq key (kw INCLUDE))
	     (setq include args))
	    ((eq key (kw INITIAL-OFFSET))
	     (setq initial-offset (first args)))
	    ((eq key (kw NAMED))
	     (setq named t))
	    ((eq key (kw PREDICATE))
	     (when args
	       (setq predicate (first args)
		     predicate-p t)))
	    ((or (eq key (kw PRINT-OBJECT)) (eq key (kw PRINT-FUNCTION)))
	     (setq printer option))
	    ((eq key (kw TYPE))
	     (setq type (first args)))
	    (t
	     (ERROR "Unknown DEFSTRUCT option: ~S" key)))))

      (cond
	((null type)
	 (when initial-offset
	   (ERROR ":INITIAL-OFFSET requires :TYPE."))
	 (setq size 1))
	((not (SUBTYPEP type '(OR LIST VECTOR)))
	 (ERROR "Invalid DEFSTRUCT option :TYPE ~S." type))
	((not named)
	 (when (and predicate-p predicate)
	   (ERROR ":PREDICATE requires a named structure."))
	 (setq predicate nil))
	((and (consp type) (not (memq (second type) '(nil T *)))
	      (not (TYPEP name (second type))))
	 (ERROR "A :NAMED structure can't have the type ~S." type)))

      ;; Each slot description gets the index of the slot.
      (setq slots (mapcar #'parse-structure-slot slots))
      (when include
	(cl-destructuring-bind (&optional included-type included-size
					  included-names included-accessors)
	    (cddr (gethash (first include) *structure-info*))
	  (setq accessors included-accessors)
	  (when included-type
	    (setq size included-size
		  names included-names))
	  (setq slots (append (include-structure-slots include) slots))))
      (when initial-offset
	(cl-incf size initial-offset))
      (when (and type named)
	(push (cons size name) names)
	(cl-incf size))
      (setq slots
	    (mapcar (lambda (slot)
		      (append (cl-subseq slot 0 4)
			      (list (if (and type (nth 4 slot))
					(nth 4 slot)
				      (prog1 size (cl-incf size))))))
		    slots))
      (let* ((inherited accessors)
	     (new (cl-loop
		   for slot in slots
		   for accessor = (if conc-name
				      (cl:symcat conc-name
						 (SYMBOL-NAME (slot-name slot)))
				    (slot-name slot))
		   ;; It may be the included structure's.
		   unless (memq accessor inherited)
		   collect (cons accessor slot))))
	(setq accessors (append (mapcar #'car new) inherited))

      `(PROGN
	(EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
	  (register-structure (QUOTE ,name)
			      (QUOTE ,(cond
					(include (first include))
					((null type) 'STRUCTURE-OBJECT)))
			      (QUOTE ,slots) (QUOTE ,type) ,size (QUOTE ,names)
			      (QUOTE ,accessors))
	  ,@(unless type
	      `((ENSURE-CLASS
		 (QUOTE ,name)
		 ,(kw METACLASS) (QUOTE STRUCTURE-CLASS)
		 ,(kw DIRECT-SUPERCLASSES)
		 (QUOTE (,(if include (first include) 'STRUCTURE-OBJECT)))))))

	;; Constructors.
	,@(cl-loop
	   for args in (or constructors '(nil))
	   unless (and args (null (first args)))
	   collect (structure-constructor
		    (or args (list (cl:symcat "MAKE-" name)))
		    slots type size names name))

	;; Copier.
	,@(when copier
	   `((DEFUN ,copier (object)
	       ,(if type
		    '(COPY-SEQ object)
		    `(IF (structure-instance-p object (QUOTE ,name))
			 (copy-sequence object)
			 (type-error object (QUOTE ,name)))))))

	;; Predicate.
	,@(when predicate
	    `((DEFUN ,predicate (object)
		,(if type
		     `(typed-structure-p object ,(car (first names))
					 (QUOTE ,name))
		     `(structure-instance-p object (QUOTE ,name))))))

	;; Accessors.
	,@(mappend
	   (lambda (definition)
	     (cl-destructuring-bind (accessor . slot) definition
	       (let ((index (nth 4 slot)))
		 `((DEFUN ,accessor (object)
		     ,(cond
			((null type)
			 `(IF (AND (vectorp object)
				   (EQ (aref object 0) (QUOTE ,name)))
			      (aref object ,index)
			      (structure-ref object ,index (QUOTE ,name))))
			((eq type 'LIST)
			 `(NTH ,index object))
			(t
			 `(AREF object ,index))))
		   ,@(unless type
		       `((EVAL-WHEN (,(kw COMPILE-TOPLEVEL)
				     ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
			   (define-structure-accessor
			    (QUOTE ,accessor) ,index (QUOTE ,name)))))
		   ,@(unless (slot-read-only-p slot)
		       `((EVAL-WHEN (,(kw COMPILE-TOPLEVEL)
				     ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
			   (define-structure-setter
			    (QUOTE ,accessor) ,index (QUOTE ,name)
			    (QUOTE ,type)))))))))
	   new)

	,@(when printer
	    (with-gensyms (object stream)
	      `((DEFMETHOD PRINT-OBJECT ((,object ,name) ,stream)
		  ,(cond
		     ((null (cdr-safe printer))
		      `(CALL-NEXT-METHOD))
		     (t
		      `(FUNCALL (FUNCTION ,(second printer)) ,object ,stream
				,@(when (eq (first printer) (kw PRINT-FUNCTION))
				    '(0)))))))))
	,@(when documentation
	    `((set-documentation (QUOTE ,name) (QUOTE STRUCTURE)
				 ,documentation)))
	(QUOTE ,name))))))

(defun COPY-STRUCTURE (object)
  (copy-sequence object))
