;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 4, Types and Classes.

(IN-PACKAGE "EMACS-CL")

;;; TODO: GENERIC-FUNCTION
;;; TODO: STANDARD-GENERIC-FUNCTION
;;; TODO: CLASS
;;; TODO: BUILT-IN-CLASS
;;; TODO: STRUCTURE-CLASS
;;; TODO: STANDARD-CLASS
;;; TODO: METHOD
;;; TODO: STANDARD-METHOD
;;; TODO: STRUCTURE-OBJECT
;;; TODO: STANDARD-OBJECT
;;; TODO: METHOD-COMBINATION

(unless (fboundp 'puthash)
  (defun puthash (key value table)
    (setf (gethash key table) value)))

(defun COERCE (object type)
  (cond
    ((or (eq type 'T) (TYPEP object type))
     object)
    ((null type)
     (ERROR 'SIMPLE-TYPE-ERROR
	    (kw FORMAT-CONTROL) "~S can't be coerced to type ~S."
	    (kw FORMAT-ARGUMENTS) (list object type)))
    ;; Handle the common types before those that need SUBTYPEP, which is slow.
    ((and (memq type '(FLOAT SHORT-FLOAT SINGLE-FLOAT DOUBLE-FLOAT LONG-FLOAT))
	  (REALP object))
     (FLOAT object))
    ((eq type 'CHARACTER)
     (CHARACTER object))
    ((or (eq type 'COMPLEX) (equal type (list 'COMPLEX star)))
     (cond
       ((RATIONALP object)	object)
       ((FLOATP object)		(COMPLEX object 0.0))
       (t			(type-error object 'NUMBER))))
    ((and (consp type) (eq (car type) 'COMPLEX) (NUMBERP object))
     (let ((part-type (second type)))
       (COMPLEX (COERCE (REALPART object) part-type)
                (COERCE (IMAGPART object) part-type))))
    ((or (memq type '(LIST VECTOR SIMPLE-VECTOR STRING SIMPLE-STRING
		      BIT-VECTOR SIMPLE-BIT-VECTOR))
	 (cl:values (SUBTYPEP type 'SEQUENCE)))
     ;; There's no telling which of several sequence types to make.
     (when (and (consp type) (eq (first type) 'OR))
       (type-error object type))
     (let ((sequence (MAP type #'IDENTITY object)))
       ;; The type may have a length.
       (unless (or (memq type '(LIST VECTOR STRING)) (TYPEP sequence type))
	 (type-error object type))
       sequence))
    ((cl:values (SUBTYPEP type 'FLOAT))
     (FLOAT object))
    ((eq type 'FUNCTION)
     (if (lambda-expr-p object)
	 (cl:values (COMPILE nil object))
	 (FDEFINITION object)))
    (t
     (ERROR 'SIMPLE-TYPE-ERROR
	    (kw FORMAT-CONTROL) "~S can't be coerced to type ~S."
	    (kw FORMAT-ARGUMENTS) (list object type)))))

(defvar *deftype-expanders* (make-hash-table))

(defmacro* cl:deftype (name lambda-list &body body)
  `(progn
     (puthash ',name
	      ,(make-macro-el-function name lambda-list body)
	      *deftype-expanders*)
     ',name))

(defun deftype-lambda-list (lambda-list)
  "Make * the default of the optional and keyword parameters."
  (let ((kind nil))
    (mapcar (lambda (param)
	      (cond
		((memq param LAMBDA-LIST-KEYWORDS)
		 (setq kind param))
		((and (memq kind '(&OPTIONAL &KEY))
		      (or (atom param) (null (cdr param))))
		 (list (if (consp param) (car param) param)
		       (list 'QUOTE star)))
		(t
		 param)))
	    lambda-list)))

(cl:defmacro DEFTYPE (name lambda-list &body body)
  `(EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
     (puthash (QUOTE ,name)
	      (FUNCTION ,(make-macro-function
			  name (deftype-lambda-list lambda-list) body))
	      *deftype-expanders*)
     (QUOTE ,name)))

;;; closette is loaded at the very end of load-cl.el, long after this file.
;;; Its private helpers (STD-INSTANCE-P, SUBCLASSP, ...) are symbols in the
;;; CLOSETTE package, which emacs-cl represents as uninterned Elisp symbols,
;;; so they have to be looked up by name; and its functions are interpreted
;;; CL closures, so they must be invoked through emacs-cl's own APPLY.
(defvar *clos-symbols* (make-hash-table :test #'equal))

(defun clos-symbol (name)
  "Closette's symbol NAME, once it is bound or fbound."
  (or (gethash name *clos-symbols*)
      (let* ((package (and (fboundp 'FIND-PACKAGE) (FIND-PACKAGE "CLOSETTE")))
	     (symbol (and package (cl:values (FIND-SYMBOL name package)))))
	(when (and symbol (or (fboundp symbol) (boundp symbol)))
	  (puthash name symbol *clos-symbols*)))))

(defun clos-function (name)
  (let ((symbol (clos-symbol name)))
    (and symbol (fboundp symbol) (symbol-function symbol))))

(defun clos-call (name &rest args)
  (APPLY (clos-function name) args))

;;; The representation of CLOS instances, which closette defines with
;;; DEFSTRUCT: a vector of the tag, the class, a vector of slots, and a
;;; layout, whose cdr maps slot names to indices in the vector of slots.
(defvar *std-instance-tag* nil
  "The tag closette's DEFSTRUCT puts in slot 0 of every CLOS instance.")

(defvar *precedence-list-name* nil
  "The name of the slot with the precedence list of a class.")

(defvar clos-classes (make-hash-table :test 'eq)
  "The classes by name.")

(defsubst clos-raw-instance-p (object)
  (and (vectorp object) (> (length object) 0) *std-instance-tag*
       (eq (aref object 0) *std-instance-tag*)))

(defsubst clos-find-class (name)
  "The closette class named NAME, or nil."
  (gethash name clos-classes))

(defsubst clos-precedence-list (class)
  "The precedence list of CLASS, or nil if it isn't finalized."
  (aref (aref class 2) (gethash *precedence-list-name* (cdr (aref class 3)))))

(defun clos-subclassp (class1 class2)
  (memq class2 (clos-precedence-list class1)))

(defun classp (x)
  (and (clos-raw-instance-p x)
       (clos-subclassp (aref x 1) (clos-find-class 'CLASS))
       t))

(defun generic-function-object-p (fn)
  "Whether FN is a generic function."
  (let ((instance (clos-funcallable-object fn)))
    (and instance
	 (clos-subclassp (aref instance 1) (clos-find-class 'GENERIC-FUNCTION))
	 t)))

(defun check-generic-function-keywords (args keywords)
  "Check the names of the keyword arguments ARGS of a generic function.
KEYWORDS has those accepted, or is T if any are."
  (let ((unknown nil)
	(allowed 'unset))
    (while args
      (let ((key (car args)))
	(unless (and (symbolp key) (consp (cdr args)))
	  (ERROR 'PROGRAM-ERROR))
	(cond
	  ((eq key (kw ALLOW-OTHER-KEYS))
	   (when (eq allowed 'unset)
	     (setq allowed (cadr args))))
	  ((or (eq keywords 'T) (memq key keywords)))
	  (t
	   (setq unknown t))))
      (setq args (cddr args)))
    (when (and unknown (memq allowed '(unset nil)))
      (ERROR 'PROGRAM-ERROR))))

(defvar clos-funcallable-objects (make-hash-table :test 'eq :weakness 'key))

(defun clos-funcallable-object (function)
  (car (gethash function clos-funcallable-objects)))

(defun built-in-class-name (object)
  "The name of the class of OBJECT, which isn't a CLOS instance, or nil."
  (cond
    ((null object) 'NULL)
    ((symbolp object) 'SYMBOL)
    ((consp object) 'CONS)
    ((integerp object) 'INTEGER)
    ((floatp object) 'FLOAT)
    ((stringp object) 'STRING)
    ((hash-table-p object) 'HASH-TABLE)
    ((and (vectorp object) (> (length object) 0))
     (let ((tag (aref object 0)))
       (case tag
	 ((SIMPLE-VECTOR VECTOR) 'VECTOR)
	 ((bit-array char-array nil-array) 'ARRAY)
	 (nil-vector 'STRING)
	 (INTERPRETED-FUNCTION 'FUNCTION)
	 (t tag))))
    ((bit-vector-p object) 'BIT-VECTOR)
    ((functionp object) 'FUNCTION)))

(defun clos-instance-p (object)
  (clos-raw-instance-p (or (clos-funcallable-object object) object)))

(defun clos-instance-of-type-p (object type)
  "Whether OBJECT is a CLOS instance of the closette class named TYPE.
Lets e.g. a DEFINE-CONDITION subclass of ERROR satisfy (TYPEP x 'ERROR)
although ERROR's own TYPEP predicate only knows the built-in conditions."
  (and (clos-instance-p object)
       (let ((class (clos-find-class type)))
	 (and class (clos-typep object class)))))

(defun clos-typep (object class)
  (let ((instance (or (clos-funcallable-object object) object)))
    (and (clos-subclassp (if (clos-raw-instance-p instance)
			     (aref instance 1)
			   (clos-call "CLASS-OF" object))
			 class)
	 'T)))

(defun clos-proper-name (class)
  "The name by which CLASS can be found, or nil."
  (let ((name (clos-call "CLASS-NAME" class)))
    (and name (symbolp name) (eq (clos-find-class name) class) name)))

(defun expand-type (orig-type env)
  (if (classp orig-type)
      (let ((name (clos-proper-name orig-type)))
	(if name (expand-type name env) orig-type))
      (let* ((type (ensure-list orig-type))
	     (fn (gethash (first type) *deftype-expanders*)))
	(if fn
	    (expand-type (FUNCALL fn type env) env)
	    orig-type))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(cl:deftype ATOM ()
  '(NOT CONS))

(cl:deftype BASE-CHAR ()
  'CHARACTER)

(cl:deftype BASE-STRING (&optional n)
  (unless n (setq n star))
  `(ARRAY CHARACTER (,n)))

(cl:deftype BIGNUM ()
  '(AND INTEGER (NOT FIXNUM)))

(cl:deftype BIT ()
  '(INTEGER 0 1))

(cl:deftype BIT-VECTOR (&optional n)
  (unless n (setq n star))
  `(ARRAY BIT (,n)))

(cl:deftype BOOLEAN ()
  '(MEMBER nil T))

(cl:deftype DOUBLE-FLOAT (&optional m n)
  (unless m (setq m star))
  (unless n (setq n star))
  `(SINGLE-FLOAT ,m ,n))

(cl:deftype EXTENDED-CHAR ()
  '(AND CHARACTER (NOT BASE-CHAR)))

(cl:deftype FIXNUM ()
  (eval-when-compile `(INTEGER ,most-negative-fixnum ,most-positive-fixnum)))

(cl:deftype FLOAT (&optional m n)
  (unless m (setq m star))
  (unless n (setq n star))
  `(SINGLE-FLOAT ,m ,n))

(cl:deftype LIST ()
  '(OR NULL CONS))

(cl:deftype LONG-FLOAT (&optional m n)
  (unless m (setq m star))
  (unless n (setq n star))
  `(SINGLE-FLOAT ,m ,n))

(cl:deftype MEMBER (&rest objects)
  `(OR ,@(mapcar (curry #'list 'EQL) objects)))

(cl:deftype MOD (n)
  `(INTEGER 0 ,(binary+ n -1)))

(cl:deftype NULL ()
  '(EQL nil))

(cl:deftype NUMBER ()
  '(OR REAL COMPLEX))

(cl:deftype RATIO ()
  '(AND RATIONAL (NOT INTEGER)))

(cl:deftype REAL (&optional m n)
  (unless m (setq m star))
  (unless n (setq n star))
  `(OR (RATIONAL ,m ,n) (SINGLE-FLOAT ,m ,n)))

(cl:deftype SEQUENCE ()
  '(OR LIST VECTOR))

(cl:deftype SHORT-FLOAT (&optional m n)
  (unless m (setq m star))
  (unless n (setq n star))
  `(SINGLE-FLOAT ,m ,n))

(cl:deftype SIGNED-BYTE (&optional n)
  (unless n (setq n star))
  (let ((m n))
    (unless (eq n star)
      (setq n (EXPT 2 (cl:1- n)))
      (setq m (cl:- n))
      (setq n (cl:1- n)))
    `(INTEGER ,m ,n)))

(cl:deftype SIMPLE-BASE-STRING (&optional n)
  (unless n (setq n star))
  `(SIMPLE-ARRAY CHARACTER (,n)))

(cl:deftype SIMPLE-BIT-VECTOR (&optional n)
  (unless n (setq n star))
  `(SIMPLE-ARRAY BIT (,n)))

(cl:deftype SIMPLE-STRING (&optional n)
  (unless n (setq n star))
  `(OR (SIMPLE-ARRAY CHARACTER (,n))
       (SIMPLE-ARRAY nil (,n))))

(cl:deftype SIMPLE-VECTOR (&optional n)
  (unless n (setq n star))
  `(SIMPLE-ARRAY T (,n)))

(cl:deftype STRING (&optional n)
  (unless n (setq n star))
  `(OR (ARRAY CHARACTER (,n))
       (ARRAY nil (,n))))

(cl:deftype UNSIGNED-BYTE (&optional n)
  (unless n (setq n star))
  (unless (eq n star)
    (setq n (cl:1- (EXPT 2 n))))
  `(INTEGER 0 ,n))

(cl:deftype VECTOR (&whole w &optional type n)
  (when (null (rest w)) (setq type star))
  (unless n (setq n star))
  `(ARRAY ,type (,n)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(defun array-type (object element-type)
  (list (if (simple-array-p object) 'SIMPLE-ARRAY 'ARRAY)
	element-type
	(array-dims object)))

(defun character-type (object)
  (if (STANDARD-CHAR-P object) 'STANDARD-CHAR 'CHARACTER))

(defun TYPE-OF (object)
  (case object
    ((nil)		'NULL)
    (T			'BOOLEAN)
    ((0 1)		'BIT)
    (t
     (cond
       ((clos-instance-p object)
	(let ((class (clos-call "CLASS-OF" object)))
	  (or (clos-proper-name class) class)))
       (t
     (ecase (type-of object)
       ;; This is supposed to be an exhaustive enumeration of all
       ;; possible return values for Emacs Lisp type-of.
       ((bit-vector bool-vector)
			`(SIMPLE-BIT-VECTOR ,(length object)))
       (subr
			'COMPILED-FUNCTION)
       ((compiled-function byte-code-function)
			'COMPILED-FUNCTION)
       (character	(character-type object))
       (cons		'CONS)
       (float		'SINGLE-FLOAT)
       (hash-table	'HASH-TABLE)
       (integer
	(cond
	  ((< object most-negative-fixnum)	'BIGNUM)
	  ((< object 0)				'FIXNUM)
	  ((<= object most-positive-fixnum)	`(INTEGER 0 ,MOST-POSITIVE-FIXNUM))
	  (t			`(INTEGER ,(1+ MOST-POSITIVE-FIXNUM)))))
       (string		`(SIMPLE-ARRAY CHARACTER (,(length object))))
       (symbol		(if (eq (SYMBOL-PACKAGE object) *keyword-package*)
			    'KEYWORD
			    'SYMBOL))
       (vector
	(case (if (> (length object) 0) (aref object 0))
	  (ARRAY	(array-type object 'T))
	  (bit-array	(array-type object 'BIT))
	  (BIT-VECTOR	`(BIT-VECTOR ,(vector-size object)))
	  (char-array	(array-type object 'CHARACTER))
	  (CHARACTER	(character-type object))
	  (COMPLEX	'COMPLEX)
	  (INTERPRETED-FUNCTION
			'INTERPRETED-FUNCTION)
	  (RATIO	'RATIO)
	  (SIMPLE-VECTOR
			`(SIMPLE-VECTOR ,(1- (length object))))
	  (nil-array	(array-type object nil))
	  (nil-vector	`(,(if (simple-array-p object) 'SIMPLE-ARRAY 'ARRAY)
			  nil (,(vector-size object))))
	  (STRING	`(VECTOR CHARACTER ,(vector-size object)))
	  (VECTOR	`(VECTOR T ,(vector-size object)))
	  (t		(aref object 0))))
       ;; For now, throw an error on these.
       ((buffer char-table frame marker overlay process
	 subr window window-configuration)
			(error "Unknown type: %s" (type-of object)))))))))

;;; TYPEP defined in cl-typep.el.

;;; TYPE-ERROR, TYPE-ERROR-DATUM, TYPE-ERROR-EXPECTED-TYPE, and
;;; SIMPLE-TYPE-ERROR defined in cl-conditions.el.
