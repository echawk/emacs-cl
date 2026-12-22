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
     (when (consp type)
       (let ((n (second type)))
	 (when (and (eq (first type) 'ARRAY)
		    (listp n))
	   (unless (eql (length n) 1)
	     (ERROR 'TYPE-ERROR))
	   (setq n (first n)))
	 (unless (or (eq n star)
		     (eql n (LENGTH object)))
	   (ERROR 'TYPE-ERROR))))
     (MAP type #'IDENTITY object))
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

(cl:defmacro DEFTYPE (name lambda-list &body body)
  `(EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
     (puthash (QUOTE ,name)
	      (FUNCTION ,(make-macro-function name lambda-list body))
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

;;; A class designator is a closette class metaobject: a std-instance
;;; that round-trips through FIND-CLASS under its own CLASS-NAME.
(defun classp (x)
  (and (clos-function "STD-INSTANCE-P")
       (clos-call "STD-INSTANCE-P" x)
       (ignore-errors
	 (eq (clos-call "FIND-CLASS" (clos-call "CLASS-NAME" x) nil) x))))

(defun generic-function-object-p (fn)
  "Whether FN is the function installed for a closette generic function."
  (let ((table (clos-symbol "*FUNCALLABLE-INSTANCES*")))
    (and table (boundp table) (gethash fn (symbol-value table)) t)))

(defvar clos-funcallable-objects (make-hash-table :test 'eq :weakness 'key))

(defun clos-funcallable-object (function)
  (car (gethash function clos-funcallable-objects)))

;;; BUILT-IN-CLASS-OF asks this first, because its own TYPECASE is slow.
(defun built-in-class-name (object)
  "The name of the class of OBJECT if its representation alone tells, or nil."
  (cond
    ((null object) 'NULL)
    ((symbolp object) 'SYMBOL)
    ((consp object) 'CONS)
    ((integerp object) 'INTEGER)
    ((floatp object) 'FLOAT)
    ((stringp object) 'STRING)
    ((hash-table-p object) 'HASH-TABLE)
    ((and (vectorp object) (> (length object) 0))
     (case (aref object 0)
       (CHARACTER 'CHARACTER)
       (STRING 'STRING)
       (RATIO 'RATIO)
       (COMPLEX 'COMPLEX)))))

(defvar *std-instance-tag* nil
  "The tag closette's DEFSTRUCT puts in slot 0 of every CLOS instance.")

(defun clos-instance-p (object)
  (setq object (or (clos-funcallable-object object) object))
  (and *std-instance-tag* (vectorp object) (> (length object) 0)
       (eq (aref object 0) *std-instance-tag*)))

(defun clos-instance-of-type-p (object type)
  "Whether OBJECT is a CLOS instance of the closette class named TYPE.
Lets e.g. a DEFINE-CONDITION subclass of ERROR satisfy (TYPEP x 'ERROR)
although ERROR's own TYPEP predicate only knows the built-in conditions."
  (and (clos-instance-p object)
       (let ((class (clos-find-class type)))
	 (and class (clos-typep object class)))))

(defun clos-find-class (name)
  "The closette class named NAME, or nil."
  (and (symbolp name) (clos-function "FIND-CLASS")
       (ignore-errors (clos-call "FIND-CLASS" name nil))))

(defun clos-typep (object class)
  (and (clos-call "SUBCLASSP" (clos-call "CLASS-OF" object) class) 'T))

(defun expand-type (orig-type env)
  (if (classp orig-type)
      (expand-type (clos-call "CLASS-NAME" orig-type) env)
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


(defun TYPE-OF (object)
  (case object
    ((nil)		'NULL)
    (T			'BOOLEAN)
    ((0 1)		'BIT)
    (t
     (cond
       ((generic-function-object-p object)
	(clos-call "CLASS-NAME" (clos-call "CLASS-OF" object)))
       ((clos-instance-p object)
	(clos-call "CLASS-NAME" (clos-call "CLASS-OF" object)))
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
       (character	'CHARACTER)
       (cons		'CONS)
       (float		'SINGLE-FLOAT)
       (hash-table	'HASH-TABLE)
       (integer
	(cond
	  ((< object most-negative-fixnum)	'BIGNUM)
	  ((< object 0)				'FIXNUM)
	  ((<= object most-positive-fixnum)	`(INTEGER 0 ,MOST-POSITIVE-FIXNUM))
	  (t			`(INTEGER ,(1+ MOST-POSITIVE-FIXNUM)))))
       (string		`(SIMPLE-STRING ,(length object)))
       (symbol		(if (eq (SYMBOL-PACKAGE object) *keyword-package*)
			    'KEYWORD
			    'SYMBOL))
       (vector
	(case (if (> (length object) 0) (aref object 0))
	  (ARRAY	`(ARRAY T ,(array-dims object)))
	  (bit-array	`(ARRAY BIT ,(array-dims object)))
	  (BIT-VECTOR	`(BIT-VECTOR ,(vector-size object)))
	  (char-array	`(ARRAY CHARACTER ,(array-dims object)))
	  (CHARACTER	'CHARACTER)
	  (COMPLEX	'COMPLEX)
	  (INTERPRETED-FUNCTION
			'INTERPRETED-FUNCTION)
	  (RATIO	'RATIO)
	  (SIMPLE-VECTOR
			`(SIMPLE-VECTOR ,(1- (length object))))
	  (nil-array	`(ARRAY nil ,(array-dims object)))
	  (nil-vector	`(VECTOR nil ,(vector-size object)))
	  (STRING	`(STRING ,(vector-size object)))
	  (VECTOR	`(VECTOR T ,(vector-size object)))
	  (t		(aref object 0))))
       ;; For now, throw an error on these.
       ((buffer char-table frame marker overlay process
	 subr window window-configuration)
			(error "Unknown type: %s" (type-of object)))))))))

;;; TYPEP defined in cl-typep.el.

;;; TYPE-ERROR, TYPE-ERROR-DATUM, TYPE-ERROR-EXPECTED-TYPE, and
;;; SIMPLE-TYPE-ERROR defined in cl-conditions.el.
