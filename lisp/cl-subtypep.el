;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;;
;;; This file implements the SUBTYPEP function from chapter 4, Types
;;; and Classes.  The implementation is based on Henry Baker's paper A
;;; Decision Procedure for Common Lisp's SUBTYPEP Predicate.

(IN-PACKAGE "EMACS-CL")

;;; TYPE1 is a subtype of TYPE2 if (AND TYPE1 (NOT TYPE2)) is empty.  To find
;;; out, the objects are divided into integers, ratios, floats, conses, and a
;;; finite number of points, chosen for the question at hand.  A point is a
;;; particular object that one of the types mentions, or stands for all other
;;; objects that have the same mentioned classes, or for the arrays with the
;;; same element type, simplicity, and dimensions as far as they matter.  The
;;; value of a type is a vector of its part of each division:
;;;
;;;   [points integers ratios floats conses]
;;;
;;; where the points are the bits of an integer.

;;; A set of numbers is a list (INSIDE . CUTS), where INSIDE tells if the
;;; lowest numbers are in the set, and CUTS are the places in ascending order
;;; where membership changes.  The cut before the integer I is I.  In a set of
;;; ratios or floats, (X . 0) and (X . 1) are the cuts before and after X.

(defsubst cut< (x y)
  (if (consp x)
      (let ((a (car x)) (b (car y)))
	(or (cl:< a b)
	    (and (cl:= a b) (< (cdr x) (cdr y)))))
    (< x y)))

(defun number-set-operation (set1 set2 andp)
  "The intersection, or if ANDP is nil the union, of two sets."
  (cond
    ((null (cdr set1))
     (if (eq (and (car set1) t) andp) set2 set1))
    ((null (cdr set2))
     (if (eq (and (car set2) t) andp) set1 set2))
    (t
     (let* ((in1 (pop set1))
	    (in2 (pop set2))
	    (in (if andp (and in1 in2) (or in1 in2)))
	    (result (list in)))
       (while (or set1 set2)
	 (let (cut)
	   (cond
	     ((or (null set2) (and set1 (cut< (car set1) (car set2))))
	      (setq cut (pop set1)
		    in1 (not in1)))
	     ((or (null set1) (cut< (car set2) (car set1)))
	      (setq cut (pop set2)
		    in2 (not in2)))
	     (t
	      (setq cut (pop set1)
		    in1 (not in1)
		    in2 (not in2))
	      (pop set2)))
	   (let ((new (if andp (and in1 in2) (or in1 in2))))
	     (unless (eq new in)
	       (push cut result)
	       (setq in new)))))
       (nreverse result)))))

(defsubst number-set-complement (set)
  (cons (not (car set)) (cdr set)))

(defun number-set-bound (bound)
  (cond
    ((or (eq bound star) (REALP bound))
     bound)
    ((and (consp bound) (REALP (car bound)) (null (cdr bound)))
     bound)
    (t
     (type-error bound `(OR REAL (CONS REAL NULL) (EQL ,star))))))

(defun interval (low high)
  "The set of ratios or floats between two interval designators."
  (let ((from (cond
		((eq low star) nil)
		((consp low) (cons (car low) 1))
		(t (cons low 0))))
	(to (cond
	      ((eq high star) nil)
	      ((consp high) (cons (car high) 0))
	      (t (cons high 1)))))
    (cond
      ((and from to)	(if (cut< from to) (list nil from to) '(nil)))
      (from		(list nil from))
      (to		(list t to))
      (t		'(t)))))

(defun integer-interval (low high)
  (let ((from (cond
		((eq low star) nil)
		((integerp low) low)
		((consp low) (1+ (integer-below (car low))))
		(t (- (integer-below (cl:- low))))))
	(to (cond
	      ((eq high star) nil)
	      ((integerp high) (1+ high))
	      ((consp high) (- (integer-below (cl:- (car high)))))
	      (t (1+ (integer-below high))))))
    (cond
      ((and from to)	(if (< from to) (list nil from to) '(nil)))
      (from		(list nil from))
      (to		(list t to))
      (t		'(t)))))

(defun integer-below (x)
  (if (integerp x) x (cl:values (FLOOR x))))

(defun number-set-empty-p (set only-point-p)
  "Whether SET is empty.
ONLY-POINT-P tells if there is no number of the right kind at a point."
  (and (not (car set))
       (let ((cuts (cdr set))
	     (empty t))
	 (while (and cuts empty)
	   (let ((from (pop cuts))
		 (to (pop cuts)))
	     (setq empty (and only-point-p to
			      (consp from)
			      (= (cdr from) 0) (= (cdr to) 1)
			      (cl:= (car from) (car to))
			      (funcall only-point-p (car from))))))
	 empty)))

(defun not-a-ratio-p (x)
  (not (ratiop x)))

(defun not-a-float-p (x)
  "Whether no float is equal to X.  The zeros are represented by points."
  (or (cl:= x 0)
      (and (not (floatp x))
	   (not (cl:= x (FLOAT x))))))


;;; The first step is to make a tree of a type, and to note what it mentions.
;;; The leaves of a tree are
;;;   (number TYPE INTEGERS RATIOS FLOATS)
;;;   (object OBJECT)
;;;   (class CLASS TYPE)		CLASS may be a name.
;;;   (array TYPE SIMPLEP ELEMENT-TYPE DIMENSIONS)
;;;   (cons TYPE CAR-TYPE CDR-TYPE)
;;;   (unknown)

(defvar *subtypep-env* nil)
(defvar *subtypep-objects*)
(defvar *subtypep-classes*)
(defvar *subtypep-dimensions* nil
  "The lists of dimensions that are mentioned, or t for just any array.")
(defvar *subtypep-unknown-p*)

(defun type-tree (type)
  (setq type (expand-type type *subtypep-env*))
  (let ((name (if (consp type) (car type) type))
	(args (if (consp type) (cdr type) nil)))
    (case name
      ((T)
       'T)
      ((nil)
       nil)
      ((AND OR)
       (cons name (mapcar #'type-tree args)))
      (NOT
       (list name (type-tree (car args))))
      (EQL
       (let ((object (car args)))
	 (cond
	   ((integerp object)
	    (list 'number type (list nil object (1+ object)) '(nil) '(nil)))
	   ((ratiop object)
	    (list 'number type '(nil) (interval object object) '(nil)))
	   ((and (floatp object) (not (= object 0)))
	    (list 'number type '(nil) '(nil) (interval object object)))
	   (t
	    (mention-object object)
	    (list 'object object)))))
      ((INTEGER RATIONAL SINGLE-FLOAT)
       (let ((low (if args (number-set-bound (first args)) star))
	     (high (if (cdr args) (number-set-bound (second args)) star)))
	 (when (eq name 'SINGLE-FLOAT)
	   (mention-object 0.0)
	   (mention-object -0.0))
	 (list 'number type
	       (if (eq name 'SINGLE-FLOAT) '(nil) (integer-interval low high))
	       (if (eq name 'RATIONAL) (interval low high) '(nil))
	       (if (eq name 'SINGLE-FLOAT) (interval low high) '(nil)))))
      ((ARRAY SIMPLE-ARRAY)
       (let ((dimensions (if (cdr args) (second args) star)))
	 (cond
	   ((integerp dimensions)
	    (setq dimensions (make-list dimensions star)))
	   ((not (or (eq dimensions star) (listp dimensions)))
	    (ERROR "Invalid typespec: ~A" type)))
	 (unless *subtypep-dimensions*
	   (setq *subtypep-dimensions* (list t)))
	 (unless (eq dimensions star)
	   (push dimensions *subtypep-dimensions*))
	 (list 'array type (eq name 'SIMPLE-ARRAY)
	       (if (or (null args) (eq (first args) star))
		   star
		 (UPGRADED-ARRAY-ELEMENT-TYPE (first args)))
	       dimensions)))
      (CONS
       (let ((car-type (if args (first args) star))
	     (cdr-type (if (cdr args) (second args) star)))
	 (list 'cons type
	       (if (eq car-type star) 'T car-type)
	       (if (eq cdr-type star) 'T cdr-type))))
      ((SATISFIES VALUES)
       (setq *subtypep-unknown-p* t)
       (list 'unknown))
      (t
       (cond
	 ((and args (eq name 'FUNCTION))
	  (setq *subtypep-unknown-p* t)
	  (list 'AND (type-tree 'FUNCTION) (list 'unknown)))
	 (t
	  ;; All complex numbers have the same part type.
	  (when (and args (eq name 'COMPLEX) (not (eq (first args) star)))
	    (unless (cl:values (SUBTYPEP (first args) 'REAL))
	      (ERROR "~S is not a valid type specifier." type)))
	  (let ((class (cond
			 ((classp name) name)
			 ((and (symbolp name) (clos-find-class name)))
			 ((gethash name *atomic-typespecs*) name)
			 (t (ERROR "Invalid typespec: ~A" type)))))
	    (unless (memq class *subtypep-classes*)
	      (push class *subtypep-classes*))
	    (list 'class class name))))))))

(defun mention-object (object)
  (unless (member* object *subtypep-objects* :test #'EQL)
    (push object *subtypep-objects*)))


;;; Points.  They are objects in a list, (class . CLASSES), where CLASSES
;;; are the mentioned classes that have an object as a direct or indirect
;;; instance, or (array SIMPLEP ELEMENT-TYPE DIMENSIONS), where DIMENSIONS
;;; is a list or t.

(defconst pseudo-class-ancestors
  '((KEYWORD SYMBOL)
    (STANDARD-CHAR CHARACTER)
    (COMPILED-FUNCTION FUNCTION)
    (INTERPRETED-FUNCTION FUNCTION))
  "The classes of types that aren't classes.")

(defun class-ancestors (class)
  "CLASS and its superclasses."
  (cond
    ((symbolp class)
     (cons class (mapcar #'clos-find-class
			 (cdr (assq class pseudo-class-ancestors)))))
    ((clos-precedence-list class))
    (t
     (clos-call "COLLECT-SUPERCLASSES*" class))))

(defun class-descendants (class)
  (let ((descendants nil)
	(classes (list class)))
    (while classes
      (let ((class (pop classes)))
	(unless (memq class descendants)
	  (push class descendants)
	  (setq classes
		(append (clos-call "CLASS-DIRECT-SUBCLASSES" class) classes)))))
    descendants))

(defun mentioned-ancestors (class classes)
  "The members of CLASSES to which direct instances of CLASS belong."
  (let ((ancestors (class-ancestors class)))
    ;; Instances that can be called are compiled closures.
    (when (and (memq 'COMPILED-FUNCTION classes)
	       (not (symbolp class))
	       (memq (clos-find-class 'FUNCTION) (cdr ancestors)))
      (push 'COMPILED-FUNCTION ancestors))
    (cl-remove-if-not (lambda (class) (memq class ancestors)) classes)))

(defun class-points (classes)
  (let ((points nil)
	(largest (clos-find-class 'STANDARD-OBJECT)))
    (cl-flet ((add (class)
		(let ((ancestors (mentioned-ancestors class classes)))
		  (unless (cl-member ancestors points :test #'same-elements-p)
		    (push ancestors points)))))
      (dolist (class classes)
	(add class))
      ;; A common subclass is found below any of its superclasses, so one of
      ;; them can be left out.
      (dolist (class (if (memq largest classes)
			 (remq largest classes)
		       (cdr classes)))
	(unless (symbolp class)
	  (mapc #'add (class-descendants class)))))
    (mapcar (lambda (ancestors) (cons 'class ancestors)) points)))

(defun same-elements-p (list1 list2)
  (while (and list1 (eq (car list1) (car list2)))
    (setq list1 (cdr list1)
	  list2 (cdr list2)))
  (and (null list1) (null list2)))

(defun common-dimensions (list1 list2)
  "The dimensions that match both of two lists, or `none'."
  (let ((result nil))
    (while list1
      (let ((x (pop list1))
	    (y (pop list2)))
	(cond
	  ((eq y star)			(push x result))
	  ((or (eq x star) (eql x y))	(push y result))
	  (t				(setq result 'none
					      list1 nil)))))
    (if (eq result 'none) result (nreverse result))))

(defun array-points (dimensions)
  (let ((all (list t)))
    ;; Arrays of the same rank differ in which of the lists they match.  A
    ;; point has the fewest dimensions necessary for the lists it matches.
    (dolist (rank (delete-dups (mapcar #'length (remq t dimensions))))
      (let ((points (list (make-list rank star))))
	(dolist (list dimensions)
	  (when (and (listp list) (= (length list) rank))
	    (dolist (point points)
	      (let ((common (common-dimensions point list)))
		(unless (or (eq common 'none) (member common points))
		  (push common points))))))
	(setq all (append points all))))
    (let ((points nil))
      (dolist (list all)
	(dolist (element-type '(nil BIT CHARACTER T))
	  (push (list 'array t element-type list) points)
	  (push (list 'array nil element-type list) points)))
      points)))

(defun array-point-p (point leaf)
  (cl-destructuring-bind (simplep element-type dimensions) (cddr leaf)
    (and (or (not simplep) (nth 1 point))
	 (or (eq element-type star) (eq element-type (nth 2 point)))
	 (or (eq dimensions star)
	     (and (listp (nth 3 point))
		  (= (length dimensions) (length (nth 3 point)))
		  (cl-every (lambda (size point-size)
			      (or (eq size star) (eql size point-size)))
			    dimensions (nth 3 point)))))))

(defun leaf-point-p (point leaf)
  (if (listp (car point))
      ;; An object.
      (let ((object (caar point)))
	(cond
	  ((eq (car leaf) 'object)	(EQL object (nth 1 leaf)))
	  ((eq (car leaf) 'class)	(TYPEP object (nth 2 leaf) *subtypep-env*))
	  (t				(TYPEP object (nth 1 leaf) *subtypep-env*))))
    (case (car leaf)
      (class
       (and (eq (car point) 'class) (memq (nth 1 leaf) (cdr point))))
      (array
       (and (eq (car point) 'array) (array-point-p point leaf))))))


;;; The value of a type.

(defvar *subtypep-points*)

(defconst empty-type-value [0 (nil) (nil) (nil) nil])
(defconst full-type-value [-1 (t) (t) (t) T])

(defun type-value (tree upperp)
  "The value of a type, or if UPPERP is nil a subset, or else a superset."
  (cond
    ((null tree)
     empty-type-value)
    ((eq tree 'T)
     full-type-value)
    (t
     (case (car tree)
       ((AND OR)
	(let* ((andp (eq (car tree) 'AND))
	       (value (if andp full-type-value empty-type-value)))
	  (dolist (subtree (cdr tree))
	    (setq value (type-value-operation
			 value (type-value subtree upperp) andp)))
	  value))
       (NOT
	(let ((value (type-value (second tree) (not upperp))))
	  (vector (lognot (aref value 0))
		  (number-set-complement (aref value 1))
		  (number-set-complement (aref value 2))
		  (number-set-complement (aref value 3))
		  (cons-set-complement (aref value 4)))))
       (unknown
	(if upperp full-type-value empty-type-value))
       (t
	(let ((points 0)
	      (bit 1))
	  (dolist (point *subtypep-points*)
	    (when (leaf-point-p point tree)
	      (setq points (logior points bit)))
	    (setq bit (ash bit 1)))
	  (case (car tree)
	    (number
	     (vector points (nth 2 tree) (nth 3 tree) (nth 4 tree) nil))
	    (cons
	     (let ((car-type (nth 2 tree))
		   (cdr-type (nth 3 tree)))
	       (vector points '(nil) '(nil) '(nil)
		       (if (and (eq car-type 'T) (eq cdr-type 'T))
			   'T
			 (list 'cons car-type cdr-type)))))
	    (t
	     (vector points '(nil) '(nil) '(nil) nil)))))))))

(defun type-value-operation (value1 value2 andp)
  (cond
    ((eq value1 (if andp full-type-value empty-type-value))
     value2)
    (t
     (vector (if andp
		 (logand (aref value1 0) (aref value2 0))
	       (logior (aref value1 0) (aref value2 0)))
	     (number-set-operation (aref value1 1) (aref value2 1) andp)
	     (number-set-operation (aref value1 2) (aref value2 2) andp)
	     (number-set-operation (aref value1 3) (aref value2 3) andp)
	     (cons-set-operation (aref value1 4) (aref value2 4) andp)))))


;;; A set of conses is T, nil, or a tree of (cons CAR-TYPE CDR-TYPE), AND, OR
;;; and NOT.

(defun cons-set-complement (set)
  (cond
    ((null set)			'T)
    ((eq set 'T)		nil)
    ((eq (car set) 'NOT)	(second set))
    (t				(list 'NOT set))))

(defun cons-set-operation (set1 set2 andp)
  (cond
    ((null set1)	(if andp nil set2))
    ((null set2)	(if andp nil set1))
    ((eq set1 'T)	(if andp set2 'T))
    ((eq set2 'T)	(if andp set1 'T))
    (t			(list (if andp 'AND 'OR) set1 set2))))

(defun cons-set-clauses (set positivep)
  "SET as a list of alternatives (CAR-TYPES CDR-TYPES . NEGATIVE), or `many'.
NEGATIVE is a list of (cons CAR-TYPE CDR-TYPE) with excluded conses."
  (case (car set)
    (cons
     (list (if positivep
	       (list (list (second set)) (list (third set)))
	     (list nil nil set))))
    (NOT
     (cons-set-clauses (second set) (not positivep)))
    (t
     (let ((clauses1 (cons-set-clauses (second set) positivep))
	   (clauses2 (cons-set-clauses (third set) positivep)))
       (cond
	 ((or (eq clauses1 'many) (eq clauses2 'many))
	  'many)
	 ((eq (eq (car set) 'OR) positivep)
	  (append clauses1 clauses2))
	 ((> (* (length clauses1) (length clauses2)) 100)
	  'many)
	 (t
	  (cl-mapcan (lambda (clause1)
		       (mapcar (lambda (clause2)
				 (cl-list* (append (first clause1) (first clause2))
					   (append (second clause1) (second clause2))
					   (append (cddr clause1) (cddr clause2))))
			       clauses2))
		     clauses1)))))))

(defun cons-set-inhabited-p (set)
  "Whether SET has a cons: t, nil or `unknown'."
  (cond
    ((null set) nil)
    ((eq set 'T) t)
    (t
     (let ((clauses (cons-set-clauses set t)))
       (if (eq clauses 'many)
	   'unknown
	 (some-inhabited-p (lambda (clause)
			     (product-inhabited-p `(AND ,@(first clause))
						  `(AND ,@(second clause))
						  (cddr clause)))
			   clauses))))))

(defun some-inhabited-p (fn list)
  (let ((result nil))
    (while (and list (not (eq result t)))
      (setq result (or (funcall fn (pop list)) result)))
    result))

(defun product-inhabited-p (car-type cdr-type negative)
  "Whether a cons of two types isn't excluded by a list of cons types."
  (let ((car (type-inhabited-p car-type))
	(cdr (type-inhabited-p cdr-type)))
    (cond
      ((or (null car) (null cdr))
       nil)
      ((null negative)
       (if (and (eq car t) (eq cdr t)) t 'unknown))
      (t
       ;; The first exclusion holds unless its car or its cdr differs.
       (let ((excluded (pop negative)))
	 (some-inhabited-p
	  (lambda (types)
	    (product-inhabited-p (car types) (cdr types) negative))
	  (list (cons `(AND ,car-type (NOT ,(second excluded))) cdr-type)
		(cons car-type `(AND ,cdr-type (NOT ,(third excluded)))))))))))


(defun value-inhabited-p (value points)
  (if (or (/= (logand (aref value 0) (1- (ash 1 points))) 0)
	  (not (number-set-empty-p (aref value 1) nil))
	  (not (number-set-empty-p (aref value 2) #'not-a-ratio-p))
	  (not (number-set-empty-p (aref value 3) #'not-a-float-p)))
      t
    (cons-set-inhabited-p (aref value 4))))

(defun type-inhabited-p (type)
  "Whether there are objects of TYPE: t, nil or `unknown'."
  (cond
    ((null type) nil)
    ((or (eq type 'T) (equal type '(AND T))) t)
    (t
     (let* ((*subtypep-objects* nil)
	    (*subtypep-classes* nil)
	    (*subtypep-dimensions* nil)
	    (*subtypep-unknown-p* nil)
	    (tree (type-tree type))
	    (*subtypep-points*
	     ;; The first point is for objects that aren't mentioned.
	     (cons '(class)
		   (append (mapcar (lambda (object) (list (list object)))
				   *subtypep-objects*)
			   (class-points *subtypep-classes*)
			   (when *subtypep-dimensions*
			     (array-points *subtypep-dimensions*)))))
	    (points (length *subtypep-points*))
	    (inhabited (value-inhabited-p (type-value tree t) points)))
       (if (and inhabited *subtypep-unknown-p*
		(not (eq (value-inhabited-p (type-value tree nil) points) t)))
	   'unknown
	 inhabited)))))

(defun SUBTYPEP (type1 type2 &optional env)
  (let (class1 class2)
    (cond
      ((or (null type1) (eq type2 'T) (eq type1 type2))
       (cl:values 'T 'T))
      ;; Classes need no closer look.
      ((and (setq class1 (if (symbolp type1) (clos-find-class type1)
			   (and (classp type1) type1)))
	    (setq class2 (if (symbolp type2) (clos-find-class type2)
			   (and (classp type2) type2))))
       (cl:values (if (memq class2 (class-ancestors class1)) 'T nil) 'T))
      (t
       (let* ((*subtypep-env* env)
	      (inhabited (type-inhabited-p `(AND ,type1 (NOT ,type2)))))
	 (cl:values (if inhabited nil 'T)
		    (if (eq inhabited 'unknown) nil 'T)))))))
