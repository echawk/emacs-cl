;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 15, Arrays.

(IN-PACKAGE "EMACS-CL")

;;; System Class	ARRAY
;;; Type		SIMPLE-ARRAY
;;; System Class	VECTOR
;;; Type		SIMPLE-VECTOR
;;; System Class	BIT-VECTOR
;;; Type		SIMPLE-BIT-VECTOR

;;; Strings, bool-vectors, and [SIMPLE-VECTOR ...] vectors represent the
;;; simple vectors.  All other arrays are represented by a header:
;;;
;;;	[<tag> <size or dimensions> <storage> <offset> <fill pointer>
;;;	 <adjustable>]
;;;
;;; If the offset is nil, the storage is an Emacs Lisp string, bool-vector,
;;; or vector owned by the header, holding the elements in row-major order.
;;; Otherwise, the array is displaced: the storage is another Common Lisp
;;; array, and the offset is a row-major index into it.

(define-storage-layout array (dims storage offset fp adjustable))

(define-storage-layout vector (size storage offset fp adjustable))

(defun bit-bool (bit)
  (ecase bit
    (0 nil)
    (1 t)))

(if (fboundp 'make-bit-vector)
    (progn
      (defmacro bref (vector index)
	`(aref ,vector ,index))
      (defsetf bref (vector index) (bit)
	`(aset ,vector ,index ,bit)))
    (progn
      (defun make-bit-vector (length bit)
	(make-bool-vector length (bit-bool bit)))
      (defmacro bit-vector-p (object)
	`(bool-vector-p ,object))
      (defmacro bref (vector index)
	`(if (aref ,vector ,index) 1 0))
      (defsetf bref (vector index) (bit)
	`(aset ,vector ,index (bit-bool ,bit)))))

(defun make-simple-vector (size initial-element)
  (let ((vector (make-vector (1+ size) initial-element)))
    (aset vector 0 'SIMPLE-VECTOR)
    vector))

(defun header-element-type (array)
  "The element type of an array represented by a header, or `not-array'
if ARRAY isn't one."
  (case (aref array 0)
    ((VECTOR ARRAY)		'T)
    ((STRING char-array)	'CHARACTER)
    ((BIT-VECTOR bit-array)	'BIT)
    ((nil-vector nil-array)	nil)
    (t				'not-array)))

(defun array-header-tag (element-type vectorp)
  (ecase element-type
    ((T)	(if vectorp 'VECTOR 'ARRAY))
    (CHARACTER	(if vectorp 'STRING 'char-array))
    (BIT	(if vectorp 'BIT-VECTOR 'bit-array))
    ((nil)	(if vectorp 'nil-vector 'nil-array))))

(defun make-array-storage (element-type size initial-element)
  "Make Emacs Lisp storage for SIZE elements.  An INITIAL-ELEMENT of nil
stands for the default."
  (ecase element-type
    ((T)	(make-vector size initial-element))
    (CHARACTER	(make-string size (if initial-element
				      (CHAR-CODE initial-element)
				      0)
			    ;; A unibyte string would store the characters
			    ;; from 128 to 255 as raw bytes.
			    t))
    (BIT	(make-bit-vector size (or initial-element 0)))
    ((nil)	nil)))

(defun storage-set (element-type storage index object)
  (ecase element-type
    ((T)	(aset storage index object))
    (CHARACTER	(aset storage index (CHAR-CODE object)))
    (BIT	(setf (bref storage index) object)))
  object)

(defun set-initial-contents (dims index element-type storage contents)
  "Store CONTENTS, nested as DIMS says, in STORAGE from INDEX on.  Return
the index after the last element stored."
  (cond
    ((null dims)
     (storage-set element-type storage index contents)
     (1+ index))
    (t
     (unless (eql (LENGTH contents) (first dims))
       (ERROR "~S doesn't have ~D elements, as the array dimensions require."
	      contents (first dims)))
     (if (rest dims)
	 (dosequence (x contents)
	   (setq index (set-initial-contents (rest dims) index element-type
					     storage x)))
	 (dosequence (x contents)
	   (storage-set element-type storage index x)
	   (incf index)))
     index)))

(defun check-displacement (array element-type size offset)
  (unless (ARRAYP array)
    (type-error array 'ARRAY))
  (unless (eq (ARRAY-ELEMENT-TYPE array) element-type)
    (type-error array (list 'ARRAY element-type)))
  (unless (and (integerp offset) (>= offset 0)
	       (<= (+ offset size) (ARRAY-TOTAL-SIZE array)))
    (ERROR "An array of ~D elements can't be displaced to ~S with offset ~S."
	   size array offset)))

(defun check-array-dimensions (dims)
  (dolist (dim dims dims)
    (unless (and (integerp dim) (>= dim 0))
      (type-error dim (list 'INTEGER 0 (list ARRAY-DIMENSION-LIMIT))))))

(defun check-fill-pointer (fill-pointer size)
  (cond
    ((eq fill-pointer T)
     size)
    ((and (integerp fill-pointer) (<= 0 fill-pointer) (<= fill-pointer size))
     fill-pointer)
    (t
     (type-error fill-pointer (list 'INTEGER 0 size)))))

(cl:defun MAKE-ARRAY (dimensions &KEY (ELEMENT-TYPE T) INITIAL-ELEMENT
		      (INITIAL-CONTENTS nil contents-p)
		      ADJUSTABLE FILL-POINTER
		      DISPLACED-TO (DISPLACED-INDEX-OFFSET 0))
  (let* ((dims (check-array-dimensions (ensure-list dimensions)))
	 (size (apply #'* dims))
	 (vectorp (and dims (null (rest dims))))
	 (type (UPGRADED-ARRAY-ELEMENT-TYPE ELEMENT-TYPE)))
    (when FILL-POINTER
      (unless vectorp
	(ERROR "Only vectors have fill pointers, not arrays of rank ~D."
	       (length dims)))
      (setq FILL-POINTER (check-fill-pointer FILL-POINTER size)))
    (cond
      (DISPLACED-TO
       (check-displacement DISPLACED-TO type size DISPLACED-INDEX-OFFSET)
       (vector (array-header-tag type vectorp) (if vectorp size dims)
	       DISPLACED-TO DISPLACED-INDEX-OFFSET FILL-POINTER
	       (and ADJUSTABLE T)))
      ((and vectorp (eq type 'T) (not ADJUSTABLE) (not FILL-POINTER))
       (let ((vector (make-simple-vector size INITIAL-ELEMENT)))
	 (when contents-p
	   (set-initial-contents dims 1 type vector INITIAL-CONTENTS))
	 vector))
      (t
       (let ((storage (make-array-storage type size INITIAL-ELEMENT)))
	 (when contents-p
	   (set-initial-contents dims 0 type storage INITIAL-CONTENTS))
	 (if (and vectorp type (not ADJUSTABLE) (not FILL-POINTER))
	     storage
	     (vector (array-header-tag type vectorp) (if vectorp size dims)
		     storage nil FILL-POINTER (and ADJUSTABLE T))))))))

(defun simple-array-p (object)
  (or (stringp object)
      (bit-vector-p object)
      (and (vectorp object)
	   (> (length object) 0)
	   (or (eq (aref object 0) 'SIMPLE-VECTOR)
	       (and (not (eq (header-element-type object) 'not-array))
		    (simple-header-p object))))))

(defun simple-header-p (array)
  (not (or (array-offset array) (array-fp array) (array-adjustable array))))

(defun array-own-storage (array)
  "The Emacs Lisp string, bool-vector, or vector which holds exactly the
elements of ARRAY, disregarding any fill pointer, or nil if there's none."
  (cond
    ((or (stringp array) (bit-vector-p array))
     array)
    ((or (eq (aref array 0) 'SIMPLE-VECTOR) (array-offset array))
     nil)
    (t
     (array-storage array))))

(defun cl-vector (vector)
  (unless (vectorp vector)
    (type-error vector 'vector))
  (vector 'VECTOR (length vector) vector nil nil T))

(defun el-vector (vector)
  (unless (VECTORP vector)
    (type-error vector 'VECTOR))
  (let ((size (LENGTH vector))
	(storage (array-own-storage vector)))
    (if (and (vectorp storage) (eq size (length storage)))
	storage
	(let ((new (make-vector size nil)))
	  (dotimes (i size)
	    (aset new i (AREF vector i)))
	  new))))

(defun el-string (string)
  (if (stringp string)
      string
      (progn
	(unless (STRINGP string)
	  (type-error string 'STRING))
	(let ((size (LENGTH string))
	      (storage (array-own-storage string)))
	  (cond
	    ((null storage)
	     (let ((new (make-string size 0 t)))
	       (dotimes (i size)
		 (aset new i (CHAR-CODE (CHAR string i))))
	       new))
	    ((eq size (length storage))
	     storage)
	    (t
	     (substring storage 0 size)))))))

(defun el-bool-vector (bool-vector)
  (unless (BIT-VECTOR-P bool-vector)
    (type-error bool-vector 'BIT-VECTOR))
  (let ((size (LENGTH bool-vector))
	(storage (array-own-storage bool-vector)))
    (if (and storage (eq size (length storage)))
	storage
	(let ((new (make-bit-vector size 0)))
	  (dotimes (i size)
	    (setf (bref new i) (BIT bool-vector i)))
	  new))))

(defun copy-array-elements (from from-dims from-index to to-dims to-index)
  "Copy the elements with subscripts valid for both arrays."
  (cond
    ((null from-dims)
     (set-row-major-aref to to-index (ROW-MAJOR-AREF from from-index)))
    ((null (rest from-dims))
     (dotimes (i (min (first from-dims) (first to-dims)))
       (set-row-major-aref to (+ to-index i)
			   (ROW-MAJOR-AREF from (+ from-index i)))))
    (t
     (let ((from-stride (apply #'* (rest from-dims)))
	   (to-stride (apply #'* (rest to-dims))))
       (dotimes (i (min (first from-dims) (first to-dims)))
	 (copy-array-elements
	  from (rest from-dims) (+ from-index (* i from-stride))
	  to (rest to-dims) (+ to-index (* i to-stride))))))))

(cl:defun ADJUST-ARRAY (array new-dimensions
			&KEY (ELEMENT-TYPE nil type-p) INITIAL-ELEMENT
			     (INITIAL-CONTENTS nil contents-p)
			     FILL-POINTER DISPLACED-TO
			     (DISPLACED-INDEX-OFFSET 0))
  (let* ((dims (check-array-dimensions (ensure-list new-dimensions)))
	 (old-dims (ARRAY-DIMENSIONS array))
	 (size (apply #'* dims))
	 (type (ARRAY-ELEMENT-TYPE array))
	 (adjustable (ADJUSTABLE-ARRAY-P array))
	 (vectorp (and dims (null (rest dims))))
	 (old-pointer (and vectorp adjustable (vector-fp array))))
    (unless (eql (length dims) (length old-dims))
      (ERROR "~S doesn't have the rank of ~S." new-dimensions array))
    (when (and type-p
	       (not (eq type (UPGRADED-ARRAY-ELEMENT-TYPE ELEMENT-TYPE))))
      (type-error array (list 'ARRAY ELEMENT-TYPE)))
    (cond
      ((and FILL-POINTER (null old-pointer))
       (type-error array '(AND VECTOR (SATISFIES ARRAY-HAS-FILL-POINTER-P))))
      (FILL-POINTER
       (setq FILL-POINTER (check-fill-pointer FILL-POINTER size)))
      (old-pointer
       (setq FILL-POINTER (min old-pointer size))))
    (let ((new (if DISPLACED-TO
		   (MAKE-ARRAY dims (kw ELEMENT-TYPE) type
			       (kw DISPLACED-TO) DISPLACED-TO
			       (kw DISPLACED-INDEX-OFFSET)
			       DISPLACED-INDEX-OFFSET)
		   (if contents-p
		       (MAKE-ARRAY dims (kw ELEMENT-TYPE) type
				   (kw ADJUSTABLE) adjustable
				   (kw INITIAL-CONTENTS) INITIAL-CONTENTS)
		       (MAKE-ARRAY dims (kw ELEMENT-TYPE) type
				   (kw ADJUSTABLE) adjustable
				   (kw INITIAL-ELEMENT) INITIAL-ELEMENT)))))
      (unless (or DISPLACED-TO contents-p (null type))
	(copy-array-elements array old-dims 0 new dims 0))
      (cond
	(adjustable
	 (setf (array-dims array) (array-dims new)
	       (array-storage array) (array-storage new)
	       (array-offset array) (array-offset new)
	       (array-fp array) FILL-POINTER
	       (array-adjustable array) T)
	 (cl:values array))
	(t
	 (cl:values new))))))

(defun ADJUSTABLE-ARRAY-P (array)
  (unless (ARRAYP array)
    (type-error array 'ARRAY))
  (if (simple-array-p array) nil T))

(defun invalid-index (index size)
  (type-error index (list 'INTEGER 0 (list size))))

(defun wrong-subscripts (array)
  (ERROR 'PROGRAM-ERROR))

(defun row-major-index (array subscripts)
  "Like ARRAY-ROW-MAJOR-INDEX, for an array represented by a header."
  (let ((dims (array-dims array))
	(index 0))
    (unless (listp dims)
      (setq dims (list dims)))
    (while dims
      (let ((dim (pop dims))
	    (subscript (if subscripts
			   (pop subscripts)
			   (wrong-subscripts array))))
	(unless (and (integerp subscript) (<= 0 subscript) (< subscript dim))
	  (invalid-index subscript dim))
	(setq index (+ (* index dim) subscript))))
    (when subscripts
      (wrong-subscripts array))
    index))

(defun header-aref (array index)
  "The element of ARRAY, represented by a header, at row-major INDEX."
  (let ((storage (array-storage array))
	(offset (array-offset array)))
    (if offset
	(let ((size (ARRAY-TOTAL-SIZE array)))
	  (unless (and (<= 0 index) (< index size))
	    (invalid-index index size))
	  (ROW-MAJOR-AREF storage (+ offset index)))
	(case (aref array 0)
	  ((VECTOR ARRAY)		(aref storage index))
	  ((STRING char-array)		(CODE-CHAR (aref storage index)))
	  ((BIT-VECTOR bit-array)	(bref storage index))
	  ((nil-vector nil-array)	(invalid-index index 0))
	  (t				(type-error array 'ARRAY))))))

(defun header-aset (array index object)
  (let ((storage (array-storage array))
	(offset (array-offset array)))
    (if offset
	(let ((size (ARRAY-TOTAL-SIZE array)))
	  (unless (and (<= 0 index) (< index size))
	    (invalid-index index size))
	  (set-row-major-aref storage (+ offset index) object))
	(case (aref array 0)
	  ((VECTOR ARRAY)		(aset storage index object))
	  ((STRING char-array)		(aset storage index (CHAR-CODE object)))
	  ((BIT-VECTOR bit-array)	(setf (bref storage index) object))
	  ((nil-vector nil-array)	(type-error object nil))
	  (t				(type-error array 'ARRAY)))))
  object)

(defun check-header (array)
  (unless (and (vectorp array)
	       (> (length array) 0)
	       (not (eq (header-element-type array) 'not-array)))
    (type-error array 'ARRAY)))

;;; Most calls have one subscript, so take it as an optional argument to
;;; avoid consing a list.
(defun AREF (array &optional index &rest subscripts)
  (cond
    ((vector-and-typep array 'SIMPLE-VECTOR)
     (when (or subscripts (null index))
       (wrong-subscripts array))
     (SVREF array index))
    ((stringp array)
     (when (or subscripts (null index))
       (wrong-subscripts array))
     (CODE-CHAR (aref array index)))
    ((bit-vector-p array)
     (when (or subscripts (null index))
       (wrong-subscripts array))
     (bref array index))
    (t
     (check-header array)
     (header-aref array (row-major-index
			 array (and index (cons index subscripts)))))))

(defsetf AREF (array &rest subscripts) (obj)
  `(ASET ,obj ,array ,@subscripts))

(DEFINE-SETF-EXPANDER AREF (array &rest subscripts)
  (let ((obj (gensym))
	(atemp (gensym))
	(stemps (map-to-gensyms subscripts)))
    (cl:values (cons atemp stemps)
	       (cons array subscripts)
	       (list obj)
	       `(ASET ,obj ,atemp ,@stemps)
	       `(AREF ,atemp ,@stemps))))

;;; Function bodies are macroexpanded when they're loaded, so these
;;; setters must already exist.
(defsetf SVREF (vector index) (object)
  `(SET-SVREF ,object ,vector ,index))

(defsetf BIT (array &rest subscripts) (bit)
  `(ASET ,bit ,array ,@subscripts))

(defun ASET (object array &optional index &rest subscripts)
  (cond
    ((vector-and-typep array 'SIMPLE-VECTOR)
     (when (or subscripts (null index))
       (wrong-subscripts array))
     (SET-SVREF object array index))
    ((stringp array)
     (when (or subscripts (null index))
       (wrong-subscripts array))
     (aset array index (CHAR-CODE object)))
    ((bit-vector-p array)
     (when (or subscripts (null index))
       (wrong-subscripts array))
     (setf (bref array index) object))
    (t
     (check-header array)
     (header-aset array
		  (row-major-index array (and index (cons index subscripts)))
		  object)))
  object)

(defun ARRAY-DIMENSION (array axis)
  (let ((dims (ARRAY-DIMENSIONS array)))
    (unless (and (integerp axis) (<= 0 axis) (< axis (length dims)))
      (invalid-index axis (length dims)))
    (nth axis dims)))

(defun ARRAY-DIMENSIONS (array)
  (cond
    ((or (stringp array)
	 (bit-vector-p array))	(list (length array)))
    ((SIMPLE-VECTOR-P array)	(list (1- (length array))))
    (t
     (check-header array)
     (let ((dims (array-dims array)))
       (if (integerp dims) (list dims) dims)))))

(defun ARRAY-ELEMENT-TYPE (array)
  (cond
    ((stringp array)		'CHARACTER)
    ((bit-vector-p array)	'BIT)
    ((SIMPLE-VECTOR-P array)	'T)
    (t
     (check-header array)
     (header-element-type array))))

(defun ARRAY-HAS-FILL-POINTER-P (array)
  (unless (ARRAYP array)
    (type-error array 'ARRAY))
  (and (vectorp array)
       (not (eq (aref array 0) 'SIMPLE-VECTOR))
       (array-fp array)
       T))

(defun ARRAY-DISPLACEMENT (array)
  (unless (ARRAYP array)
    (type-error array 'ARRAY))
  (if (or (bit-vector-p array)
	  (stringp array)
	  (eq (aref array 0) 'SIMPLE-VECTOR)
	  (null (array-offset array)))
      (cl:values nil 0)
      (cl:values (array-storage array) (array-offset array))))

(defun ARRAY-IN-BOUNDS-P (array &rest subscripts)
  (let ((dims (ARRAY-DIMENSIONS array)))
    (unless (eql (length subscripts) (length dims))
      (wrong-subscripts array))
    (if (every (lambda (subscript dim)
		 (unless (INTEGERP subscript)
		   (type-error subscript 'INTEGER))
		 (and (integerp subscript) (<= 0 subscript) (< subscript dim)))
	       subscripts dims)
	T nil)))

(defun ARRAY-RANK (array)
  (length (ARRAY-DIMENSIONS array)))

(defun ARRAY-ROW-MAJOR-INDEX (array &rest subscripts)
  (unless (apply #'ARRAY-IN-BOUNDS-P array subscripts)
    (ERROR "The subscripts ~S are out of bounds for an array with dimensions ~S."
	   subscripts (ARRAY-DIMENSIONS array)))
  (let ((index 0))
    (dolist (dim (ARRAY-DIMENSIONS array) index)
      (setq index (+ (* index dim) (pop subscripts))))))

(defun ARRAY-TOTAL-SIZE (array)
  (cond
    ((or (stringp array)
	 (bit-vector-p array))	(length array))
    ((SIMPLE-VECTOR-P array)	(1- (length array)))
    (t
     (check-header array)
     (let ((dims (array-dims array)))
       (if (integerp dims) dims (apply #'* dims))))))

(defun ARRAYP (object)
  (if (or (stringp object) (bit-vector-p object))
      T
      (and (vectorp object)
	   (> (length object) 0)
	   (case (aref object 0)
	     ((SIMPLE-VECTOR VECTOR STRING BIT-VECTOR ARRAY char-array
	       bit-array nil-vector nil-array) T)))))

(defun check-has-fill-pointer (vector)
  (unless (and (VECTORP vector) (ARRAY-HAS-FILL-POINTER-P vector))
    (type-error vector '(AND VECTOR (SATISFIES ARRAY-HAS-FILL-POINTER-P)))))

(defun FILL-POINTER (vector)
  (check-has-fill-pointer vector)
  (vector-fp vector))

(defun set-fill-pointer (vector fill-pointer)
  (check-has-fill-pointer vector)
  (setf (vector-fp vector)
	(check-fill-pointer fill-pointer (vector-size vector))))

(defsetf FILL-POINTER set-fill-pointer)

(DEFSETF FILL-POINTER set-fill-pointer)

(defun ROW-MAJOR-AREF (array index)
  (cond
    ((SIMPLE-VECTOR-P array)	(SVREF array index))
    ((stringp array)		(CODE-CHAR (aref array index)))
    ((bit-vector-p array)	(bref array index))
    (t
     (check-header array)
     (header-aref array index))))

(defun set-row-major-aref (array index object)
  (cond
    ((SIMPLE-VECTOR-P array)	(SET-SVREF object array index))
    ((stringp array)		(aset array index (CHAR-CODE object)))
    ((bit-vector-p array)	(setf (bref array index) object))
    (t
     (check-header array)
     (header-aset array index object)))
  object)

(defsetf ROW-MAJOR-AREF set-row-major-aref)

(DEFSETF ROW-MAJOR-AREF set-row-major-aref)

(defun UPGRADED-ARRAY-ELEMENT-TYPE (type &optional env)
  (case type
    ((nil)		nil)
    (BIT		'BIT)
    (CHARACTER		'CHARACTER)
    ((T)		'T)
    (t
     (when (eq type star)
       (type-error type 'type-specifier))
     (cl:values (upgrade-element-type (expand-type type env))))))

(defun upgrade-element-type (type)
  ;; SUBTYPEP is slow, so avoid it for the most common types.
  (case (if (consp type) (first type) type)
    ((nil)
     nil)
    (CHARACTER
     'CHARACTER)
    ((SYMBOL LIST CONS NULL FUNCTION NUMBER REAL RATIONAL FLOAT
      SHORT-FLOAT SINGLE-FLOAT DOUBLE-FLOAT LONG-FLOAT COMPLEX T)
     'T)
    (INTEGER
     (upgrade-integer-type (if (consp type) (rest type) nil)))
    (t
     (cond
       ((SUBTYPEP type nil)		nil)
       ((SUBTYPEP type 'BIT)		'BIT)
       ((SUBTYPEP type 'CHARACTER)	'CHARACTER)
       (t				'T)))))

(defun upgrade-integer-type (bounds)
  (let ((low (if bounds (first bounds) star))
	(high (if (rest bounds) (second bounds) star)))
    (when (consp low)
      (setq low (1+ (first low))))
    (when (consp high)
      (setq high (1- (first high))))
    (cond
      ((or (eq low star) (eq high star))	'T)
      ((> low high)				nil)
      ((and (>= low 0) (<= high 1))		'BIT)
      (t					'T))))

(DEFCONSTANT ARRAY-DIMENSION-LIMIT (/ MOST-POSITIVE-FIXNUM 10))
(DEFCONSTANT ARRAY-RANK-LIMIT 100) ;(/ MOST-POSITIVE-FIXNUM 10))
(DEFCONSTANT ARRAY-TOTAL-SIZE-LIMIT (/ MOST-POSITIVE-FIXNUM 10))

(defun SIMPLE-VECTOR-P (object)
  (vector-and-typep object 'SIMPLE-VECTOR))

(defun SVREF (vector index)
  (when (< index 0)
    (invalid-index index (1- (length vector))))
  (aref vector (1+ index)))

(DEFINE-SETF-EXPANDER SVREF (vector index)
  (let ((object (gensym))
	(vtemp (gensym))
	(itemp (gensym)))
    (cl:values (list vtemp itemp)
	       (list vector index)
	       (list object)
	       `(SET-SVREF ,object ,vtemp ,itemp)
	       `(SVREF ,vtemp ,itemp))))

(defun SET-SVREF (object vector index)
  (when (< index 0)
    (invalid-index index (1- (length vector))))
  (aset vector (1+ index) object))

(defun VECTOR (&rest objects)
  (apply #'vector 'SIMPLE-VECTOR objects))

(defun VECTOR-POP (vector)
  (check-has-fill-pointer vector)
  (when (zerop (vector-fp vector))
    (ERROR "VECTOR-POP: the fill pointer of ~S is zero." vector))
  (ROW-MAJOR-AREF vector (decf (vector-fp vector))))

(defun VECTOR-PUSH (object vector)
  (check-has-fill-pointer vector)
  (let ((index (vector-fp vector)))
    (unless (eql index (vector-size vector))
      (header-aset vector index object)
      (setf (vector-fp vector) (1+ index))
      index)))

(defun VECTOR-PUSH-EXTEND (object vector &optional extension)
  (check-has-fill-pointer vector)
  (let ((index (vector-fp vector))
	(size (vector-size vector)))
    (when (eql index size)
      (extend-vector vector (+ size (max size (or extension 1)))))
    (header-aset vector index object)
    (setf (vector-fp vector) (1+ index))
    index))

(defun extend-vector (vector size)
  (let* ((type (header-element-type vector))
	 (old (vector-storage vector))
	 (length (vector-size vector))
	 (new (make-array-storage type size nil)))
    (if (vector-offset vector)
	(dotimes (i length)
	  (storage-set type new i (header-aref vector i)))
	(if (stringp old)
	    (setq new (concat old (make-string (- size length) 0 t)))
	    (dotimes (i length)
	      (aset new i (aref old i)))))
    (setf (vector-storage vector) new
	  (vector-offset vector) nil
	  (vector-size vector) size)))

(defun VECTORP (object)
  (if (or (stringp object) (bit-vector-p object))
      T
      (and (vectorp object)
	   (> (length object) 0)
	   (case (aref object 0)
	     ((SIMPLE-VECTOR VECTOR STRING BIT-VECTOR nil-vector) T)))))

(defun BIT (array &rest subscripts)
  (unless (bit-array-p array)
    (type-error array '(ARRAY BIT)))
  (apply #'AREF array subscripts))

(defun set-bit (array &rest subscripts-and-bit)
  (unless (bit-array-p array)
    (type-error array '(ARRAY BIT)))
  (apply #'ASET (car (last subscripts-and-bit)) array
	 (butlast subscripts-and-bit)))

(DEFSETF BIT set-bit)

(defun SBIT (array &rest subscripts)
  (apply #'BIT array subscripts))

(DEFSETF SBIT set-bit)

(defun bit-array-p (object)
  (or (bit-vector-p object)
      (vector-and-typep object 'BIT-VECTOR)
      (vector-and-typep object 'bit-array)))

(defun bit-storage (array)
  "A bool-vector with the elements of ARRAY.  It may be ARRAY's own."
  (unless (bit-array-p array)
    (type-error array '(ARRAY BIT)))
  (or (array-own-storage array)
      (let* ((size (ARRAY-TOTAL-SIZE array))
	     (bits (make-bit-vector size 0)))
	(dotimes (i size)
	  (setf (bref bits i) (header-aref array i)))
	bits)))

(defun bit-operation (function array1 array2 result)
  "Apply FUNCTION, which maps two bool-vectors to a new one, to the elements
of ARRAY1 and ARRAY2.  Deliver the result as the BIT- functions do."
  (let ((bits (funcall function (bit-storage array1) (bit-storage array2)))
	(dims (ARRAY-DIMENSIONS array1)))
    (unless (equal dims (ARRAY-DIMENSIONS array2))
      (ERROR "~S and ~S have different dimensions." array1 array2))
    (when (eq result T)
      (setq result array1))
    (cond
      (result
       (unless (bit-array-p result)
	 (type-error result '(ARRAY BIT)))
       (unless (equal dims (ARRAY-DIMENSIONS result))
	 (ERROR "~S and ~S have different dimensions." array1 result))
       (dotimes (i (length bits) result)
	 (set-row-major-aref result i (bref bits i))))
      ((and dims (null (rest dims)))
       bits)
      (t
       (vector 'bit-array dims bits nil nil nil)))))

(defun BIT-AND (array1 array2 &optional result)
  (bit-operation #'bool-vector-intersection array1 array2 result))

(defun BIT-ANDC1 (array1 array2 &optional result)
  (bit-operation (lambda (x y) (bool-vector-set-difference y x))
		 array1 array2 result))

(defun BIT-ANDC2 (array1 array2 &optional result)
  (bit-operation #'bool-vector-set-difference array1 array2 result))

(defun BIT-EQV (array1 array2 &optional result)
  (bit-operation (lambda (x y)
		   (bool-vector-not (bool-vector-exclusive-or x y)))
		 array1 array2 result))

(defun BIT-IOR (array1 array2 &optional result)
  (bit-operation #'bool-vector-union array1 array2 result))

(defun BIT-NAND (array1 array2 &optional result)
  (bit-operation (lambda (x y)
		   (bool-vector-not (bool-vector-intersection x y)))
		 array1 array2 result))

(defun BIT-NOR (array1 array2 &optional result)
  (bit-operation (lambda (x y)
		   (bool-vector-not (bool-vector-union x y)))
		 array1 array2 result))

(defun BIT-ORC1 (array1 array2 &optional result)
  (bit-operation (lambda (x y) (bool-vector-union (bool-vector-not x) y))
		 array1 array2 result))

(defun BIT-ORC2 (array1 array2 &optional result)
  (bit-operation (lambda (x y) (bool-vector-union x (bool-vector-not y)))
		 array1 array2 result))

(defun BIT-XOR (array1 array2 &optional result)
  (bit-operation #'bool-vector-exclusive-or array1 array2 result))

(defun BIT-NOT (array &optional result)
  (bit-operation (lambda (x y) (bool-vector-not x)) array array result))

(defun BIT-VECTOR-P (object)
  (if (or (bit-vector-p object)
	  (vector-and-typep object 'BIT-VECTOR))
      T
      nil))

(defun SIMPLE-BIT-VECTOR-P (object)
  (if (bit-vector-p object) T nil))
