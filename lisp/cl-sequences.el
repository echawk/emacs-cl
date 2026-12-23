;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 17, Sequences.

(IN-PACKAGE "EMACS-CL")

;;; System Class SEQUENCE

;;; The standard functions share these parts:
;;;
;;; - sequence-function, item-test, predicate-test and comparison turn
;;;   function designators and the :KEY, :TEST and :TEST-NOT arguments into
;;;   Emacs Lisp functions, which are called without going through FUNCALL.
;;; - check-bounds validates :START and :END.
;;; - scan-sequence visits the elements between two indices, and
;;;   scan-sequences those of several sequences in parallel.
;;; - sequence-from-list makes a sequence of a type that the user specified.

(defun sequence-function (designator)
  "An Emacs Lisp function that calls the function that DESIGNATOR names."
  (cond
    ((or (COMPILED-FUNCTION-P designator) (host-lambda-p designator))
     designator)
    ((INTERPRETED-FUNCTION-P designator)
     (lambda (&rest args) (APPLY designator args)))
    (t
     (sequence-function (designated-function designator)))))

(defun key-function (key)
  "The function for a :KEY argument, or nil if it's the identity."
  (if (or (null key) (eq key 'IDENTITY)
	  (eq key (symbol-function 'IDENTITY)))
      nil
      (sequence-function key)))

(defun designates-p (designator name)
  (or (eq designator name) (eq designator (symbol-function name))))

(defun comparison (test test-not)
  "A function of two arguments for :TEST and :TEST-NOT arguments."
  (cond
    ((and test test-not)
     (ERROR "Both :TEST and :TEST-NOT are supplied."))
    (test-not
     (let ((fn (sequence-function test-not)))
       (lambda (x y) (not (funcall fn x y)))))
    ((null test)
     #'EQL)
    (t
     (sequence-function test))))

(defun compared-by-eq-p (item test test-not)
  "True if :TEST and :TEST-NOT compare ITEM to anything else like EQ."
  (and (null test-not)
       (or (and test (designates-p test 'EQ))
	   (and (or (symbolp item) (fixnump item))
		(or (null test) (designates-p test 'EQL))))))

(defun item-test (item test test-not key)
  "A function that tells whether its argument matches ITEM."
  (let ((key (key-function key)))
    (if (compared-by-eq-p item test test-not)
	(if key
	    (lambda (x) (eq item (funcall key x)))
	    (lambda (x) (eq item x)))
	(let ((fn (comparison test test-not)))
	  (if key
	      (lambda (x) (funcall fn item (funcall key x)))
	      (lambda (x) (funcall fn item x)))))))

(defun predicate-test (predicate key &optional complement)
  "A function that tells whether its argument satisfies PREDICATE, or
doesn't if COMPLEMENT is true."
  (let ((fn (sequence-function predicate))
	(key (key-function key)))
    (cond
      ((and key complement)	(lambda (x) (not (funcall fn (funcall key x)))))
      (key			(lambda (x) (funcall fn (funcall key x))))
      (complement		(lambda (x) (not (funcall fn x))))
      (t			fn))))

(defun check-bounds (start end length)
  "Check the bounding indices of a sequence.  Return the ending one."
  (unless end
    (setq end length))
  (unless (and (integerp end) (<= 0 end length))
    (type-error end (list 'INTEGER 0 length)))
  (unless (and (integerp start) (<= 0 start end))
    (type-error start (list 'INTEGER 0 end)))
  end)

(defun check-count (count)
  "The number of elements a :COUNT argument allows, or nil for no limit."
  (when count
    (unless (integerp count)
      (type-error count '(OR NULL INTEGER)))
    (max count 0)))

(defmacro* do-indices ((index start end from-end) &body body)
  "Evaluate BODY for each INDEX in a range until it's true.  Return that."
  (with-gensyms (result low high)
    `(let ((,low ,start) (,high ,end) (,result nil) ,index)
       (if ,from-end
	   (while (and (not ,result) (< ,low ,high))
	     (setq ,high (1- ,high)
		   ,index ,high
		   ,result (progn ,@body)))
	   (while (and (not ,result) (< ,low ,high))
	     (setq ,index ,low
		   ,result (progn ,@body)
		   ,low (1+ ,low))))
       ,result)))

(defun scan-sequence (fn sequence start end from-end)
  "Call FN with each element of SEQUENCE and its index, until it returns
true.  Return that value.  START and END must be valid."
  (prog1
      (cond
	((consp sequence)
	 (let ((tail (nthcdr start sequence)))
	   (if from-end
	       (let ((elements nil))
		 (dotimes (_ (- end start))
		   (push (pop tail) elements))
		 (do-indices (i start end t)
		   (funcall fn (pop elements) i)))
	       (do-indices (i start end nil)
		 (funcall fn (pop tail) i)))))
	((vector-and-typep sequence 'SIMPLE-VECTOR)
	 (do-indices (i start end from-end)
	   (funcall fn (aref sequence (1+ i)) i)))
	(t
	 (do-indices (i start end from-end)
	   (funcall fn (ROW-MAJOR-AREF sequence i) i))))
    (setq nvals 1 mvals nil)))

(defun sequence-to-list (sequence &optional start end)
  "The elements of SEQUENCE between START and END, in a list that may
share conses with SEQUENCE."
  (cond
    ((and (listp sequence) (memq start '(nil 0)) (null end))
     sequence)
    ((and (null start) (stringp sequence))
     (mapcar #'CODE-CHAR sequence))
    (t
     (setq start (or start 0)
	   end (check-bounds start end (LENGTH sequence)))
     (if (vector-and-typep sequence 'SIMPLE-VECTOR)
	 (append (substring sequence (1+ start) (1+ end)) nil)
	 (let ((result nil))
	   (scan-sequence (lambda (x i) (push x result) nil)
			  sequence start end nil)
	   (nreverse result))))))

(defun scan-sequences (fn sequences)
  "Call FN with the first elements of the SEQUENCES, then with the second
and so on, until it returns true or a sequence ends.  Return FN's value."
  (let ((result nil))
    (if (and sequences (null (rest sequences)))
	(let ((list (sequence-to-list (first sequences))))
	  (while (and list (not result))
	    (setq result (funcall fn (pop list)))))
	(let ((lists (mapcar #'sequence-to-list sequences)))
	  (while (and lists (not (memq nil lists)) (not result))
	    (setq result (apply fn (mapcar #'car lists))
		  lists (mapcar #'cdr lists)))))
    (setq nvals 1 mvals nil)
    result))

;; These are in chapter 5, but belong here.
(defun EVERY (predicate sequence &rest sequences)
  (let ((fn (sequence-function predicate)))
    (if (scan-sequences (lambda (&rest args) (not (apply fn args)))
			(cons sequence sequences))
	nil
	'T)))

(defun SOME (predicate sequence &rest sequences)
  (scan-sequences (sequence-function predicate) (cons sequence sequences)))

(defun vector-from-list (list element-type)
  "A simple vector specialized for the upgraded ELEMENT-TYPE."
  (ecase element-type
    ((T)	(vconcat [SIMPLE-VECTOR] list))
    (CHARACTER	(host-string (mapcar #'CHAR-CODE list)))
    (BIT	(let ((vector (make-bit-vector (length list) 0))
		      (i -1))
		  (dolist (bit list vector)
		    (setf (bref vector (incf i)) bit))))
    ((nil)	(when list
		  (type-error (first list) nil))
		(MAKE-ARRAY 0 (kw ELEMENT-TYPE) nil))))

(defun sequence-type-class (type)
  "LIST if TYPE is a type of lists, or VECTOR and the upgraded element type
if it's a type of vectors."
  ;; Avoid SUBTYPEP for the usual types, because it's slow.
  (case (if (consp type) (first type) type)
    ((LIST CONS NULL)			'(LIST))
    ((STRING SIMPLE-STRING)		'(VECTOR CHARACTER))
    ((BIT-VECTOR SIMPLE-BIT-VECTOR)	'(VECTOR BIT))
    ((SIMPLE-VECTOR)			'(VECTOR T))
    ((VECTOR ARRAY SIMPLE-ARRAY)
     (let ((element-type (if (and (consp type) (rest type))
			     (second type)
			     star)))
       (list 'VECTOR (if (eq element-type star)
			 'T
			 (UPGRADED-ARRAY-ELEMENT-TYPE element-type)))))
    ((OR)
     (let ((class (sequence-type-class (second type))))
       ;; Which one should it be if they differ?
       (dolist (alternative (cddr type) class)
	 (unless (equal (sequence-type-class alternative) class)
	   (not-a-sequence-type type)))))
    (t
     (subtypecase type
       (nil		(not-a-sequence-type type))
       (LIST		'(LIST))
       (STRING		'(VECTOR CHARACTER))
       (BIT-VECTOR	'(VECTOR BIT))
       (VECTOR		'(VECTOR T))
       (T		(not-a-sequence-type type))))))

(defun not-a-sequence-type (type)
  (ERROR 'SIMPLE-TYPE-ERROR
	 (kw DATUM) type
	 (kw EXPECTED-TYPE) '(OR (MEMBER LIST VECTOR) CONS)
	 (kw FORMAT-CONTROL) "~S isn't a recognizable subtype of LIST or VECTOR."
	 (kw FORMAT-ARGUMENTS) (list type)))

(defun check-sequence-type (sequence type)
  "Return SEQUENCE, whose class is right for TYPE, if it's of that type."
  (if (or (memq type '(LIST STRING SIMPLE-STRING VECTOR SIMPLE-VECTOR
		       BIT-VECTOR SIMPLE-BIT-VECTOR))
	  (cl:values (TYPEP sequence type)))
      sequence
      (type-error sequence type)))

(defun sequence-from-list (list type)
  "A sequence of the specified TYPE.  It may be LIST itself."
  (let ((class (sequence-type-class type)))
    (check-sequence-type (if (eq (first class) 'LIST)
			     list
			     (vector-from-list list (second class)))
			 type)))

(defun COPY-SEQ (sequence)
  (cond
    ((listp sequence)
     (copy-sequence sequence))
    ((or (stringp sequence) (bit-vector-p sequence) (SIMPLE-VECTOR-P sequence))
     (copy-sequence sequence))
    ((VECTORP sequence)
     (SUBSEQ sequence 0))
    (t
     (type-error sequence 'SEQUENCE))))

(defun check-index (index sequence)
  (let ((length (LENGTH sequence)))
    (unless (and (integerp index) (<= 0 index) (< index length))
      (type-error index (list 'INTEGER 0 (list length))))))

(defun ELT (sequence index)
  (cond
    ((listp sequence)
     (let ((tail (and (integerp index) (<= 0 index) (nthcdr index sequence))))
       (if (consp tail)
	   (car tail)
	   (check-index index sequence))))
    ((vector-and-typep sequence 'SIMPLE-VECTOR)
     (SVREF sequence index))
    (t
     (check-index index sequence)
     (ROW-MAJOR-AREF sequence index))))

(defun set-elt (sequence index object)
  (cond
    ((listp sequence)
     (let ((tail (and (integerp index) (<= 0 index) (nthcdr index sequence))))
       (if (consp tail)
	   (setcar tail object)
	   (check-index index sequence))))
    (t
     (check-index index sequence)
     (set-row-major-aref sequence index object)))
  object)

(defsetf ELT set-elt)

(DEFSETF ELT set-elt)

(defun set-elements (sequence start end next)
  "Set the elements of SEQUENCE from START to END to successive values of
the function NEXT."
  (if (consp sequence)
      (let ((tail (nthcdr start sequence)))
	(dotimes (_ (- end start))
	  (setcar tail (funcall next))
	  (pop tail)))
      (do-indices (i start end nil)
	(set-row-major-aref sequence i (funcall next))
	nil))
  sequence)

(cl:defun FILL (seq obj &KEY (START 0) END)
  (let ((end (check-bounds START END (LENGTH seq)))
	(i START))
    (cond
      ((vector-and-typep seq 'SIMPLE-VECTOR)
       (while (< i end)
	 (aset seq (setq i (1+ i)) obj))
       seq)
      (t
       (set-elements seq START end (lambda () obj))))))

(cl:defun MAKE-SEQUENCE (type size &KEY (INITIAL-ELEMENT nil element-p))
  (unless (and (integerp size) (<= 0 size))
    (type-error size '(INTEGER 0)))
  (let ((class (sequence-type-class type)))
    (check-sequence-type
     (cond
       ((eq (first class) 'LIST)
	(make-list size INITIAL-ELEMENT))
       ((eq (second class) 'T)
	(make-simple-vector size INITIAL-ELEMENT))
       (element-p
	(MAKE-ARRAY size (kw ELEMENT-TYPE) (second class)
			 (kw INITIAL-ELEMENT) INITIAL-ELEMENT))
       (t
	(MAKE-ARRAY size (kw ELEMENT-TYPE) (second class))))
     type)))

(defun SUBSEQ (seq start &optional end)
  (setq end (check-bounds start end (LENGTH seq)))
  (cond
    ((listp seq)
     (let ((tail (nthcdr start seq)))
       (if (eq end (+ start (length tail)))
	   (copy-sequence tail)
	   (take (- end start) tail))))
    ((stringp seq)
     (substring seq start end))
    ((SIMPLE-VECTOR-P seq)
     (let ((new (substring seq start (1+ end))))
       (aset new 0 'SIMPLE-VECTOR)
       new))
    (t
     (let ((storage (array-own-storage seq)))
       (if (stringp storage)
	   (substring storage start end)
	   (vector-from-list (sequence-to-list seq start end)
			     (ARRAY-ELEMENT-TYPE seq)))))))

(defun set-subseq (seq1 seq2 start &optional end)
  (REPLACE seq1 seq2 (kw START1) start (kw END1) end)
  seq2)

(DEFSETF SUBSEQ (seq1 start &optional end) (seq2)
  `(set-subseq ,seq1 ,seq2 ,start ,end))

(defun MAP (type fn sequence &rest sequences)
  (let ((fn (sequence-function fn))
	(result nil))
    (scan-sequences (if type
			(lambda (&rest args)
			  (push (apply fn args) result)
			  nil)
			(lambda (&rest args)
			  (apply fn args)
			  nil))
		    (cons sequence sequences))
    (when type
      (sequence-from-list (nreverse result) type))))

(defun MAP-INTO (result fn &rest sequences)
  (let* ((fn (sequence-function fn))
	 (vectorp (not (listp result)))
	 (fill-pointer-p (and vectorp (VECTORP result)
			      (ARRAY-HAS-FILL-POINTER-P result)))
	 (size (cond
		 (fill-pointer-p	(ARRAY-TOTAL-SIZE result))
		 (vectorp		(LENGTH result))))
	 (tail result)
	 (i 0)
	 (store (if vectorp
		    (lambda (&rest args)
		      (set-row-major-aref result i (apply fn args))
		      (setq i (1+ i))
		      (eql i size))
		    (lambda (&rest args)
		      (setcar tail (apply fn args))
		      (null (setq tail (cdr tail)))))))
    (unless (or (null result) (eql size 0))
      (if sequences
	  (scan-sequences store sequences)
	  (while (not (funcall store)))))
    (when fill-pointer-p
      (setf (FILL-POINTER result) i))
    (setq nvals 1 mvals nil)
    result))

(cl:defun REDUCE (fn seq &KEY KEY FROM-END (START 0) END
			      (INITIAL-VALUE nil initial-value-p))
  (let* ((fn (sequence-function fn))
	 (key (key-function KEY))
	 (end (check-bounds START END (LENGTH seq)))
	 (result INITIAL-VALUE)
	 (step (if FROM-END
		   (lambda (x) (setq result (funcall fn x result)))
		   (lambda (x) (setq result (funcall fn result x))))))
    (cond
      ((and (eq START end) (not initial-value-p))
	(setq result (funcall fn)))
      ((and (null key) (null FROM-END)
	    (or (consp seq) (vector-and-typep seq 'SIMPLE-VECTOR)))
       (let ((tail (sequence-to-list seq START END))
	     (n (- end START)))
	 (unless initial-value-p
	   (setq result (pop tail)
		 n (1- n)))
	 (while (> n 0)
	   (setq result (funcall fn result (pop tail))
		 n (1- n)))))
      (t
	(scan-sequence (lambda (x i)
			 (when key
			   (setq x (funcall key x)))
			 (if initial-value-p
			     (funcall step x)
			     (setq result x
				   initial-value-p t))
			 nil)
		       seq START end FROM-END)))
    (setq nvals 1 mvals nil)
    result))

(defun count-elements (test seq from-end start end)
  (let ((n 0))
    (scan-sequence (lambda (x i)
		     (when (funcall test x)
		       (setq n (1+ n)))
		     nil)
		   seq start (check-bounds start end (LENGTH seq)) from-end)
    n))

(cl:defun COUNT (obj seq &KEY FROM-END TEST TEST-NOT (START 0) END KEY)
  (count-elements (item-test obj TEST TEST-NOT KEY) seq FROM-END START END))

(cl:defun COUNT-IF (predicate seq &KEY FROM-END (START 0) END KEY)
  (count-elements (predicate-test predicate KEY) seq FROM-END START END))

(cl:defun COUNT-IF-NOT (predicate seq &KEY FROM-END (START 0) END KEY)
  (count-elements (predicate-test predicate KEY t) seq FROM-END START END))

(defun LENGTH (sequence)
  (cond
    ((or (listp sequence)
	 (bit-vector-p sequence)
	 (stringp sequence))
     (length sequence))
    ((SIMPLE-VECTOR-P sequence)
     (1- (length sequence)))
    ((VECTORP sequence)
     (or (and (ARRAY-HAS-FILL-POINTER-P sequence)
	      (FILL-POINTER sequence))
	 (vector-size sequence)))
    (t
     (type-error sequence 'SEQUENCE))))

(defun REVERSE (seq)
  (cond
   ((or (listp seq) (stringp seq))
    (reverse seq))
   ((VECTORP seq)
    (NREVERSE (COPY-SEQ seq)))
   (t
    (type-error seq 'SEQUENCE))))

(defun NREVERSE (seq)
  (cond
    ((listp seq)
     (nreverse seq))
    ;; Swapping characters in place fails in a multibyte string whenever
    ;; it would change a character's byte length, so make a new string.
    ((stringp seq)
     (reverse seq))
    ((VECTORP seq)
     (let ((i 0)
	   (j (1- (LENGTH seq))))
       (while (< i j)
	 (let ((x (ROW-MAJOR-AREF seq i)))
	   (set-row-major-aref seq i (ROW-MAJOR-AREF seq j))
	   (set-row-major-aref seq j x))
	 (setq i (1+ i)
	       j (1- j))))
     seq)
    (t
     (type-error seq 'SEQUENCE))))

(cl:defun SORT (sequence predicate &KEY KEY)
  (let* ((fn (sequence-function predicate))
	 (key (key-function KEY))
	 (length (LENGTH sequence))
	 (less-p (if key
		     (lambda (x y) (funcall fn (funcall key x) (funcall key y)))
		     fn)))
    (prog1
	(if (listp sequence)
	    (sort sequence less-p)
	    (let ((sorted (sort (sequence-to-list sequence) less-p)))
	      (set-elements sequence 0 length (lambda () (pop sorted)))))
      (setq nvals 1 mvals nil))))

;; The host's SORT is stable.
(fset 'STABLE-SORT (symbol-function 'SORT))

(defun find-element (test seq from-end start end)
  (let ((result nil))
    (scan-sequence (lambda (x i)
		     (when (funcall test x)
		       (setq result x)
		       t))
		   seq start (check-bounds start end (LENGTH seq)) from-end)
    result))

(cl:defun FIND (obj seq &KEY FROM-END TEST TEST-NOT (START 0) END KEY)
  (find-element (item-test obj TEST TEST-NOT KEY) seq FROM-END START END))

(cl:defun FIND-IF (predicate seq &KEY FROM-END (START 0) END KEY)
  (find-element (predicate-test predicate KEY) seq FROM-END START END))

(cl:defun FIND-IF-NOT (predicate seq &KEY FROM-END (START 0) END KEY)
  (find-element (predicate-test predicate KEY t) seq FROM-END START END))

(defun element-position (test seq from-end start end)
  (scan-sequence (lambda (x i) (and (funcall test x) i))
		 seq start (check-bounds start end (LENGTH seq)) from-end))

(cl:defun POSITION (obj seq &KEY FROM-END TEST TEST-NOT (START 0) END KEY)
  (element-position (item-test obj TEST TEST-NOT KEY) seq FROM-END START END))

(cl:defun POSITION-IF (predicate seq &KEY FROM-END (START 0) END KEY)
  (element-position (predicate-test predicate KEY) seq FROM-END START END))

(cl:defun POSITION-IF-NOT (predicate seq &KEY FROM-END (START 0) END KEY)
  (element-position (predicate-test predicate KEY t) seq FROM-END START END))

(defun element-comparison (test test-not key)
  "A function that tells whether an element of a sequence matches an
element of another."
  (let ((fn (comparison test test-not))
	(key (key-function key)))
    (if key
	(lambda (x y) (funcall fn (funcall key x) (funcall key y)))
	fn)))

(defun matching-length (match list1 list2)
  "The number of elements at the start of LIST1 that match those of LIST2."
  (let ((n 0))
    (while (and list1 list2 (funcall match (pop list1) (pop list2)))
      (setq n (1+ n)))
    (setq nvals 1 mvals nil)
    n))

(defun search-string (pattern string start end)
  (let ((i (string-search pattern string start)))
    (and i (<= (+ i (length pattern)) end) i)))

(cl:defun SEARCH (seq1 seq2 &KEY FROM-END TEST TEST-NOT KEY
		                 (START1 0) (START2 0) END1 END2)
  (if (and (stringp seq1) (stringp seq2) (fboundp 'string-search)
	   (not (or FROM-END TEST TEST-NOT KEY))
	   ;; The host tells apart strings of bytes and of characters.
	   (or (eq (multibyte-string-p seq1) (multibyte-string-p seq2))
	       (string-match-p "\\`[[:ascii:]]*\\'" seq1)))
      (search-string (substring seq1 START1
				(check-bounds START1 END1 (length seq1)))
		     seq2 START2 (check-bounds START2 END2 (length seq2)))
  (let* ((match (element-comparison TEST TEST-NOT KEY))
	 (pattern (sequence-to-list seq1 START1 END1))
	 (list (sequence-to-list seq2 START2 END2))
	 (length (LENGTH pattern))
	 (last-start (+ START2 (- (LENGTH list) length)))
	 (i START2)
	 (result nil))
    (while (and (<= i last-start) (or FROM-END (null result)))
      (when (eq (matching-length match pattern list) length)
	(setq result i))
      (setq i (1+ i))
      (pop list))
    result)))

(cl:defun MISMATCH (seq1 seq2 &KEY FROM-END TEST TEST-NOT KEY
				   (START1 0) (START2 0) END1 END2)
  (let* ((match (element-comparison TEST TEST-NOT KEY))
	 (list1 (sequence-to-list seq1 START1 END1))
	 (list2 (sequence-to-list seq2 START2 END2))
	 (length1 (length list1))
	 (n (if FROM-END
		(matching-length match (reverse list1) (reverse list2))
		(matching-length match list1 list2))))
    (cond
      ((and (eq n length1) (eq n (length list2)))	nil)
      (FROM-END						(+ START1 (- length1 n)))
      (t						(+ START1 n)))))

(cl:defun REPLACE (seq1 seq2 &KEY (START1 0) (START2 0) END1 END2)
  (setq END1 (check-bounds START1 END1 (LENGTH seq1))
	END2 (check-bounds START2 END2 (LENGTH seq2)))
  (let ((n (min (- END1 START1) (- END2 START2))))
    (cond
      ((and (not (eq seq1 seq2))
	    (or (and (stringp seq1) (stringp seq2))
		(and (vector-and-typep seq1 'SIMPLE-VECTOR)
		     (vector-and-typep seq2 'SIMPLE-VECTOR)
		     ;; The first element is a tag.
		     (setq START1 (1+ START1)
			   START2 (1+ START2)))))
	(while (< 0 n)
	  (aset seq1 START1 (aref seq2 START2))
	  (setq START1 (1+ START1)
		START2 (1+ START2)
		n (1- n))))
      (t
	(let ((list (sequence-to-list seq2 START2 (+ START2 n))))
	  ;; The regions may overlap.
	  (when (and (consp seq2) (eq seq1 seq2))
	    (setq list (copy-sequence list)))
	  (set-elements seq1 START1 (+ START1 n) (lambda () (pop list)))))))
  seq1)

(defun substitute-elements (new test seq start end count from-end)
  "Replace elements of SEQ in place."
  (setq end (check-bounds start end (LENGTH seq))
	count (check-count count))
  (let ((tails nil))
    (when (consp seq)
      (let ((tail (nthcdr start seq)))
	(if from-end
	    (dotimes (_ (- end start))
	      (push tail tails)
	      (pop tail))
	    (setq tails tail))))
    (unless (eql count 0)
      (scan-sequence (lambda (x i)
		       (prog1
			   (when (funcall test x)
			     (cond
			       ((not (consp seq))
				(set-row-major-aref seq i new))
			       (from-end
				(setcar (car tails) new))
			       (t
				(setcar tails new)))
			     (and count
				  (eq 0 (setq count (1- count)))))
			 (pop tails)))
		     seq start end from-end)))
  seq)

(cl:defun NSUBSTITUTE (new old seq &KEY FROM-END TEST TEST-NOT (START 0) END
					COUNT KEY)
  (substitute-elements new (item-test old TEST TEST-NOT KEY) seq
		       START END COUNT FROM-END))

(cl:defun NSUBSTITUTE-IF (new predicate seq &KEY FROM-END (START 0) END COUNT
						 KEY)
  (substitute-elements new (predicate-test predicate KEY) seq
		       START END COUNT FROM-END))

(cl:defun NSUBSTITUTE-IF-NOT (new predicate seq &KEY FROM-END (START 0) END
						     COUNT KEY)
  (substitute-elements new (predicate-test predicate KEY t) seq
		       START END COUNT FROM-END))

(cl:defun SUBSTITUTE (new old seq &KEY FROM-END TEST TEST-NOT (START 0) END
				       COUNT KEY)
  (substitute-elements new (item-test old TEST TEST-NOT KEY) (COPY-SEQ seq)
		       START END COUNT FROM-END))

(cl:defun SUBSTITUTE-IF (new predicate seq &KEY FROM-END (START 0) END COUNT
						KEY)
  (substitute-elements new (predicate-test predicate KEY) (COPY-SEQ seq)
		       START END COUNT FROM-END))

(cl:defun SUBSTITUTE-IF-NOT (new predicate seq &KEY FROM-END (START 0) END
						    COUNT KEY)
  (substitute-elements new (predicate-test predicate KEY t) (COPY-SEQ seq)
		       START END COUNT FROM-END))

(defun CONCATENATE (type &rest sequences)
  (or (and (memq type '(STRING SIMPLE-STRING))
	   (every (lambda (sequence)
		    (and (stringp sequence)
			 (or (multibyte-string-p sequence)
			     (ascii-string-p sequence))))
		  sequences)
	   (apply #'concat sequences))
      (concatenate-lists type sequences)))

(defun concatenate-lists (type sequences)
  (sequence-from-list (apply #'append
			     (nconc (mapcar (lambda (seq)
					      (if (consp seq)
						  seq
						  (sequence-to-list seq)))
					    sequences)
				    (list nil)))
		      type))

(cl:defun MERGE (type seq1 seq2 predicate &KEY KEY)
  (let* ((fn (sequence-function predicate))
	 (key (key-function KEY))
	 (list1 (sequence-to-list seq1))
	 (list2 (sequence-to-list seq2))
	 (result nil))
    (while (and list1 list2)
      (push (if (if key
		    (funcall fn (funcall key (car list2))
			        (funcall key (car list1)))
		    (funcall fn (car list2) (car list1)))
		(pop list2)
		(pop list1))
	    result))
    ;; Copy the rest of the lists, in case the caller modifies them.
    (setq result (nconc (nreverse result)
			(copy-sequence list1) (copy-sequence list2)))
    (setq nvals 1 mvals nil)
    (sequence-from-list result type)))

(defun remove-elements (test seq start end count from-end)
  (let* ((list (sequence-to-list seq))
	 (length (length list))
	 (i 0)
	 (kept nil))
    (setq end (check-bounds start end length)
	  count (check-count count)
	  from-end (and count from-end))
    (when from-end
      (setq list (reverse list))
      (psetq start (- length end)
	     end (- length start)))
    (while list
      (let ((x (pop list)))
	(if (and (<= start i) (< i end)
		 (not (eq count 0))
		 (funcall test x))
	    (when count
	      (setq count (1- count)))
	    (push x kept)))
      (setq i (1+ i)))
    (setq nvals 1 mvals nil)
    (unless from-end
      (setq kept (nreverse kept)))
    (cond
      ((listp seq)			kept)
      ;; Nothing was removed.
      ((eq (length kept) length)	seq)
      (t				(vector-from-list
					 kept (ARRAY-ELEMENT-TYPE seq))))))

(cl:defun REMOVE (obj seq &KEY FROM-END TEST TEST-NOT (START 0) END COUNT KEY)
  (remove-elements (item-test obj TEST TEST-NOT KEY) seq
		   START END COUNT FROM-END))

(cl:defun REMOVE-IF (predicate seq &KEY FROM-END (START 0) END COUNT KEY)
  (remove-elements (predicate-test predicate KEY) seq
		   START END COUNT FROM-END))

(cl:defun REMOVE-IF-NOT (predicate seq &KEY FROM-END (START 0) END COUNT KEY)
  (remove-elements (predicate-test predicate KEY t) seq
		   START END COUNT FROM-END))

(defun delete-elements (test seq start end count from-end)
  (if (or (atom seq) (and count from-end))
      (remove-elements test seq start end count from-end)
      (setq end (check-bounds start end (length seq))
	    count (check-count count))
      (let* ((head (cons nil seq))
	     (last (nthcdr start head)))
	(dotimes (_ (- end start))
	  (cond
	    ((and (not (eq count 0))
		  (funcall test (cadr last)))
	     (setcdr last (cddr last))
	     (when count
	       (setq count (1- count))))
	    (t
	     (pop last))))
	(setq nvals 1 mvals nil)
	(cdr head))))

(cl:defun DELETE (obj seq &KEY FROM-END TEST TEST-NOT (START 0) END COUNT KEY)
  (delete-elements (item-test obj TEST TEST-NOT KEY) seq
		   START END COUNT FROM-END))

(cl:defun DELETE-IF (predicate seq &KEY FROM-END (START 0) END COUNT KEY)
  (delete-elements (predicate-test predicate KEY) seq
		   START END COUNT FROM-END))

(cl:defun DELETE-IF-NOT (predicate seq &KEY FROM-END (START 0) END COUNT KEY)
  (delete-elements (predicate-test predicate KEY t) seq
		   START END COUNT FROM-END))

(cl:defun REMOVE-DUPLICATES (seq &KEY FROM-END TEST TEST-NOT (START 0) END KEY)
  (let* ((list (sequence-to-list seq))
	 (length (length list))
	 (end (check-bounds START END length))
	 (fn (comparison TEST TEST-NOT))
	 (key (key-function KEY))
	 (keys (sequence-to-list list START end))
	 (kept nil)
	 (i 0))
    (when key
      (setq keys (mapcar key keys)))
    ;; An element is removed when it matches one of those still in KEYS.
    ;; The test's first argument is the element that comes first in SEQ.
    (when FROM-END
      (setq list (reverse list)
	    keys (reverse keys))
      (psetq START (- length end)
	     end (- length START)))
    (dolist (x list)
      (unless (and (<= START i) (< i end)
		   (let ((item (pop keys)))
		     (if (compared-by-eq-p item TEST TEST-NOT)
			 (memq item keys)
			 (let ((tail keys))
			   (while (and tail
				       (not (if FROM-END
						(funcall fn (car tail) item)
						(funcall fn item (car tail)))))
			     (pop tail))
			   tail))))
	(push x kept))
      (setq i (1+ i)))
    (setq nvals 1 mvals nil)
    (unless FROM-END
      (setq kept (nreverse kept)))
    (cond
      ((listp seq)			kept)
      ((eq (length kept) length)	seq)
      (t				(vector-from-list
					 kept (ARRAY-ELEMENT-TYPE seq))))))

(fset 'DELETE-DUPLICATES (symbol-function 'REMOVE-DUPLICATES))



(defmacro* dovector ((var vector &optional result) &body body)
  (with-gensyms (i len vec)
    `(let* (,var (,i 0) (,vec ,vector) (,len (LENGTH ,vec)))
       (while (< ,i ,len)
	 (setq ,var (AREF ,vec ,i))
	 ,@body
	 (incf ,i))
       ,result)))

(defmacro* dosequence ((var sequence &optional result) &body body)
  (let ((seq (gensym)))
    `(let ((,seq ,sequence))
       (if (listp ,seq)
	   (dolist (,var ,seq ,result) ,@body)
	   (dovector (,var ,seq ,result) ,@body)))))
