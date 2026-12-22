;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 22, Printer.

;;; This file prints objects and detects circularity.  Pretty printing comes
;;; from Inravina, which is loaded when something first needs it: see
;;; printing-library-call and contrib/printing-emcl.lisp.  FORMAT and
;;; FORMATTER are defined in cl-format.el.

(IN-PACKAGE "EMACS-CL")

(DEFVAR *PRINT-ARRAY* T)

(DEFVAR *PRINT-BASE* 10)

(DEFVAR *PRINT-RADIX* nil)

(DEFVAR *PRINT-CASE* (kw UPCASE))

(DEFVAR *PRINT-CIRCLE* nil)

(DEFVAR *PRINT-ESCAPE* T)

(DEFVAR *PRINT-GENSYM* T)

(DEFVAR *PRINT-LEVEL* nil)

(DEFVAR *PRINT-LENGTH* nil)

(DEFVAR *PRINT-LINES* nil)

(DEFVAR *PRINT-MISER-WIDTH* nil)

(DEFVAR *PRINT-PRETTY* nil)

(DEFVAR *PRINT-READABLY* nil)

(DEFVAR *PRINT-RIGHT-MARGIN* nil)

;;; PRINT-NOT-READABLE and PRINT-NOT-READABLE-OBJECT defined in
;;; cl-conditions.el.



;;; Pretty printing ----------------------------------------

(defvar *printing-library-functions* (make-hash-table :test #'equal))

(defun printing-library-call (name &rest arguments)
  "Call the function NAME in contrib/printing-emcl.lisp."
  (APPLY (or (gethash name *printing-library-functions*)
	     (progn
	       (emacs-cl-require-printing)
	       (puthash name
			(FDEFINITION (FIND-SYMBOL name "EMACS-CL-PRINTING"))
			*printing-library-functions*)))
	 arguments))

(defun printing-library-loaded-p ()
  (> (hash-table-count *printing-library-functions*) 0))

;;; A table without contents stands for the standard one.  It takes its
;;; contents from the library when they are first needed.
(DEFSTRUCT (pprint-dispatch-table (:constructor mk-pprint-table (contents))
				  (:conc-name pprint-table-)
				  (:predicate pprint-table-p)
				  (:copier nil))
  contents)

(defvar *initial-pprint-dispatch* (mk-pprint-table nil))

(DEFVAR *PRINT-PPRINT-DISPATCH* (mk-pprint-table nil))

(defun check-pprint-table (table)
  (unless (pprint-table-p table)
    (type-error table 'pprint-dispatch-table)))

(defun pprint-library-table (table)
  (or (pprint-table-contents table)
      (setf (pprint-table-contents table)
	    (printing-library-call "MAKE-TABLE"))))

(defun* COPY-PPRINT-DISPATCH (&optional (table *PRINT-PPRINT-DISPATCH*))
  (unless table
    (setq table *initial-pprint-dispatch*))
  (check-pprint-table table)
  (let ((contents (pprint-table-contents table)))
    (mk-pprint-table (and contents
			  (printing-library-call "COPY-TABLE" contents)))))

(defun standard-pprint-atom-p (object table)
  "Whether TABLE is unmodified and thus has no entry for the atom OBJECT."
  (and (null (pprint-table-contents table))
       (or (symbolp object) (numberp object) (stringp object)
	   (and (vectorp object)
		(memq (aref object 0)
		      '(CHARACTER RATIO COMPLEX STRING BIT-VECTOR PATHNAME))))))

(defun* PPRINT-DISPATCH (object &optional (table *PRINT-PPRINT-DISPATCH*))
  (unless table
    (setq table *initial-pprint-dispatch*))
  (check-pprint-table table)
  (if (standard-pprint-atom-p object table)
      (cl:values (lambda (stream object) (PRINT-OBJECT object stream)) nil)
      (printing-library-call "DISPATCH" object (pprint-library-table table))))

(defun* SET-PPRINT-DISPATCH (type fn
			     &optional (priority 0)
				       (table *PRINT-PPRINT-DISPATCH*))
  (check-pprint-table table)
  (unless (REALP priority)
    (type-error priority 'REAL))
  (printing-library-call "SET-DISPATCH" (pprint-library-table table)
			 type fn priority)
  (cl:values nil))

(defun PPRINT-NEWLINE (kind &optional stream)
  (let ((kinds (list (kw LINEAR) (kw FILL) (kw MISER) (kw MANDATORY))))
    (unless (memq kind kinds)
      (type-error kind (cons 'MEMBER kinds))))
  (when (and *PRINT-PRETTY* (printing-library-loaded-p))
    (printing-library-call "NEWLINE" kind (output-stream stream)))
  (cl:values nil))

(defun PPRINT-INDENT (relative-to n &optional stream)
  (unless (memq relative-to (list (kw BLOCK) (kw CURRENT)))
    (type-error relative-to (list 'MEMBER (kw BLOCK) (kw CURRENT))))
  (unless (REALP n)
    (type-error n 'REAL))
  (when (and *PRINT-PRETTY* (printing-library-loaded-p))
    (printing-library-call "INDENT" relative-to n (output-stream stream)))
  (cl:values nil))

(defun PPRINT-TAB (kind column increment &optional stream)
  (let ((kinds (list (kw LINE) (kw SECTION)
		     (kw LINE-RELATIVE) (kw SECTION-RELATIVE))))
    (unless (memq kind kinds)
      (type-error kind (cons 'MEMBER kinds))))
  (when (and *PRINT-PRETTY* (printing-library-loaded-p))
    (printing-library-call "TAB" kind column increment (output-stream stream)))
  (cl:values nil))

(defun* PPRINT-FILL (stream object &optional (colon-p T) at-sign-p)
  (printing-library-call "FILL-LIST" (output-stream stream) object
			 colon-p at-sign-p)
  (cl:values nil))

(defun* PPRINT-LINEAR (stream object &optional (colon-p T) at-sign-p)
  (printing-library-call "LINEAR-LIST" (output-stream stream) object
			 colon-p at-sign-p)
  (cl:values nil))

(defun* PPRINT-TABULAR (stream object
			  &optional (colon-p T) at-sign-p (tab-size 16))
  (printing-library-call "TABULAR-LIST" (output-stream stream) object
			 colon-p at-sign-p tab-size)
  (cl:values nil))

(defun pprint-logical-block (stream object function prefix per-line-prefix-p
			     suffix)
  (printing-library-call "LOGICAL-BLOCK" (output-stream stream) object function
			 prefix per-line-prefix-p suffix)
  (cl:values nil))

(cl:defmacro PPRINT-LOGICAL-BLOCK ((stream object &rest keys) &body body)
  (apply #'expand-pprint-logical-block stream object body keys))

(cl:defun expand-pprint-logical-block
    (stream object body &KEY (PREFIX "" prefix-p)
			     (PER-LINE-PREFIX "" per-line-prefix-p)
			     (SUFFIX ""))
  (when (and prefix-p per-line-prefix-p)
    (ERROR 'PROGRAM-ERROR))
  (unless (symbolp stream)
    (type-error stream 'SYMBOL))
  (with-gensyms (exit pop more)
    `(pprint-logical-block
      ,stream ,object
      (LAMBDA (,(case stream
		  ((nil)	'*STANDARD-OUTPUT*)
		  ((T)		'*TERMINAL-IO*)
		  (t		stream))
	       ,exit ,pop ,more)
	(DECLARE (IGNORABLE ,exit ,pop ,more))
	(MACROLET ((PPRINT-EXIT-IF-LIST-EXHAUSTED ()
		     (QUOTE (FUNCALL ,exit)))
		   (PPRINT-POP ()
		     (QUOTE (FUNCALL ,pop))))
	  (BLOCK nil ,@body)))
      ,(if per-line-prefix-p PER-LINE-PREFIX PREFIX)
      ,(if per-line-prefix-p 'T nil)
      ,SUFFIX)))

(cl:defmacro PPRINT-EXIT-IF-LIST-EXHAUSTED ()
  (ERROR "PPRINT-EXIT-IF-LIST-EXHAUSTED used outside PPRINT-LOGICAL-BLOCK."))

(cl:defmacro PPRINT-POP ()
  (ERROR "PPRINT-POP used outside PPRINT-LOGICAL-BLOCK."))



;;; Circularity ----------------------------------------

;; Every object met so far while printing under *PRINT-CIRCLE*.  The first of
;; two passes maps an object to nil, and to T when it meets it again.  The
;; second pass replaces T with the number in the label.
(defvar *print-circle-table* nil)

;; The number of the last label, or nil during the first pass.
(defvar *print-circle-counter* nil)

(defun uniquely-printed-p (object)
  (or (null object)
      (NUMBERP object)
      (CHARACTERP object)
      (and (symbolp object) (SYMBOL-PACKAGE object) t)))

(defun handle-circle (object stream function)
  "Call FUNCTION to print OBJECT, with a label or as a reference if needed."
  (cond
    ((or (not *PRINT-CIRCLE*) (uniquely-printed-p object))
     (FUNCALL function object stream))
    ((null *print-circle-table*)
     (let ((*print-circle-table* (make-hash-table :test #'eq))
	   (*print-circle-counter* nil))
       (let ((null-stream (MAKE-BROADCAST-STREAM)))
	 (puthash object nil *print-circle-table*)
	 (FUNCALL function object null-stream))
       (setq *print-circle-counter* 0)
       (handle-circle object stream function)))
    ((null *print-circle-counter*)
     (if (eq (gethash object *print-circle-table* unbound) unbound)
	 (progn
	   (puthash object nil *print-circle-table*)
	   (FUNCALL function object stream))
	 (puthash object T *print-circle-table*)))
    (t
     (let ((mark (gethash object *print-circle-table*)))
       (cond
	 ((integerp mark)
	  (WRITE-STRING (format "#%d#" mark) stream))
	 (mark
	  (puthash object (incf *print-circle-counter*) *print-circle-table*)
	  (WRITE-STRING (format "#%d=" *print-circle-counter*) stream)
	  (FUNCALL function object stream))
	 (t
	  (FUNCALL function object stream)))))))

(defun circle-check (object)
  "Whether the list tail OBJECT must be printed after a dot, to be labeled."
  (cond
    ((or (null *print-circle-table*)
	 (not *PRINT-CIRCLE*)
	 (uniquely-printed-p object))
     nil)
    (*print-circle-counter*
     (and (gethash object *print-circle-table*) T))
    (t
     (if (eq (gethash object *print-circle-table* unbound) unbound)
	 (progn (puthash object nil *print-circle-table*) nil)
	 (puthash object T *print-circle-table*)))))

(defun circle-detection-p ()
  (and *print-circle-table* (null *print-circle-counter*) T))



;;; Printing objects ----------------------------------------

(defun write-object (object stream)
  (cond
    ((and *PRINT-PRETTY*
	  (not (and *PRINT-PPRINT-DISPATCH*
		    (standard-pprint-atom-p object *PRINT-PPRINT-DISPATCH*))))
     (MULTIPLE-VALUE-BIND (function found) (PPRINT-DISPATCH object)
       (if found
	   (FUNCALL function stream object)
	   (handle-circle object stream (symbol-function 'PRINT-OBJECT)))))
    (*PRINT-CIRCLE*
     (handle-circle object stream (symbol-function 'PRINT-OBJECT)))
    (t
     (PRINT-OBJECT object stream))))

(defun printer-escaping-p ()
  (or *PRINT-READABLY* *PRINT-ESCAPE*))

(defun print-level-reached-p ()
  (and *PRINT-LEVEL* (not *PRINT-READABLY*) (cl:<= *PRINT-LEVEL* 0)))

(defmacro* with-print-level ((stream) &body body)
  "Print a # if the level is reached, else run BODY one level deeper."
  `(if (print-level-reached-p)
       (WRITE-CHAR (ch 35) ,stream)
       (let ((*PRINT-LEVEL* (and *PRINT-LEVEL* (binary- *PRINT-LEVEL* 1))))
	 ,@body)))

(defun print-length-limit ()
  (and (not *PRINT-READABLY*) (integerp *PRINT-LENGTH*) *PRINT-LENGTH*))

(defun print-not-readable (object)
  (ERROR 'PRINT-NOT-READABLE (kw OBJECT) object))

(defun print-unreadably (object stream)
  (print-unreadable-object object stream nil (kw TYPE) t (kw IDENTITY) t))

(defun built-in-print-object (object stream)
  (cond
    ((INTEGERP object)
     (print-integer object stream *PRINT-BASE* *PRINT-RADIX*))
    ((floatp object)
     (print-float object stream))
    ((symbolp object)
     (print-symbol object stream))
    ((CHARACTERP object)
     (cond
       ((printer-escaping-p)
	(WRITE-STRING "#\\" stream)
	(WRITE-STRING (or (and (not (ch= object 32)) (CHAR-NAME object))
			  (string (CHAR-CODE object)))
		      stream))
       (t
	(WRITE-CHAR object stream))))
    ((consp object)
     (print-cons object stream))
    ((FUNCTIONP object)
     (PRINT-UNREADABLE-OBJECT (object stream (kw TYPE) t (kw IDENTITY) t)
       (let ((name (function-name object))
	     (*PRINT-ESCAPE* nil))
	 (when name
	   (write-object name stream)))))
    ((ratiop object)
     (when *PRINT-RADIX*
       (print-radix-prefix *PRINT-BASE* t stream))
     (print-integer (NUMERATOR object) stream *PRINT-BASE*)
     (WRITE-CHAR (ch 47) stream)
     (print-integer (DENOMINATOR object) stream *PRINT-BASE*))
    ((COMPLEXP object)
     (WRITE-STRING "#C(" stream)
     (write-object (REALPART object) stream)
     (WRITE-CHAR (ch 32) stream)
     (write-object (IMAGPART object) stream)
     (WRITE-CHAR (ch 41) stream))
    ((BIT-VECTOR-P object)
     (cond
       ((or *PRINT-ARRAY* *PRINT-READABLY*)
	(WRITE-STRING "#*" stream)
	(dotimes (i (LENGTH object))
	  (WRITE-CHAR (if (eq (AREF object i) 0) (ch 48) (ch 49)) stream)))
       (t
	(print-unreadably object stream))))
    ((STRINGP object)
     (cond
       ((printer-escaping-p)
	(WRITE-CHAR (ch 34) stream)
	(print-escaped (el-string object) "[\"\\]" stream)
	(WRITE-CHAR (ch 34) stream))
       (t
	(WRITE-STRING object stream))))
    ((VECTORP object)
     (if (or *PRINT-ARRAY* *PRINT-READABLY*)
	 (print-vector object stream)
	 (print-unreadably object stream)))
    ((ARRAYP object)
     (if (or *PRINT-ARRAY* *PRINT-READABLY*)
	 (print-array object stream)
	 (print-unreadably object stream)))
    ((PACKAGEP object)
     (PRINT-UNREADABLE-OBJECT (object stream (kw TYPE) t)
       (PRIN1 (PACKAGE-NAME object) stream)))
    ((TYPEP object 'FILE-STREAM)
     (PRINT-UNREADABLE-OBJECT (object stream (kw TYPE) t (kw IDENTITY) t)
       (PRIN1 (FILE-STREAM-filename object) stream)))
    ((or (READTABLEP object) (STREAMP object) (TYPEP object 'CONDITION)
	 (pprint-table-p object))
     (print-unreadably object stream))
    ((restartp object)
     (let ((report (RESTART-report-function object)))
       (if (and report (not *PRINT-ESCAPE*))
           (FUNCALL report stream)
         (PRINT-UNREADABLE-OBJECT (object stream (kw TYPE) t (kw IDENTITY) t)
           (PRIN1 (RESTART-NAME object) stream)))))
    ((PATHNAMEP object)
     (let ((name (NAMESTRING object)))
       (cond
	 ((printer-escaping-p)
	  (when (and *PRINT-READABLY* (not (EQUAL (PATHNAME name) object)))
	    (print-not-readable object))
	  (WRITE-STRING "#P" stream)
	  (built-in-print-object name stream))
	 (t
	  (WRITE-STRING name stream)))))
    ((RANDOM-STATE-P object)
     (cond
       ((not *PRINT-READABLY*)
	(print-unreadably object stream))
       (*READ-EVAL*
	(WRITE-STRING "#." stream)
	(write-object (cons 'vector (mapcar (lambda (x) (list 'QUOTE x)) object))
		      stream))
       (t
	(print-not-readable object))))
    ((structurep object)
     (print-structure object stream))
    ((classp object)
     (PRINT-UNREADABLE-OBJECT (object stream (kw TYPE) t)
       (PRIN1 (class-name object) stream)))
    (t
     ;; CLOS instances are handled by closette's own PRINT-OBJECT methods,
     ;; which fall back to this function (via the T-specialized method)
     ;; only for non-CLOS objects not already matched above.
     (print-unreadably object stream)))
  (cl:values object))

;;; A plain fallback so printing works during bootstrap, before closette
;;; (loaded at the end of load-cl.el) redefines PRINT-OBJECT as a true
;;; generic function with this as its T-specialized method.
(defun PRINT-OBJECT (object stream)
  (built-in-print-object object stream))

(defun print-escaped (string regexp stream)
  "Print STRING with a backslash before each character matching REGEXP."
  (WRITE-STRING (replace-regexp-in-string regexp "\\\\\\&" string t) stream))

(defun print-cons (object stream)
  (with-print-level (stream)
    (let ((limit (print-length-limit))
	  (n 0)
	  (more t))
      (WRITE-CHAR (ch 40) stream)
      (while more
	(cond
	  ((and limit (>= n limit))
	   (WRITE-STRING "..." stream)
	   (setq more nil))
	  (t
	   (write-object (car object) stream)
	   (incf n)
	   (setq object (cdr object))
	   (cond
	     ((null object)
	      (setq more nil))
	     ((or (atom object) (circle-check object))
	      (WRITE-STRING " . " stream)
	      (write-object object stream)
	      (setq more nil))
	     (t
	      (WRITE-CHAR (ch 32) stream))))))
      (WRITE-CHAR (ch 41) stream))))

(defun print-elements (length function stream)
  "Print LENGTH elements in parentheses.  FUNCTION prints one, given its index."
  (let ((limit (print-length-limit))
	(i 0))
    (WRITE-CHAR (ch 40) stream)
    (while (< i length)
      (when (> i 0)
	(WRITE-CHAR (ch 32) stream))
      (if (and limit (>= i limit))
	  (progn
	    (WRITE-STRING "..." stream)
	    (setq i length))
	  (funcall function i)
	  (incf i)))
    (WRITE-CHAR (ch 41) stream)))

(defun print-vector (vector stream)
  (with-print-level (stream)
    (WRITE-CHAR (ch 35) stream)
    (print-elements (LENGTH vector)
		    (lambda (i) (write-object (AREF vector i) stream))
		    stream)))

(defun print-array (array stream)
  (let ((dims (ARRAY-DIMENSIONS array)))
    (cond
      ;; #nA doesn't tell the dimensions after a zero, or the element type.
      ((and *PRINT-READABLY*
	    (or (memq 0 (butlast dims))
		(not (eq (ARRAY-ELEMENT-TYPE array) 'T))))
       (unless *READ-EVAL*
	 (print-not-readable array))
       (WRITE-STRING "#." stream)
       (write-object
	(list 'MAKE-ARRAY (list 'QUOTE dims)
	      (kw ELEMENT-TYPE) (list 'QUOTE (ARRAY-ELEMENT-TYPE array))
	      (kw INITIAL-CONTENTS)
	      (list 'QUOTE (array-contents-list array dims nil)))
	stream))
      (t
       (with-print-level (stream)
	 (WRITE-STRING (format "#%dA" (length dims)) stream)
	 (let ((*PRINT-LEVEL* (and *PRINT-LEVEL* (1+ *PRINT-LEVEL*))))
	   (print-array-elements array stream dims nil)))))))

(defun array-contents-list (array dims indices)
  (if (null dims)
      (apply #'AREF array (reverse indices))
      (let ((contents nil))
	(dotimes (i (first dims))
	  (push (array-contents-list array (rest dims) (cons i indices))
		contents))
	(nreverse contents))))

(defun print-array-elements (array stream dims indices)
  (if (null dims)
      (write-object (apply #'AREF array (reverse indices)) stream)
      (with-print-level (stream)
	(print-elements (first dims)
			(lambda (i)
			  (print-array-elements array stream (rest dims)
						(cons i indices)))
			stream))))

(defun print-structure (object stream)
  (with-print-level (stream)
    (let ((limit (print-length-limit))
	  (index 0))
      (WRITE-STRING "#S(" stream)
      (write-object (aref object 0) stream)
      (catch 'print-length
	(dolist (slot (struct-slots (aref object 0)))
	  (WRITE-CHAR (ch 32) stream)
	  (when (and limit (>= index limit))
	    (WRITE-STRING "..." stream)
	    (throw 'print-length nil))
	  (let ((*PRINT-ESCAPE* T))
	    (print-symbol (keyword (SYMBOL-NAME (first slot))) stream))
	  (WRITE-CHAR (ch 32) stream)
	  (write-object (aref object (incf index)) stream)))
      (WRITE-CHAR (ch 41) stream))))

(defvar *object-identities* (make-hash-table :test #'eq :weakness t))

(defvar *identity-counter* 12345)

(defun object-identity (object)
  ;; TODO: Perhaps flush a non-weak hash table occasionally.
  (or (gethash object *object-identities*)
      (setf (gethash object *object-identities*) (incf *identity-counter*))))

(defmacro* PRINT-UNREADABLE-OBJECT ((object stream &rest keys) &body body)
  `(print-unreadable-object ,object ,stream
			    ,(when body `(lambda () ,@body)) ,@keys))

(cl:defmacro PRINT-UNREADABLE-OBJECT ((object stream &rest keys) &body body)
  `(print-unreadable-object ,object ,stream
			    ,(when body `(LAMBDA () ,@body)) ,@keys))

(cl:defun print-unreadable-object (object stream fn &KEY TYPE IDENTITY)
  (when *PRINT-READABLY*
    (print-not-readable object))
  (setq stream (output-stream stream))
  (WRITE-STRING "#<" stream)
  (when TYPE
    (let ((*PRINT-CIRCLE* nil)
	  (*PRINT-LENGTH* nil)
	  (*PRINT-LEVEL* nil)
	  (*PRINT-PRETTY* nil)
	  (*PRINT-ESCAPE* T))
      (write-object (TYPE-OF object) stream))
    (WRITE-CHAR (ch 32) stream))
  (when fn
    (FUNCALL fn))
  (when IDENTITY
    (when (or fn (not TYPE))
      (WRITE-CHAR (ch 32) stream))
    (WRITE-STRING (format "{%d}" (object-identity object)) stream))
  (WRITE-CHAR (ch 62) stream)
  (cl:values nil))



;;; Symbols ----------------------------------------

(defun print-symbol (symbol stream)
  ;; Readable output has to suit the standard readtable.
  (let ((*READTABLE* (if *PRINT-READABLY* *standard-readtable* *READTABLE*))
	(name (SYMBOL-NAME symbol)))
    (cond
      ((printer-escaping-p)
       (print-symbol-prefix symbol stream)
       (print-symbol-name name stream))
      (t
       (WRITE-STRING (symbol-name-in-print-case name) stream)))))

(defun external-symbol-p (symbol)
  (eq (NTH-VALUE 1 (FIND-SYMBOL (SYMBOL-NAME symbol) (SYMBOL-PACKAGE symbol)))
      kw:EXTERNAL))

(defun print-symbol-prefix (symbol stream)
  (cond
    ((eq (SYMBOL-PACKAGE symbol) *keyword-package*)
     (WRITE-STRING ":" stream))
    ((null (SYMBOL-PACKAGE symbol))
     (when (or *PRINT-GENSYM* *PRINT-READABLY*)
       (WRITE-STRING "#:" stream)))
    ((MULTIPLE-VALUE-BIND (found status)
	 (FIND-SYMBOL (SYMBOL-NAME symbol) *PACKAGE*)
       (and status (eq found symbol))))
    (t
     (let* ((home (SYMBOL-PACKAGE symbol))
            (nicknames (gethash *PACKAGE* *package-local-nicknames*))
            (nickname (or (rassq home nicknames)
                          (find-if (lambda (entry) (gethash symbol (package-exported (cdr entry))))
                                   nicknames))))
       (print-symbol-name (or (car nickname) (PACKAGE-NAME home)) stream)
       (WRITE-STRING (if (if nickname
                             (eq (NTH-VALUE 1 (find-present-symbol (SYMBOL-NAME symbol)
                                                                   (cdr nickname)))
                                 kw:EXTERNAL)
                           (external-symbol-p symbol))
                         ":" "::")
                     stream)))))

(defun print-symbol-name (name stream)
  (cond
    ((symbol-name-needs-escape-p name)
     (WRITE-CHAR (ch 124) stream)
     (print-escaped name "[|\\]" stream)
     (WRITE-CHAR (ch 124) stream))
    (t
     (WRITE-STRING (symbol-name-in-print-case name) stream))))

(defun symbol-name-needs-escape-p (name)
  "Whether NAME reads as something else than itself without an escape."
  (or (equal name "")
      (string-match-p "\\`\\.+\\'" name)
      (potential-number-name-p name)
      (let* ((case (READTABLE-CASE *READTABLE*))
	     (upcasep (eq case (kw UPCASE)))
	     (downcasep (eq case (kw DOWNCASE))))
	(some (lambda (code)
		(let ((char (cl-char code)))
		  (or (not (memq (char-syntx char)
				 '(:constituent :non-terminating-macro)))
		      (memq code '(58 127))
		      (and (<= code 32) (memq code '(8 9 10 12 13 32)))
		      (and upcasep (LOWER-CASE-P char))
		      (and downcasep (UPPER-CASE-P char)))))
	      name))
      ;; Only the first character can start a macro in the middle of a token.
      (eq (char-syntx (cl-char (aref name 0))) :non-terminating-macro)))

(defun potential-number-name-p (name)
  "Whether NAME has the syntax of a potential number, in either radix."
  (let ((case-fold-search nil)
	(base (max *PRINT-BASE* *READ-BASE*)))
    (if (= base 10)
	(and (string-match-p "\\`[-+.^_0-9][-+/.^_0-9A-Za-z]*\\'" name)
	     (string-match-p "[0-9]" name)
	     (not (string-match-p "[-+]\\'" name))
	     (not (string-match-p "[A-Za-z][A-Za-z]" name)))
	(let ((digitp (lambda (code) (DIGIT-CHAR-P (CODE-CHAR code) base))))
	  (and (some digitp name)
	       (or (funcall digitp (aref name 0))
		   (find (aref name 0) "-+.^_"))
	       (not (find (aref name (1- (length name))) "-+"))
	       (every (lambda (code)
			(or (funcall digitp code)
			    (find code "-+/.^_")
			    (ALPHA-CHAR-P (CODE-CHAR code))))
		      name)
	       ;; Two adjacent letters that are not digits can't be markers.
	       (let ((previous nil) (ok t))
		 (dotimes (i (length name) ok)
		   (let ((marker (and (not (funcall digitp (aref name i)))
				      (ALPHA-CHAR-P (CODE-CHAR (aref name i))))))
		     (when (and marker previous)
		       (setq ok nil))
		     (setq previous marker)))))))))

(defun symbol-name-in-print-case (name)
  (let ((readtable-case (READTABLE-CASE *READTABLE*)))
    (unless (memq *PRINT-CASE* (list (kw UPCASE) (kw DOWNCASE) (kw CAPITALIZE)))
      (type-error *PRINT-CASE* (list 'MEMBER (kw UPCASE) (kw DOWNCASE)
				     (kw CAPITALIZE))))
    (cond
      ((eq readtable-case (kw PRESERVE))
       name)
      ((eq readtable-case (kw INVERT))
       (let ((upper (some (compose UPPER-CASE-P CODE-CHAR) name))
	     (lower (some (compose LOWER-CASE-P CODE-CHAR) name)))
	 (cond
	   ((and upper lower)	name)
	   (upper		(STRING-DOWNCASE name))
	   (lower		(STRING-UPCASE name))
	   (t			name))))
      ((eq readtable-case (kw UPCASE))
       (cond
	 ((eq *PRINT-CASE* (kw UPCASE))
	  name)
	 ((eq *PRINT-CASE* (kw DOWNCASE))
	  (STRING-DOWNCASE name))
	 (t
	  (symbol-name-capitalize name #'UPPER-CASE-P))))
      (t
       (cond
	 ((eq *PRINT-CASE* (kw UPCASE))
	  (STRING-UPCASE name))
	 ((eq *PRINT-CASE* (kw DOWNCASE))
	  name)
	 (t
	  (symbol-name-capitalize name #'LOWER-CASE-P)))))))

(defun symbol-name-capitalize (name convertp)
  "Capitalize the words in NAME, changing only characters satisfying CONVERTP."
  (setq name (copy-sequence name))
  (let ((in-word-p nil))
    (dotimes (i (length name) name)
      (let ((char (cl-char (aref name i))))
	(when (funcall convertp char)
	  (aset name i (CHAR-CODE (if in-word-p
				      (CHAR-DOWNCASE char)
				      (CHAR-UPCASE char)))))
	(setq in-word-p (ALPHANUMERICP char))))))



;;; Numbers ----------------------------------------

(defun integer-digits (number base)
  "The digits of the nonnegative integer NUMBER, as an Emacs Lisp string."
  (cond
    ((not (integerp number))
     (let ((digits nil))
       (while (PLUSP number)
	 (MULTIPLE-VALUE-BIND (quotient digit) (TRUNCATE number base)
	   (push (aref "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" digit) digits)
	   (setq number quotient)))
       (concat digits)))
    ((= base 10)	(number-to-string number))
    ((= base 16)	(format "%X" number))
    ((= base 8)		(format "%o" number))
    ((= number 0)	"0")
    (t
     (let ((digits nil))
       (while (> number 0)
	 (push (aref "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" (% number base))
	       digits)
	 (setq number (/ number base)))
       (concat digits)))))

(defun print-radix-prefix (base decimalp stream)
  (case base
    (2	(WRITE-STRING "#b" stream))
    (8	(WRITE-STRING "#o" stream))
    (16	(WRITE-STRING "#x" stream))
    (t	(when (or decimalp (/= base 10))
	  (WRITE-STRING (format "#%dr" base) stream)))))

(defun* print-integer (number stream &optional (base 10) radix)
  (when radix
    (print-radix-prefix base nil stream))
  (when (MINUSP number)
    (WRITE-CHAR (ch 45) stream))
  (WRITE-STRING (integer-digits (ABS number) base) stream)
  (when (and radix (eq base 10))
    (WRITE-CHAR (ch 46) stream)))

(defun float-non-finite-p (float)
  (or (isnan float) (= (abs float) 1.0e+INF)))

(defun print-float (float stream)
  (if (float-non-finite-p float)
      (print-non-finite-float float stream)
      ;; Emacs prints the shortest digits that read back equal, but switches
      ;; to an exponent at other magnitudes than those the standard gives.
      (let ((text (number-to-string (abs float))))
	(when (< (copysign 1.0 float) 0)
	  (WRITE-CHAR (ch 45) stream))
	(WRITE-STRING
	 (if (and (not (string-match "e" text))
		  (or (= float 0) (and (<= 1e-3 (abs float)) (< (abs float) 1e7))))
	     text
	     (float-text-with-exponent (abs float) text))
	 stream))))

(defun float-text-with-exponent (float text)
  (string-match "\\`\\([0-9]+\\)\\(?:\\.\\([0-9]+\\)\\)?\\(?:e\\(.*\\)\\)?\\'" text)
  (let* ((whole (match-string 1 text))
	 (fraction (or (match-string 2 text) ""))
	 (exponent (string-to-number (or (match-string 3 text) "0")))
	 (digits (concat whole fraction))
	 (start (string-match "[1-9]" digits))
	 (point (+ exponent (length whole)))
	 (significant (replace-regexp-in-string "0+\\'" "" (substring digits start))))
    (if (and (<= 1e-3 float) (< float 1e7))
	;; 1e6 and the like, where Emacs uses an exponent.
	(let ((position (- point start)))
	  (cond
	    ((<= position 0)
	     (concat "0." (make-string (- position) ?0) significant))
	    ((>= position (length significant))
	     (concat significant (make-string (- position (length significant)) ?0)
		     ".0"))
	    (t
	     (concat (substring significant 0 position) "."
		     (substring significant position)))))
	(format "%s.%se%d" (substring significant 0 1)
		(if (= (length significant) 1) "0" (substring significant 1))
		(- point start 1)))))

(defun print-non-finite-float (float stream)
  (cond
    ((not *PRINT-READABLY*)
     (PRINT-UNREADABLE-OBJECT (float stream (kw TYPE) t)
       (WRITE-STRING (number-to-string float) stream)))
    (*READ-EVAL*
     (WRITE-STRING "#." stream)
     (write-object (list 'string-to-number (number-to-string float)) stream))
    (t
     (print-not-readable float))))



;;; Entry points ----------------------------------------

(cl:defun WRITE (object &KEY
		 (ARRAY *PRINT-ARRAY*)
		 (BASE *PRINT-BASE*)
		 (CASE *PRINT-CASE*)
		 (CIRCLE *PRINT-CIRCLE*)
		 (ESCAPE *PRINT-ESCAPE*)
		 (GENSYM *PRINT-GENSYM*)
		 (LENGTH *PRINT-LENGTH*)
		 (LEVEL *PRINT-LEVEL*)
		 (LINES *PRINT-LINES*)
		 (MISER-WIDTH *PRINT-MISER-WIDTH*)
		 (PPRINT-DISPATCH *PRINT-PPRINT-DISPATCH*)
		 (PRETTY *PRINT-PRETTY*)
		 (RADIX *PRINT-RADIX*)
		 (READABLY *PRINT-READABLY*)
		 (RIGHT-MARGIN *PRINT-RIGHT-MARGIN*)
		 STREAM)
  (let ((stream (output-stream STREAM))
	(*PRINT-ARRAY* ARRAY)
	(*PRINT-BASE* BASE)
	(*PRINT-CASE* CASE)
	(*PRINT-CIRCLE* CIRCLE)
	(*PRINT-ESCAPE* ESCAPE)
	(*PRINT-GENSYM* GENSYM)
	(*PRINT-LENGTH* LENGTH)
	(*PRINT-LEVEL* LEVEL)
	(*PRINT-LINES* LINES)
	(*PRINT-MISER-WIDTH* MISER-WIDTH)
	(*PRINT-PPRINT-DISPATCH* PPRINT-DISPATCH)
	(*PRINT-PRETTY* PRETTY)
	(*PRINT-RADIX* RADIX)
	(*PRINT-READABLY* READABLY)
	(*PRINT-RIGHT-MARGIN* RIGHT-MARGIN))
    (write-object object stream))
  (cl:values object))

(defun PRIN1 (object &optional stream)
  (let ((*PRINT-ESCAPE* T))
    (write-object object (output-stream stream)))
  (cl:values object))

(defun PRINC (object &optional stream)
  (let ((*PRINT-ESCAPE* nil)
	(*PRINT-READABLY* nil))
    (write-object object (output-stream stream)))
  (cl:values object))

(defun PRINT (object &optional stream)
  (TERPRI stream)
  (PRIN1 object stream)
  (WRITE-CHAR (ch 32) stream)
  (cl:values object))

(defun PPRINT (object &optional stream)
  (TERPRI stream)
  (let ((*PRINT-ESCAPE* T)
	(*PRINT-PRETTY* T))
    (write-object object (output-stream stream)))
  (cl:values))

(cl:defun WRITE-TO-STRING (object &REST keys)
  (WITH-OUTPUT-TO-STRING (stream)
    (apply (cl:function WRITE) object (kw STREAM) stream keys)))

(cl:defun PRIN1-TO-STRING (object)
  (WITH-OUTPUT-TO-STRING (stream)
    (PRIN1 object stream)))

(cl:defun PRINC-TO-STRING (object)
  (WITH-OUTPUT-TO-STRING (stream)
    (PRINC object stream)))

(defun write-char-to-*standard-output* (char)
  (WRITE-CHAR (cl-char char) *STANDARD-OUTPUT*))
