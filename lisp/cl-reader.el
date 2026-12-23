;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 23, Reader.

(IN-PACKAGE "EMACS-CL")

(defvar *backquote-level* 0)

(DEFSTRUCT (READTABLE (:predicate READTABLEP) (:copier nil))
  case-mode
  SYNTAX-TYPE
  MACRO-TABLE
  ;; Maps codes of dispatching macro characters to tables which map codes
  ;; of subcharacters to functions.
  DISPATCH-TABLE)

(defun READTABLE-CASE (readtable)
  (unless (READTABLEP readtable)
    (type-error readtable 'READTABLE))
  (READTABLE-case-mode readtable))

(defun set-readtable-case (readtable mode)
  (unless (READTABLEP readtable)
    (type-error readtable 'READTABLE))
  (let ((modes (list (kw UPCASE) (kw DOWNCASE) (kw PRESERVE) (kw INVERT))))
    (unless (memq mode modes)
      (type-error mode `(MEMBER ,@modes))))
  (setf (READTABLE-case-mode readtable) mode))

(defsetf READTABLE-CASE set-readtable-case)

(DEFSETF READTABLE-CASE set-readtable-case)

(defun* COPY-READTABLE (&optional (from *READTABLE*) to)
  (unless from
    (setq from *standard-readtable*))
  (unless to
    (setq to (MAKE-READTABLE)))
  (setf (READTABLE-case-mode to) (READTABLE-case-mode from))
  (setf (READTABLE-SYNTAX-TYPE to)
	(copy-sequence (READTABLE-SYNTAX-TYPE from)))
  (setf (READTABLE-MACRO-TABLE to)
	(copy-sequence (READTABLE-MACRO-TABLE from)))
  (setf (READTABLE-DISPATCH-TABLE to)
	(let ((tables (make-hash-table)))
	  (maphash (lambda (code table)
		     (puthash code (copy-hash-table table) tables))
		   (READTABLE-DISPATCH-TABLE from))
	  tables))
  to)

(cl:defun MAKE-DISPATCH-MACRO-CHARACTER (char &OPTIONAL non-terminating-p
					      (readtable *READTABLE*))
  (SET-MACRO-CHARACTER char 'dispatch-reader non-terminating-p readtable)
  (puthash (CHAR-CODE char) (make-hash-table)
	   (READTABLE-DISPATCH-TABLE readtable))
  T)

(defun reader-error (stream control &rest arguments)
  (ERROR 'SIMPLE-READER-ERROR (kw STREAM) stream
	 (kw FORMAT-CONTROL) control (kw FORMAT-ARGUMENTS) arguments))

;;; A token is read into a list of character codes.  An escaped character
;;; is represented by the lognot of its code, and an opening multiple
;;; escape by nil, so that || isn't mistaken for the lack of a token.

(defun read-token-codes (stream codes preserve-whitespace)
  "Read the rest of a token.  CODES are those read so far, in reverse."
  (let ((char nil)
	(done nil)
	(syntax (READTABLE-SYNTAX-TYPE *READTABLE*)))
    (scan-stream (input-stream stream)
		 (lambda (code)
		   (when (memq (aref syntax code)
			       '(:constituent :non-terminating-macro))
		     (push code codes))))
    (while (not (or done
		    (eq (setq char (READ-CHAR stream nil :eof T)) :eof)))
      (case (char-syntx char)
	((:constituent :non-terminating-macro)
	 (push (CHAR-CODE char) codes))
	(:single-escape
	 (push (lognot (CHAR-CODE (READ-CHAR stream T nil T))) codes))
	(:multiple-escape
	 (push nil codes)
	 (while (not (eq (char-syntx (setq char (READ-CHAR stream T nil T)))
			 :multiple-escape))
	   (when (eq (char-syntx char) :single-escape)
	     (setq char (READ-CHAR stream T nil T)))
	   (push (lognot (CHAR-CODE char)) codes)))
	(t
	 (when (or preserve-whitespace
		   (not (eq (char-syntx char) :whitespace)))
	   (UNREAD-CHAR char stream))
	 (setq done t))))
    (nreverse codes)))

(defun token-escaped-p (codes)
  (let ((escaped nil))
    (while (and codes (not escaped))
      (let ((code (pop codes)))
	(setq escaped (or (null code) (< code 0)))))
    escaped))

(defun token-string (codes)
  "The characters of a token, after the readtable's case conversion."
  (let* ((case (READTABLE-CASE *READTABLE*))
	 (convert
	  (cond
	    ((eq case (kw UPCASE))	#'char-code-upcase)
	    ((eq case (kw DOWNCASE))	#'char-code-downcase)
	    ((eq case (kw INVERT))
	     ;; Invert only if all unescaped letters have the same case.
	     (let ((upper nil) (lower nil))
	       (dolist (code codes)
		 (when (and code (>= code 0))
		   (unless (eq code (char-code-downcase code)) (setq upper t))
		   (unless (eq code (char-code-upcase code)) (setq lower t))))
	       (cond
		 ((and upper lower)	nil)
		 (upper			#'char-code-downcase)
		 (lower			#'char-code-upcase))))))
	 (result nil))
    (dolist (code codes)
      (cond
	((null code))
	((< code 0)	(push (lognot code) result))
	(convert	(push (funcall convert code) result))
	(t		(push code result))))
    (host-string (nreverse result))))

(defun char-code-upcase (code)
  (if (< code 128)
      (if (<= 97 code 122) (- code 32) code)
      (CHAR-CODE (CHAR-UPCASE (CODE-CHAR code)))))

(defun char-code-downcase (code)
  (if (< code 128)
      (if (<= 65 code 90) (+ code 32) code)
      (CHAR-CODE (CHAR-DOWNCASE (CODE-CHAR code)))))

(defconst dot-token (make-symbol "DOT-TOKEN"))

(defun process-token (codes stream)
  "Return the object which a token stands for, or dot-token."
  (cond
    ((and (eq (car codes) 46) (cl-every (lambda (code) (eq code 46)) codes))
     (when (rest codes)
       (reader-error stream "A token consists of only dots."))
     dot-token)
    ;; Characters with the constituent trait "invalid".
    ((let ((tail codes))
       (while (and tail (not (memq (car tail) '(8 9 10 12 13 32 127))))
	 (setq tail (cdr tail)))
       tail)
     (reader-error stream "A token contains an invalid character."))
    ((memq 58 codes)
     (qualified-symbol codes stream))
    (t
     (let ((string (token-string codes)))
       (or (and (not (token-escaped-p codes))
		(parse-number string stream))
	   (cl:values (INTERN string *PACKAGE*)))))))

(defun qualified-symbol (codes stream)
  (let ((prefix nil)
	(colons 0))
    (while (not (eq (first codes) 58))
      (push (pop codes) prefix))
    (while (eq (first codes) 58)
      (pop codes)
      (setq colons (1+ colons)))
    (when (or (> colons 2) (memq 58 codes)
	      (and (null prefix) (> colons 1)))
      (reader-error stream "A token has too many colons."))
    (when (null codes)
      (reader-error stream "A token ends with a colon."))
    (let* ((name (token-string codes))
	   (package-name (token-string (nreverse prefix)))
	   (package (cond
		      ((null prefix)
		       *keyword-package*)
		      ((FIND-PACKAGE package-name))
		      (t
		       (reader-error stream "There's no package named ~S."
				     package-name)))))
      ;; Ordinary Common Lisp tokens are upcased.  For an unescaped
      ;; qualified EL name, prefer the conventional lowercase Emacs spelling
      ;; when that name exists in the host obarray.
      (when (and (eq package *emacs-lisp-package*)
		 (not (token-escaped-p codes)))
	(let ((lower (downcase name)))
	  (when (or (intern-soft lower) (equal lower "nil"))
	    (setq name lower))))
      (MULTIPLE-VALUE-BIND (symbol status) (FIND-SYMBOL name package)
	(cond
	  ((or (eq status kw:EXTERNAL) (> colons 1) (null prefix)
	       (eq package *emacs-lisp-package*))
	   (if status
	       symbol
	       (cl:values (INTERN name package))))
	  ((and status (eq package *PACKAGE*))
	   symbol)
	  (t
	   (reader-error stream "There's no external symbol named ~S in ~A."
			 name (PACKAGE-NAME package))))))))

(defun skip-whitespace (stream)
  (let ((syntax (READTABLE-SYNTAX-TYPE *READTABLE*)))
    (scan-stream (input-stream stream)
		 (lambda (code) (eq (aref syntax code) :whitespace)))))

(defun read1 (stream eof-error-p eof-value recursive-p preserve-whitespace
	      &optional in-list)
  "Read an object.  If IN-LIST is true, a second value of t says that a
macro character didn't return an object, and the object may be dot-token."
  (let ((done nil)
	(nothing nil)
	(object nil)
	char)
    (while (not done)
      (setq char (READ-CHAR stream nil :eof recursive-p)
	    done t)
      (case (if (eq char :eof) :eof (char-syntx char))
	(:eof
	 (setq object (end-of-file (input-stream stream)
				   eof-error-p eof-value)))
	(:whitespace
	 (skip-whitespace stream)
	 (setq done nil))
	((:terminating-macro :non-terminating-macro)
	 (let ((values (MULTIPLE-VALUE-LIST
			(FUNCALL (aref (READTABLE-MACRO-TABLE *READTABLE*)
				       (CHAR-CODE char))
				 stream char))))
	   (cond
	     (values	(setq object (first values)))
	     (in-list	(setq nothing t))
	     (t		(setq done nil)))))
	(t
	 (let ((codes (read-token-codes
		       stream
		       (case (char-syntx char)
			 (:constituent
			  (list (CHAR-CODE char)))
			 (t
			  (UNREAD-CHAR char stream)
			  nil))
		       preserve-whitespace)))
	   (unless *READ-SUPPRESS*
	     (setq object (process-token codes stream))
	     (when (and (eq object dot-token) (not in-list))
	       (reader-error stream "A dot isn't inside a list.")))))))
    (cl:values object nothing)))

(defun read-list (stream delimiter dot-allowed)
  "Read objects until the character DELIMITER.  Return a list of them, which
may be dotted if DOT-ALLOWED is true."
  (let ((list nil)
	(tail nil)
	(dot nil)
	(stream (input-stream stream)))
    (while (progn
	     (skip-whitespace stream)
	     (not (CHAR= (PEEK-CHAR T stream T nil T) delimiter)))
      (MULTIPLE-VALUE-BIND (object nothing) (read1 stream T nil T T t)
	(cond
	  ((or nothing *READ-SUPPRESS*))
	  ((eq object dot-token)
	   (unless (and dot-allowed list (null dot))
	     (reader-error stream "A dot is in the wrong place."))
	   (setq dot :read-tail))
	  ((null dot)
	   (push object list))
	  ((eq dot :read-tail)
	   (setq tail object
		 dot :done))
	  (t
	   (reader-error stream "More than one object follows a dot.")))))
    (READ-CHAR stream T nil T)
    (when (eq dot :read-tail)
      (reader-error stream "Nothing follows a dot."))
    (nconc (nreverse list) tail)))

(defmacro* let-unless (condition bindings &body body)
  `(if ,condition
       ,@body
       (let ,bindings
	 ,@body)))

(cl:defun READ (&OPTIONAL stream (eof-error-p T) eof-value recursive-p)
  (let-unless recursive-p
	    ((*sharp-equal-table* (make-hash-table :test #'equal)))
    (read1 stream eof-error-p eof-value recursive-p nil)))

(cl:defun READ-PRESERVING-WHITESPACE (&OPTIONAL stream (eof-error-p T)
				      eof-value recursive-p)
  (let-unless recursive-p
	    ((*sharp-equal-table* (make-hash-table :test #'equal)))
    (read1 stream eof-error-p eof-value recursive-p t)))

(defmacro* unless-read-suppress-let ((var form) &body body)
  `(let ((,var ,form))
     (unless *READ-SUPPRESS*
       ,@body)))

(defun* READ-DELIMITED-LIST (delimiter &optional stream recursive-p)
  (let-unless recursive-p
	    ((*sharp-equal-table* (make-hash-table :test #'equal)))
    (cl:values (read-list stream delimiter nil))))

(cl:defun READ-FROM-STRING (string &OPTIONAL (eof-error-p T) eof-value
			           &KEY (START 0) END PRESERVE-WHITESPACE)
  (let ((stream (MAKE-STRING-INPUT-STREAM string START END)))
    (cl:values (if PRESERVE-WHITESPACE
		   (READ-PRESERVING-WHITESPACE stream eof-error-p eof-value)
		   (READ stream eof-error-p eof-value))
	       (STREAM-position stream))))

;;; READTABLEP defined by defstruct.

(defun dispatch-table (char readtable)
  (or (gethash (CHAR-CODE char)
	       (READTABLE-DISPATCH-TABLE (or readtable *standard-readtable*)))
      (ERROR "~S isn't a dispatching macro character." char)))

(defun* SET-DISPATCH-MACRO-CHARACTER (disp-char sub-char new-function
				      &optional (readtable *READTABLE*))
  (when (DIGIT-CHAR-P sub-char)
    (ERROR "The digit ~S can't be a subcharacter." sub-char))
  (puthash (CHAR-CODE (CHAR-UPCASE sub-char)) new-function
	   (dispatch-table disp-char readtable))
  (cl:values T))

(defun* GET-DISPATCH-MACRO-CHARACTER (disp-char sub-char
				      &optional (readtable *READTABLE*))
  (let ((table (dispatch-table disp-char readtable)))
    (cl:values (if (DIGIT-CHAR-P sub-char)
		   nil
		   (gethash (CHAR-CODE (CHAR-UPCASE sub-char)) table)))))

(defun* SET-MACRO-CHARACTER (char new-function
			     &optional non-terminating-p
			               (readtable *READTABLE*))
  (unless readtable
    (setq readtable *standard-readtable*))
  (setf (aref (READTABLE-MACRO-TABLE readtable) (CHAR-CODE char)) new-function)
  (setf (aref (READTABLE-SYNTAX-TYPE readtable) (CHAR-CODE char))
	(if non-terminating-p
	    :non-terminating-macro
	    :terminating-macro))
  T)

(defun char-syntx (char &optional readtable)
  (aref (READTABLE-SYNTAX-TYPE (or readtable *READTABLE*)) (CHAR-CODE char)))

(defun* GET-MACRO-CHARACTER (char &optional (readtable *READTABLE*))
  (unless readtable
    (setq readtable *standard-readtable*))
  (if (memq (char-syntx char readtable)
	    '(:terminating-macro :non-terminating-macro))
      (cl:values (aref (READTABLE-MACRO-TABLE readtable) (CHAR-CODE char))
		 (if (eq (char-syntx char readtable) :non-terminating-macro)
		     'T
		     nil))
      (cl:values nil nil)))

(defun* SET-SYNTAX-FROM-CHAR (to-char from-char
			      &optional (to-readtable *READTABLE*)
			                from-readtable)
  (let ((from-readtable (or from-readtable *standard-readtable*))
	(to (CHAR-CODE to-char))
	(from (CHAR-CODE from-char)))
    (aset (READTABLE-SYNTAX-TYPE to-readtable) to
	  (aref (READTABLE-SYNTAX-TYPE from-readtable) from))
    (aset (READTABLE-MACRO-TABLE to-readtable) to
	  (aref (READTABLE-MACRO-TABLE from-readtable) from))
    (let ((table (gethash from (READTABLE-DISPATCH-TABLE from-readtable))))
      (if table
	  (puthash to (copy-hash-table table)
		   (READTABLE-DISPATCH-TABLE to-readtable))
	  (remhash to (READTABLE-DISPATCH-TABLE to-readtable)))))
  T)

(cl:defmacro WITH-STANDARD-IO-SYNTAX (&body body)
  `(LET ((*PACKAGE*			*cl-user-package*)
	 (*PRINT-ARRAY*			T)
	 (*PRINT-BASE*			10)
	 (*PRINT-CASE*			(QUOTE ,(kw UPCASE)))
	 (*PRINT-CIRCLE*		nil)
	 (*PRINT-ESCAPE*		T)
	 (*PRINT-GENSYM*		T)
	 (*PRINT-LENGTH*		nil)
	 (*PRINT-LEVEL*			nil)
	 (*PRINT-LINES*			nil)
	 (*PRINT-MISER-WIDTH*		nil)
	 (*PRINT-PPRINT-DISPATCH*	*initial-pprint-dispatch*)
	 (*PRINT-PRETTY*		nil)
	 (*PRINT-RADIX*			nil)
	 (*PRINT-READABLY*		T)
	 (*PRINT-RIGHT-MARGIN*		nil)
	 (*READ-BASE*			10)
	 (*READ-DEFAULT-FLOAT-FORMAT*	(QUOTE SINGLE-FLOAT))
	 (*READ-EVAL*			T)
	 (*READ-SUPPRESS*		nil)
	 (*READTABLE*			*standard-readtable*))
     ,@body))

(DEFVAR *READ-BASE* 10)

(DEFVAR *READ-DEFAULT-FLOAT-FORMAT* 'SINGLE-FLOAT)

(DEFVAR *READ-EVAL* T)

(DEFVAR *READ-SUPPRESS* nil)

(message "Loading (defvar *standard-readtable* ...)")

(defvar *standard-readtable*
  (let ((readtable (MAKE-READTABLE)))
    (setf (READTABLE-CASE readtable) (kw UPCASE))

    (setf (READTABLE-SYNTAX-TYPE readtable) (make-char-table nil :constituent))

    (do-plist (char type '(32 :whitespace
			   9 :whitespace
			   10 :whitespace
			   12 :whitespace
			   13 :whitespace
			   92 :single-escape
			   124 :multiple-escape))
      (setf (aref (READTABLE-SYNTAX-TYPE readtable) char) type))


    (setf (READTABLE-MACRO-TABLE readtable) (make-char-table nil))
    (setf (READTABLE-DISPATCH-TABLE readtable) (make-hash-table))
    (MAKE-DISPATCH-MACRO-CHARACTER (ch 35) T readtable)

    (do-plist (char fn (list (ch 34) #'double-quote-reader
			     (ch 39) #'quote-reader
			     (ch 40) #'left-paren-reader
			     (ch 41) #'right-paren-reader
			     (ch 44) #'comma-reader
			     (ch 59) #'semicolon-reader
			     (ch 96) #'backquote-reader))
      (SET-MACRO-CHARACTER char fn nil readtable))

    (do-plist (char fn (list 92 #'sharp-backslash-reader
			     39 #'sharp-quote-reader
			     40 #'sharp-left-paren-reader
			     42 #'sharp-asterisk-reader
			     58 #'sharp-colon-reader
			     46 #'sharp-dot-reader
			     66 #'sharp-b-reader
			     79 #'sharp-o-reader
			     88 #'sharp-x-reader
			     82 #'sharp-r-reader
			     67 #'sharp-c-reader
			     65 #'sharp-a-reader
			     83 #'sharp-s-reader
			     80 #'sharp-p-reader
			     61 #'sharp-equal-reader
			     35 #'sharp-sharp-reader
			     43 #'sharp-plus-reader
			     45 #'sharp-minus-reader
			     124 #'sharp-bar-reader
			     60 #'sharp-invalid-reader
			     41 #'sharp-invalid-reader
			     32 #'sharp-invalid-reader
			     9 #'sharp-invalid-reader
			     10 #'sharp-invalid-reader
			     12 #'sharp-invalid-reader
			     13 #'sharp-invalid-reader))
      (SET-DISPATCH-MACRO-CHARACTER (ch 35) (CODE-CHAR char) fn readtable))

    readtable))

(message "Loaded (defvar *standard-readtable* ...)")

(DEFVAR *READTABLE* (COPY-READTABLE nil))

;;; READER-ERROR defined in cl-conditions.el.

(defun whitespacep (char)
  (eq (char-syntx char) :whitespace))

(defun constituentp (char)
  (eq (char-syntx char) :constituent))



(defun dispatch-reader (stream char1)
  (let ((param nil)
	(digit nil)
	char)
    (while (setq char (READ-CHAR stream T nil T)
		 digit (DIGIT-CHAR-P char 10))
      (setq param (+ (* (or param 0) 10) digit)))
    (let ((fn (GET-DISPATCH-MACRO-CHARACTER char1 char)))
      (cond
	(fn			(FUNCALL fn stream char param))
	(*READ-SUPPRESS*	(cl:values))
	(t			(reader-error stream "~A~A isn't defined."
					      char1 char))))))

(defun double-quote-reader (stream double-quote-char)
  (let ((codes nil)
	(end (CHAR-CODE double-quote-char))
	(syntax (READTABLE-SYNTAX-TYPE *READTABLE*))
	char)
    (scan-stream (input-stream stream)
		 (lambda (code)
		   (unless (or (eq code end)
			       (eq (aref syntax code) :single-escape))
		     (push code codes)
		     t)))
    (while (not (eq (CHAR-CODE (setq char (READ-CHAR stream T nil T))) end))
      (when (eq (char-syntx char) :single-escape)
	(setq char (READ-CHAR stream T nil T)))
      (unless *READ-SUPPRESS*
	(push (CHAR-CODE char) codes)))
    (cl:values (if *READ-SUPPRESS* nil (host-string (nreverse codes))))))

(defun quote-reader (stream ch)
  (let ((object (READ stream T nil T)))
    (unless *READ-SUPPRESS*
      (cl:values (list 'QUOTE object)))))

(defun left-paren-reader (stream char)
  (cl:values (read-list stream (ch 41) t)))

(defun right-paren-reader (stream char)
  (reader-error stream "Unbalanced '~A'." char))

(defun comma-reader (stream char)
  (unless (or (plusp *backquote-level*) *READ-SUPPRESS*)
    (reader-error stream "Comma outside backquote."))
  (let ((next-char (READ-CHAR stream T nil T)))
    (let ((*backquote-level* (1- *backquote-level*)))
      (cond
	((ch= next-char 64)
	 (unless-read-suppress-let (object (READ stream T nil T))
	   (cl:values (list 'COMMA-AT object))))
	((ch= next-char 46)
	 (unless-read-suppress-let (object (READ stream T nil T))
	   (cl:values (list 'COMMA-DOT object))))
	(t
	 (UNREAD-CHAR next-char stream)
	 (unless-read-suppress-let (object (READ stream T nil T))
	   (cl:values (list 'COMMA object))))))))

(defun semicolon-reader (stream ch)
  (scan-stream (input-stream stream) (lambda (code) (not (eq code 10))))
  (do ()
      ((ch= (READ-CHAR stream nil (ch 10) T) 10)
       (cl:values))))

(defun backquote-reader (stream char)
  (let* ((*backquote-level* (1+ *backquote-level*))
	 (form (READ stream T nil T)))
    (unless *READ-SUPPRESS*
      (cl:values (list 'BACKQUOTE form)))))

(defun no-param (char n)
  (when n
    (WARN "Parameter ~D ignored in #~C." n char)))

(defun sharp-backslash-reader (stream char n)
  (unless *READ-SUPPRESS*
    (no-param (ch 92) n))
  (let* ((first (CHAR-CODE (READ-CHAR stream T nil T)))
	 (codes (read-token-codes stream (list (lognot first)) t)))
    (cl:values
     (cond
       (*READ-SUPPRESS*		nil)
       ((null (rest codes))	(CODE-CHAR first))
       (t
	(let ((name (host-string (mapcar (lambda (code)
				      (if (< code 0) (lognot code) code))
				    (remq nil codes)))))
	  (or (NAME-CHAR name)
	      (reader-error stream "There's no character named ~S." name))))))))

(defun sharp-quote-reader (stream char n)
  (no-param (ch 39) n)
  (unless-read-suppress-let (object (READ stream T nil T))
    (cl:values (list 'FUNCTION object))))

(defun fill-out-contents (list n stream)
  "Extend LIST to N elements by repeating the last one."
  (let ((length (length list)))
    (cond
      ((or (null n) (eql n length))
       list)
      ((or (> length n) (null list))
       (reader-error stream "~D elements can't fill a vector of length ~D."
		     length n))
      (t
       (append list (make-list (- n length) (car (last list))))))))

(defun sharp-left-paren-reader (stream char n)
  (unless-read-suppress-let (list (read-list stream (ch 41) nil))
    (cl:values (vector-from-list (fill-out-contents list n stream) 'T))))

(defun sharp-asterisk-reader (stream char n)
  (let ((codes (read-token-codes stream nil t)))
    (unless *READ-SUPPRESS*
      (cl:values
       (vector-from-list
	(fill-out-contents (mapcar (lambda (code)
				     (case code
				       (48	0)
				       (49	1)
				       (t	(reader-error stream "A bit vector has an element other than 0 or 1."))))
				   codes)
			   n stream)
	'BIT)))))

(defun sharp-colon-reader (stream char n)
  (let ((codes (read-token-codes stream nil t)))
    (unless *READ-SUPPRESS*
      (no-param (ch 58) n)
      (when (memq 58 codes)
	(reader-error stream "The name of an uninterned symbol has a colon."))
      (cl:values (make-symbol (token-string codes))))))

(defun sharp-dot-reader (stream char n)
  (unless-read-suppress-let (object (READ stream T nil T))
    (no-param (ch 46) n)
    (if *READ-EVAL*
	(cl:values (EVAL object))
	(reader-error stream "#. can't be used while *READ-EVAL* is false."))))

(defun read-in-base (stream base)
  (let* ((*READ-BASE* base)
	 (num (READ stream T nil T)))
    (unless *READ-SUPPRESS*
      (if (RATIONALP num)
	  (cl:values num)
	  (reader-error stream "~S isn't a rational number in base ~D."
			num base)))))

(defun sharp-b-reader (stream char n)
  (no-param (ch 66) n)
  (read-in-base stream 2))

(defun sharp-o-reader (stream char n)
  (no-param (ch 66) n)
  (read-in-base stream 8))

(defun sharp-x-reader (stream char n)
  (no-param (ch 66) n)
  (read-in-base stream 16))

(defun sharp-r-reader (stream char n)
  (unless (or *READ-SUPPRESS* (and n (<= 2 n 36)))
    (reader-error stream "#R needs a base from 2 to 36."))
  (read-in-base stream (if *READ-SUPPRESS* 10 n)))

(defun sharp-c-reader (stream char n)
  (no-param (ch 67) n)
  (let ((list (READ stream T nil T)))
    (unless *READ-SUPPRESS*
      (if (and (consp list) (= (length list) 2))
	  (cl:values (COMPLEX (first list) (second list)))
	  (reader-error stream "#C~S is not valid syntax for complex."
			list)))))

(defun array-content-dimensions (n contents)
  (cond
    ((zerop n)	nil)
    ((eq n 1)	(list (LENGTH contents)))
    ((zerop (LENGTH contents))
		(make-list n 0))
    (t		(cons (LENGTH contents)
		      (array-content-dimensions (1- n) (ELT contents 0))))))

(defun sharp-a-reader (stream char n)
  (unless-read-suppress-let (contents (READ stream T nil T))
    (unless n
      (reader-error stream "#A needs a rank."))
    (MAKE-ARRAY (array-content-dimensions n contents)
		(kw INITIAL-CONTENTS) contents)))

(message "Loading (defun sharp-s-reader ...)")

(defun sharp-s-reader (stream char n)
  (no-param (ch 83) n)
  (unless-read-suppress-let (contents (READ stream T nil T))
    (let ((type (first contents)))
      ;; TODO: Verify that there really is a constructor for the structure.
      (setq contents (cdr contents))
      (do ((list contents (cddr list)))
	  ((null list))
	(setf (car list) (INTERN (STRING (car list)) *keyword-package*)))
      (APPLY (INTERN (concat "MAKE-" (STRING type)) (SYMBOL-PACKAGE type))
	     contents))))

(message "Loaded (defun sharp-s-reader ...)")

(defun sharp-p-reader (stream char n)
  (no-param (ch 80) n)
  (unless-read-suppress-let (string (READ stream T nil T))
    (unless (STRINGP string)
      (reader-error stream "#P~S isn't valid syntax for a pathname." string))
    (PARSE-NAMESTRING string)))

(defvar *sharp-equal-table* nil)

(defun replace-sharp-equal (tree object temp seen)
  "Replace TEMP by OBJECT in TREE.  SEEN has the parts already visited."
  (cond
    ((eq tree temp)
     object)
    ((or (not (or (consp tree) (vectorp tree)))
	 (gethash tree seen))
     tree)
    ((consp tree)
     (let ((list tree))
       (while (and (consp list) (not (gethash list seen)))
	 (puthash list t seen)
	 (setcar list (replace-sharp-equal (car list) object temp seen))
	 (when (eq (cdr list) temp)
	   (setcdr list object))
	 (setq list (cdr list)))
       (when (vectorp list)
	 (replace-sharp-equal list object temp seen)))
     tree)
    (t
     (puthash tree t seen)
     (dotimes (i (length tree) tree)
       (aset tree i (replace-sharp-equal (aref tree i) object temp seen))))))

;;; Until its object has been read, a label stands for a cons of dot-token
;;; and a boolean that tells whether there have been references to it.
(defun sharp-equal-reader (stream char n)
  (let ((temp (cons dot-token nil)))
    (unless *READ-SUPPRESS*
      (unless n
	(reader-error stream "#= needs a label."))
      (puthash n temp *sharp-equal-table*))
    (unless-read-suppress-let (object (READ stream T nil T))
      (when (eq object temp)
	(reader-error stream "#~D= is followed by a reference to itself." n))
      (when (cdr temp)
	(replace-sharp-equal object object temp
			     (make-hash-table :test #'eq)))
      (cl:values (puthash n object *sharp-equal-table*)))))

(defun sharp-sharp-reader (stream char n)
  (unless *READ-SUPPRESS*
    (let ((object (gethash n *sharp-equal-table* not-found)))
      (when (eq object not-found)
	(reader-error stream "There is no object labelled #~D#." n))
      (when (and (consp object) (eq (car object) dot-token))
	(setcdr object t))
      (cl:values object))))

(defun eval-feature-test (expr)
  (cond
    ((symbolp expr)
     (member expr *FEATURES*))
    ((atom expr)
     (ERROR 'READER-ERROR))
    ((eq (first expr) (kw NOT))
     (not (eval-feature-test (second expr))))
    ((eq (first expr) (kw AND))
     (every #'eval-feature-test (rest expr)))
    ((eq (first expr) (kw OR))
     (some #'eval-feature-test (rest expr)))
    (t
     (ERROR 'READER-ERROR))))

(defun sharp-plus-reader (stream char n)
  (no-param (ch 43) n)
  (if (eval-feature-test (let ((*PACKAGE* *keyword-package*))
			   (READ stream T nil T)))
      (cl:values (READ stream T nil T))
      (let ((*READ-SUPPRESS* T))
	(READ stream T nil T)
	(cl:values))))

(defun sharp-minus-reader (stream char n)
  (no-param (ch 45) n)
  (if (eval-feature-test (let ((*PACKAGE* *keyword-package*))
			   (READ stream T nil T)))
      (let ((*READ-SUPPRESS* T))
	(READ stream T nil T)
	(cl:values))
      (cl:values (READ stream T nil T))))

(defun sharp-bar-reader (stream char n)
  (unless *READ-SUPPRESS*
    (no-param (ch 124) n))
  (let ((level 1)
	(last nil)
	(code nil))
    (while (> level 0)
      (scan-stream (input-stream stream)
		   (lambda (code)
		     (unless (memq code '(35 124))
		       (setq last nil)
		       t)))
      (setq code (CHAR-CODE (READ-CHAR stream T nil T)))
      (cond
	((and (eq last 35) (eq code 124))
	 (setq level (1+ level)
	       code nil))
	((and (eq last 124) (eq code 35))
	 (setq level (1- level)
	       code nil)))
      (setq last code))
    (cl:values)))

(defun sharp-invalid-reader (stream char n)
  (reader-error stream "# can't be followed by ~S." char))



(cl:defmacro BACKQUOTE (form)
  (let ((result (expand-bq form)))
    (if t
	(optimize-bq result)
	result)))

(defun collapse-nested-bq-commas (form)
  "Collapse comma-quote-comma forms handled by an enclosing backquote."
  (cond
    ((and (consp form)
	  (eq (first form) 'COMMA)
	  (null (cddr form))
	  (let ((quoted (second form)))
	    (and (consp quoted)
		 (eq (first quoted) 'QUOTE)
		 (null (cddr quoted))
		 (consp (second quoted))
		 (eq (first (second quoted)) 'COMMA)
		 (null (cddr (second quoted))))))
     (cl:values (list 'COMMA (second (second (second form)))) t nil))
    ((and (consp form)
	  (memq (first form) '(BACKQUOTE COMMA COMMA-AT COMMA-DOT)))
     (cl:values form nil t))
    ((consp form)
     (MULTIPLE-VALUE-BIND (car car-changed car-unsupported)
	 (collapse-nested-bq-commas (car form))
       (MULTIPLE-VALUE-BIND (cdr cdr-changed cdr-unsupported)
	   (collapse-nested-bq-commas (cdr form))
	 (cl:values (cons car cdr)
		    (or car-changed cdr-changed)
		    (or car-unsupported cdr-unsupported)))))
    (t
     (cl:values form nil nil))))

(defun expand-bq (form)
  (cond
    ((consp form)
     (case (car form)
       (COMMA
	(second form))
       ((COMMA-AT COMMA-DOT)
	(ERROR "Syntax error in backquote."))
	(BACKQUOTE
	 (MULTIPLE-VALUE-BIND (collapsed changed unsupported)
	     (collapse-nested-bq-commas (second form))
	   (if (and changed (not unsupported))
	       `(LIST (QUOTE QUOTE) ,(optimize-bq (expand-bq collapsed)))
	       ;; Expand the inner template first. Its ordinary commas
	       ;; belong to that expansion, so the outer backquote must
	       ;; treat their resulting expressions as template data.
	       (expand-bq (optimize-bq (expand-bq (second form)))))))
       (t
	(cons 'APPEND (expand-bq-list form)))))
    ((SIMPLE-VECTOR-P form)
     `(APPLY (FUNCTION VECTOR) ,(expand-bq (MAP 'LIST #'IDENTITY form))))
    (t
     `(QUOTE ,form))))

(defun* expand-bq-list (list)
  (let ((car (car list))
	(cdr (cdr list)))
    (cons
     (if (consp car)
	 (case (first car)
	   (COMMA			`(LIST ,(second car)))
	   ((COMMA-AT COMMA-DOT)	(second car))
	   (t				`(LIST ,(expand-bq car))))
	 (case car
	   (COMMA			(return-from expand-bq-list
					  (list (second list))))
	   ((COMMA-AT COMMA-DOT)	(ERROR "Syntax error in backquote."))
	   (t				`(LIST ,(expand-bq car)))))
     (if (consp cdr)
	 (expand-bq-list cdr)
	 `((QUOTE ,cdr))))))

(defun optimize-bq (form)
  (if (and (consp form)
	   (eq (first form) 'APPEND))
      (progn
	(setf (rest form) (remove-if (lambda (x)
				       (or (null x)
					   (equal x '(QUOTE nil))))
				     (rest form)))
	(let ((list (butlast (rest form)))
	      (tail (car (last (rest form)))))
	  (if (every (lambda (x) (and (consp x) (eq (first x) 'LIST))) list)
	      (progn
		(setq list (mapcar (lambda (x) (optimize-bq (second x)))
				   list))
		(if (and (consp tail) (eq (first tail) 'LIST))
		    `(LIST ,@list ,(second tail))
		    `(LIST* ,@list ,tail)))
	      form)))
      form))



(defun potential-number-p (string)
  (and
   (every (lambda (char)
	    (or (DIGIT-CHAR-P (CODE-CHAR char) *READ-BASE*)
		(find char "+-/.^_DEFLSdefls")))
	  string)
   (or (some ;;(lambda (char) (DIGIT-CHAR-P (CODE-CHAR char)))
	     (compose DIGIT-CHAR-P CODE-CHAR)
	     string)
       (and (some (lambda (char)
		    (DIGIT-CHAR-P (CODE-CHAR char) *READ-BASE*))
		  string)
	    (not (find 46 string))))
   (let ((char (aref string 0)))
     (or (DIGIT-CHAR-P (CODE-CHAR char) *READ-BASE*)
	 (find char "+-.^_")))
   (not (find (aref string (1- (length string))) "+-"))))

(defun parse-number (string &optional stream)
  "The number that STRING stands for as a token, or nil."
  (catch 'parse-number
    ;; Cheap test to avoid many expensive computations below.
    (when (and (eq *READ-BASE* 10)
	       (not (string-match "^[-+0-9.]" string)))
      (throw 'parse-number (cl:values nil)))

    ;; A decimal integer followed by a period, e.g. "12.", is an integer.
    (when (string-match "\\`[-+]?[0-9]+\\.\\'" string)
      (throw 'parse-number
	(cl:values (PARSE-INTEGER string (kw RADIX) 10
				  (kw END) (1- (length string))))))

    ;; "1E5" is an integer if E is a digit.
    (when (> *READ-BASE* 13)
      (MULTIPLE-VALUE-BIND (integer end)
	  (PARSE-INTEGER string (kw RADIX) *READ-BASE* (kw JUNK-ALLOWED) T)
	(when (and integer (= end (length string)))
	  (throw 'parse-number (cl:values integer)))))

    ;; Floats are always written in decimal.  Emacs parses them correctly
    ;; rounded once the exponent marker is normalized to "e".
    (let ((case-fold-search t))
      (when (string-match (concat "\\`[-+]?\\(?:[0-9]*\\.[0-9]+"
				  "\\(?:[defls][-+]?[0-9]+\\)?"
				  "\\|[0-9]+\\(?:\\.[0-9]*\\)?[defls][-+]?[0-9]+\\)\\'")
			  string)
	(case *READ-DEFAULT-FLOAT-FORMAT*
	  ((SHORT-FLOAT SINGLE-FLOAT DOUBLE-FLOAT LONG-FLOAT))
	  (t (ERROR 'PARSE-ERROR)))
	(throw 'parse-number
	  (let ((float (string-to-number
			(replace-regexp-in-string "[defls]" "e" string t t))))
	    (unless (float-finite-p float)
	      (reader-error stream "~A is too large for a float." string))
	    (cl:values float)))))
    ;; Third, try parsing as a number in current input radix.  It can
    ;; be either an integer or a ratio.
    (MULTIPLE-VALUE-BIND (integer end)
	(PARSE-INTEGER string (kw RADIX) *READ-BASE* (kw JUNK-ALLOWED) T)
      (unless integer
	(throw 'parse-number (cl:values nil)))
      (cond
	((= end (LENGTH string))
	 (throw 'parse-number (cl:values integer)))
	((ch= (CHAR string end) 47)
	 (MULTIPLE-VALUE-BIND (denumerator end2)
	     (PARSE-INTEGER string (kw RADIX) *READ-BASE*
			    (kw START) (1+ end) (kw JUNK-ALLOWED) T)
	   (when (and denumerator (= end2 (LENGTH string)))
	     (when (eql denumerator 0)
	       (reader-error stream "~A has a zero denominator." string))
	     (cl:values (cl:/ integer denumerator)))))))))
