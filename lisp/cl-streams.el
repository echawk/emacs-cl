;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 21, Streams.

(IN-PACKAGE "EMACS-CL")

;;; A stream's functions read or write a character or an integer:
;;;
;;;	(read-fn stream), (read-byte-fn stream)		return :eof at the end
;;;	(write-fn char stream), (write-byte-fn byte stream)
;;;	(write-string-fn host-string stream)		optional
;;;
;;; They're nil if the stream doesn't support the operation.  Synonym and
;;; two-way streams have none, because input-stream and output-stream
;;; replace them by the streams they refer to.
;;;
;;; The position is an index into a string or a buffer, so characters are
;;; unread by decrementing it.  Without a position, they're kept in the
;;; unread buffer.  The column is maintained for output that doesn't go to
;;; a buffer.

(DEFSTRUCT (STREAM (:predicate STREAMP) (:copier nil))
  (openp T)
  (ELEMENT-TYPE 'CHARACTER)
  direction
  content
  (position nil)
  end
  (column 0)
  (unread-buffer nil)
  read-fn
  read-byte-fn
  write-fn
  write-byte-fn
  write-string-fn)

(defalias 'native-stream-p (symbol-function 'STREAMP))
(defalias 'native-stream-element-type (symbol-function 'STREAM-ELEMENT-TYPE))

(defvar *gray-stream-class* nil)
(defvar *gray-input-stream-class* nil)
(defvar *gray-output-stream-class* nil)

(defun gray-stream-p (stream)
  (and *gray-stream-class*
       (if (vectorp stream)
	   (clos-raw-instance-p stream)
	 (clos-instance-p stream))
       (clos-typep stream *gray-stream-class*)))

(defun gray-input-stream-p (stream)
  (and *gray-input-stream-class*
       (clos-instance-p stream)
       (clos-typep stream *gray-input-stream-class*)))

(defun gray-output-stream-p (stream)
  (and *gray-output-stream-class*
       (clos-instance-p stream)
       (clos-typep stream *gray-output-stream-class*)))

(defvar *gray-stream-symbols* (make-hash-table :test #'equal))

(defun gray-stream-call (name stream &rest arguments)
  (apply #'FUNCALL
         (or (gethash name *gray-stream-symbols*)
             (puthash name
                      (cl:values (FIND-SYMBOL name "NONTRIVIAL-GRAY-STREAMS"))
                      *gray-stream-symbols*))
         stream arguments))

(defun gray-open-stream-call (name stream &rest arguments)
  (unless (OPEN-STREAM-P stream)
    (stream-error stream))
  (apply #'gray-stream-call name stream arguments))

(defun STREAMP (stream)
  (if (gray-stream-p stream) T (native-stream-p stream)))

(defun check-stream (stream)
  (unless (STREAMP stream)
    (type-error stream 'STREAM))
  stream)

(defun STREAM-ELEMENT-TYPE (stream)
  (check-stream stream)
  (if (gray-stream-p stream)
      (gray-stream-call "STREAM-ELEMENT-TYPE" stream)
      (case (aref stream 0)
	(SYNONYM-STREAM
	 (STREAM-ELEMENT-TYPE (synonym-target stream)))
	(BROADCAST-STREAM
	 (if (BROADCAST-STREAM-STREAMS stream)
	     (STREAM-ELEMENT-TYPE (last-broadcast-stream stream))
	     'T))
	(CONCATENATED-STREAM
	 (if (CONCATENATED-STREAM-STREAMS stream)
	     (STREAM-ELEMENT-TYPE (first (CONCATENATED-STREAM-STREAMS stream)))
	     'T))
	((ECHO-STREAM TWO-WAY-STREAM)
	 (let ((input (STREAM-ELEMENT-TYPE (stream-input-part stream)))
	       (output (STREAM-ELEMENT-TYPE (stream-output-part stream))))
	   (if (EQUAL input output) input (list 'OR input output))))
	(t
	 (native-stream-element-type stream)))))

(defmacro defstream (name &rest slots)
  `(DEFSTRUCT (,name (:include STREAM)
	             (:predicate nil)
	             (:copier nil)
	             (:constructor
		      ,(intern (concat "mk-" (symbol-name name)))))
     ,@slots))

(defstream BROADCAST-STREAM STREAMS)
(defstream CONCATENATED-STREAM STREAMS)
(defstream ECHO-STREAM INPUT-STREAM OUTPUT-STREAM)
;; The filename is the pathname that OPEN got, and the truename the host's
;; name for the file.
(defstream FILE-STREAM filename truename external-format coding-system
	   (width 1) modifiedp createdp)
(defstream STRING-STREAM)
(defstream SYNONYM-STREAM SYMBOL)
(defstream TWO-WAY-STREAM INPUT-STREAM OUTPUT-STREAM)

(defun stream-error (stream)
  (ERROR 'STREAM-ERROR (kw STREAM) stream))

(DEFVAR *STANDARD-INPUT* nil)

(DEFVAR *STANDARD-OUTPUT* nil)

(DEFVAR *TERMINAL-IO* nil)

(defun synonym-target (stream)
  (check-stream (SYMBOL-VALUE (SYNONYM-STREAM-SYMBOL stream))))

(defun last-broadcast-stream (stream)
  (car (last (BROADCAST-STREAM-STREAMS stream))))

(defun stream-input-part (stream)
  (if (eq (aref stream 0) 'ECHO-STREAM)
      (ECHO-STREAM-INPUT-STREAM stream)
      (TWO-WAY-STREAM-INPUT-STREAM stream)))

(defun stream-output-part (stream)
  (if (eq (aref stream 0) 'ECHO-STREAM)
      (ECHO-STREAM-OUTPUT-STREAM stream)
      (TWO-WAY-STREAM-OUTPUT-STREAM stream)))

(defmacro* do-stream-designator ((stream designator default) &rest clauses)
  "Dispatch on the type of an open native stream.  A Gray stream stands for
itself."
  `(let ((,stream ,designator))
     (case (if (vectorp ,stream) (aref ,stream 0) nil)
       ,@(mapcar (lambda (clause)
		   `(,(first clause)
		     (unless (STREAM-openp ,stream)
		       (stream-error ,stream))
		     ,@(rest clause)))
		 clauses)
       (t
	(case ,stream
	  ((nil)	(,(car default) ,(cdr default)))
	  ((T t)	(,(car default) *TERMINAL-IO*))
	  (t		(check-stream ,stream)))))))

(defun input-stream (designator)
  "The Gray stream or the native stream which DESIGNATOR's input comes from."
  (do-stream-designator (stream designator (input-stream . *STANDARD-INPUT*))
    ((FILE-STREAM STRING-STREAM STREAM CONCATENATED-STREAM ECHO-STREAM
      BROADCAST-STREAM)
     stream)
    (SYNONYM-STREAM
     (input-stream (synonym-target stream)))
    (TWO-WAY-STREAM
     (input-stream (TWO-WAY-STREAM-INPUT-STREAM stream)))))

(defun output-stream (designator)
  "The Gray stream or the native stream which DESIGNATOR's output goes to."
  (do-stream-designator (stream designator (output-stream . *STANDARD-OUTPUT*))
    ((FILE-STREAM STRING-STREAM STREAM BROADCAST-STREAM CONCATENATED-STREAM)
     stream)
    (SYNONYM-STREAM
     (output-stream (synonym-target stream)))
    ((ECHO-STREAM TWO-WAY-STREAM)
     (output-stream (stream-output-part stream)))))

(defun wrong-stream (stream predicate)
  "Signal that STREAM doesn't support an operation."
  (type-error stream `(AND STREAM (SATISFIES ,predicate))))

(defun INPUT-STREAM-P (stream)
  (check-stream stream)
  (if (gray-stream-p stream)
      (gray-input-stream-p stream)
      (case (aref stream 0)
	(SYNONYM-STREAM
	 (INPUT-STREAM-P (synonym-target stream)))
	(t
	 (if (memq (STREAM-direction stream) (list (kw INPUT) (kw IO)))
	     'T
	     nil)))))

(defun OUTPUT-STREAM-P (stream)
  (check-stream stream)
  (if (gray-stream-p stream)
      (gray-output-stream-p stream)
      (case (aref stream 0)
	(SYNONYM-STREAM
	 (OUTPUT-STREAM-P (synonym-target stream)))
	(t
	 (if (memq (STREAM-direction stream) (list (kw OUTPUT) (kw IO)))
	     'T
	     nil)))))

(defun check-input-stream (stream)
  (unless (and (STREAMP stream) (INPUT-STREAM-P stream))
    (wrong-stream stream 'INPUT-STREAM-P))
  stream)

(defun check-output-stream (stream)
  (unless (and (STREAMP stream) (OUTPUT-STREAM-P stream))
    (wrong-stream stream 'OUTPUT-STREAM-P))
  stream)

(defun INTERACTIVE-STREAM-P (stream)
  (check-stream stream)
  (unless (gray-stream-p stream)
    (ecase (aref stream 0)
      (STREAM T)
      ((BROADCAST-STREAM CONCATENATED-STREAM FILE-STREAM STRING-STREAM) nil)
      (ECHO-STREAM (INTERACTIVE-STREAM-P (ECHO-STREAM-INPUT-STREAM stream)))
      (SYNONYM-STREAM
       (INTERACTIVE-STREAM-P (synonym-target stream)))
      (TWO-WAY-STREAM
       (and (INTERACTIVE-STREAM-P (TWO-WAY-STREAM-INPUT-STREAM stream))
            (INTERACTIVE-STREAM-P (TWO-WAY-STREAM-OUTPUT-STREAM stream)))))))

(defun OPEN-STREAM-P (stream)
  (check-stream stream)
  (if (gray-stream-p stream)
      (gray-stream-call "STREAM-OPEN-P" stream)
    (STREAM-openp stream)))

(defun gray-read-result (result stream eof-error-p eof-value)
  (if (eq result (kw EOF))
      (end-of-file stream eof-error-p eof-value)
    result))

(defun end-of-file (stream eof-error-p eof-value)
  (if eof-error-p
      (ERROR 'END-OF-FILE (kw STREAM) stream)
      eof-value))

(defun* READ-BYTE (stream &optional (eof-error-p T) eof-value)
  (let ((input (input-stream (check-stream stream))))
    (if (gray-stream-p input)
	(gray-read-result (gray-open-stream-call "STREAM-READ-BYTE" input)
			  stream eof-error-p eof-value)
	(let ((byte (funcall (or (STREAM-read-byte-fn input)
				 (wrong-stream stream 'binary-input-stream-p))
			     input)))
	  (if (eq byte :eof)
	      (end-of-file stream eof-error-p eof-value)
	      byte)))))

(defun binary-input-stream-p (stream)
  (let ((input (and (INPUT-STREAM-P stream) (input-stream stream))))
    (and input
	 (or (gray-stream-p input) (STREAM-read-byte-fn input))
	 'T)))

(defun WRITE-BYTE (byte stream)
  (let ((output (output-stream (check-stream stream))))
    (if (gray-stream-p output)
	(gray-open-stream-call "STREAM-WRITE-BYTE" output byte)
	(funcall (or (STREAM-write-byte-fn output)
		     (wrong-stream stream 'binary-output-stream-p))
		 byte output)))
  byte)

(defun binary-output-stream-p (stream)
  (let ((output (and (OUTPUT-STREAM-P stream) (output-stream stream))))
    (and output
	 (or (gray-stream-p output) (STREAM-write-byte-fn output))
	 'T)))

(defun read-native-char (stream)
  "The next character of a native stream from input-stream, or :eof."
  (if (STREAM-unread-buffer stream)
      (pop (STREAM-unread-buffer stream))
      (funcall (or (STREAM-read-fn stream)
		   (wrong-stream stream 'character-input-stream-p))
	       stream)))

(defun character-input-stream-p (stream)
  (let ((input (and (INPUT-STREAM-P stream) (input-stream stream))))
    (and input
	 (or (gray-stream-p input) (STREAM-read-fn input))
	 'T)))

;;; The reader takes runs of characters from strings and files this way,
;;; because calling READ-CHAR for each takes much longer.
(defun scan-stream (stream fn)
  "Read characters from STREAM while FN returns true for their codes.
If it isn't an ordinary string or file stream, don't read any."
  (when (and (vectorp stream)
	     (memq (aref stream 0) '(STRING-STREAM FILE-STREAM))
	     (null (STREAM-unread-buffer stream))
	     (STREAM-openp stream))
    (cl-case (STREAM-read-fn stream)
      (read-string-char
       (let ((position (STREAM-position stream))
	     (end (STREAM-end stream))
	     (string (STREAM-content stream)))
	 (while (and (< position end) (funcall fn (aref string position)))
	   (setq position (1+ position)))
	 (setf (STREAM-position stream) position)))
      (read-file-char
       (with-current-buffer (STREAM-content stream)
	 (let ((position (1+ (STREAM-position stream)))
	       (end (1+ (buffer-size))))
	   (while (and (< position end) (funcall fn (char-after position)))
	     (setq position (1+ position)))
	   (setf (STREAM-position stream) (1- position)))))))
  nil)

(defun unread-native-char (char stream)
  (cond
    ((null (STREAM-position stream))
     (push char (STREAM-unread-buffer stream)))
    ((> (STREAM-position stream) 0)
     (setf (STREAM-position stream) (1- (STREAM-position stream))))))

(defun peek-native-char (stream)
  "Like read-native-char, but leave the character in STREAM."
  (cond
    ((STREAM-unread-buffer stream)
     (first (STREAM-unread-buffer stream)))
    ;; Characters are echoed when they're read.
    ((eq (aref stream 0) 'ECHO-STREAM)
     (PEEK-CHAR nil (ECHO-STREAM-INPUT-STREAM stream) nil :eof))
    ((eq (aref stream 0) 'CONCATENATED-STREAM)
     (let ((char :eof))
       (while (and (eq char :eof) (CONCATENATED-STREAM-STREAMS stream))
	 (setq char (PEEK-CHAR nil (first (CONCATENATED-STREAM-STREAMS stream))
			       nil :eof))
	 (when (eq char :eof)
	   (pop (CONCATENATED-STREAM-STREAMS stream))))
       char))
    (t
     (let ((char (read-native-char stream)))
       (unless (eq char :eof)
	 (unread-native-char char stream))
       char))))

(defun* PEEK-CHAR (&optional peek-type stream (eof-error-p T)
			     eof-value recursive-p)
  (unless (or (memq peek-type '(nil T)) (CHARACTERP peek-type))
    (type-error peek-type '(OR CHARACTER (MEMBER nil T))))
  (let* ((input (input-stream stream))
	 (grayp (gray-stream-p input))
	 (char nil))
    (while (progn
	     (setq char (if grayp
			    (gray-read-result
			     (gray-open-stream-call "STREAM-PEEK-CHAR" input)
			     input nil :eof)
			    (peek-native-char input)))
	     (not (or (eq char :eof)
		      (null peek-type)
		      (if (eq peek-type T)
			  (not (whitespacep char))
			  (CHAR= char peek-type)))))
      (READ-CHAR input))
    (if (eq char :eof)
	(end-of-file input eof-error-p eof-value)
	char)))

(defun* READ-CHAR (&optional stream-designator (eof-error-p T)
			     eof-value recursive-p)
  (let* ((stream (input-stream stream-designator))
	 (char (if (gray-stream-p stream)
		   (gray-read-result
		    (gray-open-stream-call "STREAM-READ-CHAR" stream)
		    stream nil :eof)
		   (read-native-char stream))))
    (if (eq char :eof)
	(end-of-file stream eof-error-p eof-value)
	char)))

(cl:defun read-char-exclusive-ignoring-arg (arg)
  (let ((char (read-char-exclusive)))
    (cl-char (if (eq char 13) 10 char))))

(cl:defun READ-CHAR-NO-HANG (&OPTIONAL stream-designator (eof-error-p T)
				       eof-value recursive-p)
  (let ((stream (input-stream stream-designator)))
    (cond
     ((gray-stream-p stream)
      (gray-read-result (gray-open-stream-call "STREAM-READ-CHAR-NO-HANG" stream)
                        stream eof-error-p eof-value))
     ((eq (STREAM-read-fn stream) #'read-char-exclusive-ignoring-arg)
      (when (LISTEN stream)
        (READ-CHAR stream eof-error-p eof-value recursive-p)))
     (t (READ-CHAR stream eof-error-p eof-value recursive-p)))))

(cl:defun TERPRI (&OPTIONAL stream-designator)
  (let ((stream (output-stream stream-designator)))
    (if (gray-stream-p stream)
        (gray-open-stream-call "STREAM-TERPRI" stream)
      (WRITE-CHAR (ch 10) stream)))
  nil)

(cl:defun FRESH-LINE (&OPTIONAL stream-designator)
  (let ((stream (output-stream stream-designator)))
    (if (gray-stream-p stream)
        (gray-open-stream-call "STREAM-FRESH-LINE" stream)
      (unless (eql (stream-output-column stream) 0)
        (TERPRI stream)
        T))))

(cl:defun UNREAD-CHAR (char &OPTIONAL stream-designator)
  (unless (CHARACTERP char)
    (type-error char 'CHARACTER))
  (let ((stream (input-stream stream-designator)))
    (cond
     ((gray-stream-p stream)
      (gray-open-stream-call "STREAM-UNREAD-CHAR" stream char))
     ((STREAM-read-fn stream)
      (unread-native-char char stream))
     (t
      (wrong-stream stream 'character-input-stream-p))))
  nil)

(cl:defun WRITE-CHAR (char &OPTIONAL stream-designator)
  (unless (CHARACTERP char)
    (type-error char 'CHARACTER))
  (let ((stream (output-stream stream-designator)))
    (if (gray-stream-p stream)
        (gray-open-stream-call "STREAM-WRITE-CHAR" stream char)
      (funcall (or (STREAM-write-fn stream)
		   (wrong-stream stream 'character-output-stream-p))
	       char stream)
      (setf (STREAM-column stream)
	    (if (ch= char 10) 0 (1+ (STREAM-column stream)))))
    char))

(defun character-output-stream-p (stream)
  (let ((output (and (OUTPUT-STREAM-P stream) (output-stream stream))))
    (and output
	 (or (gray-stream-p output) (STREAM-write-fn output))
	 'T)))

(defun stream-output-column (stream)
  "The column the next character written to STREAM goes to."
  (setq stream (output-stream stream))
  (cond
    ((gray-stream-p stream)
     (gray-open-stream-call "STREAM-LINE-COLUMN" stream))
    ((bufferp (STREAM-content stream))
     (with-current-buffer (STREAM-content stream)
       (when (STREAM-position stream)
	 (goto-char (1+ (STREAM-position stream))))
       (current-column)))
    (t
     (STREAM-column stream))))

(defalias 'output-stream-column #'stream-output-column)

(defun line-end-position-in (stream)
  "The index of the next newline or the end of a string or file stream."
  (let ((position (STREAM-position stream)))
    (if (bufferp (STREAM-content stream))
	(with-current-buffer (STREAM-content stream)
	  (goto-char (1+ position))
	  (if (search-forward "\n" nil t)
	      (- (point) 2)
	      (buffer-size)))
	(let ((end (string-search "\n" (STREAM-content stream) position)))
	  (if (and end (< end (STREAM-end stream)))
	      end
	      (STREAM-end stream))))))

(defun read-native-line (stream)
  "Return a host string, and the character or :eof that ended the line."
  (if (and (STREAM-position stream) (STREAM-read-fn stream))
      (let* ((start (STREAM-position stream))
	     (end (line-end-position-in stream))
	     (content (STREAM-content stream)))
	(setf (STREAM-position stream) end)
	(values (if (bufferp content)
		    (with-current-buffer content
		      (buffer-substring-no-properties (1+ start) (1+ end)))
		    (substring content start end))
		(read-native-char stream)))
      (let ((codes nil)
	    (char nil))
	(while (not (or (eq (setq char (read-native-char stream)) :eof)
			(ch= char 10)))
	  (push (CHAR-CODE char) codes))
	(values (host-string (nreverse codes)) char))))

(cl:defun READ-LINE (&OPTIONAL stream-designator (eof-error-p T)
			       eof-value recursive-p)
  (let ((stream (input-stream stream-designator)))
    (if (gray-stream-p stream)
        (MULTIPLE-VALUE-BIND (line eof-p) (gray-open-stream-call "STREAM-READ-LINE" stream)
          (cl:values (if (and eof-p (zerop (length line)))
                         (gray-read-result (kw EOF) stream eof-error-p eof-value)
                       line)
                     eof-p))
      (multiple-value-bind (line end) (read-native-line stream)
	(cond
	  ((not (eq end :eof))
	   (cl:values line nil))
	  ((equal line "")
	   (cl:values (end-of-file stream eof-error-p eof-value) 'T))
	  (t
	   (cl:values line 'T)))))))

(defun write-host-string (string stream)
  "Write an Emacs Lisp string to a native stream from output-stream."
  (let ((fn (STREAM-write-string-fn stream)))
    (cond
      ((equal string ""))
      (fn
       (funcall fn string stream)
       (let* ((length (length string))
	      (i length))
	 (while (and (> i 0) (not (eq (aref string (1- i)) 10)))
	   (setq i (1- i)))
	 (setf (STREAM-column stream)
	       (if (eq i 0)
		   (+ (STREAM-column stream) length)
		   (- length i)))))
      (t
       (mapc (lambda (code) (WRITE-CHAR (cl-char code) stream)) string)))))

(cl:defun WRITE-STRING (string &OPTIONAL stream-designator &KEY (START 0) END)
  (unless (STRINGP string)
    (type-error string 'STRING))
  (let ((stream (output-stream stream-designator))
        (end (check-bounds START END (LENGTH string))))
    (if (gray-stream-p stream)
        (gray-open-stream-call "STREAM-WRITE-STRING" stream string START end)
      (let ((host-string (el-string string)))
	(write-host-string (if (and (eql START 0)
				    (eql end (length host-string)))
			       host-string
			       (substring host-string START end))
			   stream))))
  string)

(cl:defun WRITE-LINE (string &OPTIONAL stream-designator &KEY (START 0) END)
  (WRITE-STRING string stream-designator (kw START) START (kw END) END)
  (TERPRI stream-designator)
  string)

(defun binary-stream-p (stream)
  "True if the elements of a native stream from input-stream or
output-stream are integers.  Decide by the streams it's made of."
  (case (aref stream 0)
    (ECHO-STREAM
     (binary-stream-p (input-stream (ECHO-STREAM-INPUT-STREAM stream))))
    (CONCATENATED-STREAM
     (and (CONCATENATED-STREAM-STREAMS stream)
	  (binary-stream-p
	   (input-stream (first (CONCATENATED-STREAM-STREAMS stream))))))
    (t
     (and (null (STREAM-read-fn stream)) (null (STREAM-write-fn stream))))))

(cl:defun READ-SEQUENCE (seq stream &KEY (START 0) END)
  (let ((input (input-stream (check-stream stream)))
	(end (check-bounds START END (LENGTH seq))))
    (if (gray-stream-p input)
	(gray-open-stream-call "STREAM-READ-SEQUENCE" input seq START end)
	(let ((reader (if (binary-stream-p input) #'READ-BYTE #'READ-CHAR))
	      (tail (and (consp seq) (nthcdr START seq)))
	      (i START)
	      (element nil))
	  (while (and (< i end)
		      (not (eq (setq element (funcall reader input nil :eof))
			       :eof)))
	    (if tail
		(setcar (prog1 tail (setq tail (cdr tail))) element)
		(set-row-major-aref seq i element))
	    (setq i (1+ i)))
	  i))))

(cl:defun WRITE-SEQUENCE (seq stream &KEY (START 0) END)
  (let ((output (output-stream (check-stream stream)))
	(end (check-bounds START END (LENGTH seq))))
    (cond
      ((gray-stream-p output)
       (gray-open-stream-call "STREAM-WRITE-SEQUENCE" output seq START end))
      ((STRINGP seq)
       (WRITE-STRING seq output (kw START) START (kw END) end))
      (t
       (scan-sequence (lambda (element i)
			(if (integerp element)
			    (WRITE-BYTE element output)
			    (WRITE-CHAR element output))
			nil)
		      seq START end nil))))
  seq)

;;; File streams.  An open file's contents are in a buffer.  They're
;;; decoded characters, or the bytes of a binary file, whose elements have
;;; WIDTH bytes each, starting with the least significant one.  Output is
;;; written to the file by CLOSE, FINISH-OUTPUT and FORCE-OUTPUT.

(defun file-stream (stream)
  "The file stream that STREAM is or stands for."
  (check-stream stream)
  (while (vector-and-typep stream 'SYNONYM-STREAM)
    (setq stream (synonym-target stream)))
  (unless (vector-and-typep stream 'FILE-STREAM)
    (type-error stream 'FILE-STREAM))
  stream)

(defun FILE-LENGTH (stream)
  (cond
    ((vector-and-typep stream 'BROADCAST-STREAM)
     (if (BROADCAST-STREAM-STREAMS stream)
	 (FILE-LENGTH (last-broadcast-stream stream))
	 0))
    (t
     (let ((stream (file-stream stream)))
       (unless (bufferp (STREAM-content stream))
	 (stream-error stream))
       (/ (buffer-size (STREAM-content stream)) (FILE-STREAM-width stream))))))

(defun stream-with-position (stream)
  "The stream whose position is STREAM's, or nil if it hasn't any."
  (case (aref stream 0)
    (SYNONYM-STREAM
     (stream-with-position (synonym-target stream)))
    (BROADCAST-STREAM
     (and (BROADCAST-STREAM-STREAMS stream)
	  (stream-with-position (last-broadcast-stream stream))))
    (t
     (and (STREAM-position stream) stream))))

(defun string-output-length (stream)
  "The number of characters in a string output stream, or nil."
  (when (and (eq (aref stream 0) 'STRING-STREAM)
	     (null (STREAM-position stream)))
    (let ((content (STREAM-content stream)))
      (if (listp content)
	  (apply #'+ (mapcar #'length content))
	  (LENGTH content)))))

(defun FILE-POSITION (stream &optional position)
  (check-stream stream)
  (cond
   ((gray-stream-p stream)
    (if position
        (let ((symbol (FIND-SYMBOL "STREAM-FILE-POSITION" "NONTRIVIAL-GRAY-STREAMS")))
          (FUNCALL (FDEFINITION (list 'SETF symbol)) position stream))
      (gray-stream-call "STREAM-FILE-POSITION" stream)))
   ((and (eq (aref stream 0) 'BROADCAST-STREAM)
	 (null (BROADCAST-STREAM-STREAMS stream)))
    (if position nil 0))
   (t
    (let* ((output (string-output-length stream))
	   (stream (stream-with-position stream))
	   (filep (and stream (eq (aref stream 0) 'FILE-STREAM)))
	   (width (if filep (FILE-STREAM-width stream) 1)))
      (cond
	((null stream)
	 (if position nil output))
	((null position)
	 (/ (STREAM-position stream) width))
	(t
	 (let* ((content (STREAM-content stream))
		(end (cond
		       ((bufferp content)	(/ (buffer-size content) width))
		       (t			(STREAM-end stream))))
		(new (cond
		       ((eq position (kw START))	0)
		       ((eq position (kw END))		end)
		       (t				position))))
	   (unless (and (integerp new) (<= 0 new end))
	     (type-error position `(OR (INTEGER 0 ,end)
				       (MEMBER ,(kw START) ,(kw END)))))
	   (setf (STREAM-position stream) (* new width))
	   'T)))))))

(defun FILE-STRING-LENGTH (stream object)
  (check-stream stream)
  (if (vector-and-typep stream 'BROADCAST-STREAM)
      (if (BROADCAST-STREAM-STREAMS stream)
	  (FILE-STRING-LENGTH (last-broadcast-stream stream) object)
	  1)
      (if (CHARACTERP object)
	  1
	  (LENGTH (el-string object)))))

(defun octet-type (element-type)
  "Tell how to store the elements of a binary file: return (SIGNEDP BYTES),
or nil if they're characters."
  (let* ((type (expand-type element-type nil))
	 (name (if (consp type) (first type) type))
	 (bits (and (consp type) (integerp (second type)) (second type))))
    (case name
      ((CHARACTER BASE-CHAR STANDARD-CHAR EXTENDED-CHAR MEMBER)
       nil)
      ((UNSIGNED-BYTE)
       (list nil (/ (+ (or bits 8) 7) 8)))
      ((SIGNED-BYTE)
       (list T (/ (+ (or bits 8) 7) 8)))
      (BIT
       '(nil 1))
      (INTEGER
       (let ((low (and (consp type) (second type)))
	     (high (and (consp type) (third type))))
	 (when (consp low)
	   (setq low (1+ (first low))))
	 (when (consp high)
	   (setq high (1- (first high))))
	 (cond
	   ((and (integerp low) (integerp high))
	    (let ((bits (max (INTEGER-LENGTH low) (INTEGER-LENGTH high))))
	      (if (< low 0)
		  (list T (/ (+ bits 8) 8))
		  (list nil (max 1 (/ (+ bits 7) 8))))))
	   ((and (integerp low) (>= low 0))
	    '(nil 1))
	   (t
	    '(T 1)))))
      (t
       (cond
	 ((eq element-type (kw DEFAULT))		nil)
	 ((cl:values (SUBTYPEP type 'CHARACTER))	nil)
	 ((cl:values (SUBTYPEP type 'UNSIGNED-BYTE))	'(nil 1))
	 ((cl:values (SUBTYPEP type 'INTEGER))		'(T 1))
	 (t
	  (ERROR "Files can't have elements of type ~S." element-type)))))))

(defun external-format-coding-system (external-format)
  (let* ((name (if (consp external-format)
		   (first external-format)
		   external-format))
	 (coding-system (if (eq name (kw DEFAULT))
			    'utf-8
			    (intern (downcase (SYMBOL-NAME name))))))
    (unless (coding-system-p coding-system)
      (ERROR "~S isn't a known external format." external-format))
    (coding-system-change-eol-conversion coding-system 'unix)))

(defun read-file-char (stream)
  (let ((position (STREAM-position stream)))
    (with-current-buffer (STREAM-content stream)
      (if (>= position (buffer-size))
	  :eof
	  (setf (STREAM-position stream) (1+ position))
	  (cl-char (char-after (1+ position)))))))

(defun write-file-string (string stream)
  "Insert STRING, or overwrite what's there."
  (let ((position (STREAM-position stream))
	(length (length string)))
    (with-current-buffer (STREAM-content stream)
      (goto-char (1+ position))
      (unless (eobp)
	(delete-region (point) (min (point-max) (+ (point) length))))
      (insert string))
    (setf (STREAM-position stream) (+ position length)
	  (FILE-STREAM-modifiedp stream) t)))

(defun write-file-char (char stream)
  (write-file-string (string (CHAR-CODE char)) stream))

(defun file-byte-reader (signedp width)
  (lambda (stream)
    (let ((position (STREAM-position stream))
	  (byte 0))
      (with-current-buffer (STREAM-content stream)
	(cond
	  ((> (+ position width) (buffer-size))
	   :eof)
	  (t
	   (dotimes (i width)
	     (setq byte (+ (ash byte 8)
			   (char-after (- (+ position width) i)))))
	   (setf (STREAM-position stream) (+ position width))
	   (if (and signedp (>= byte (ash 1 (1- (* 8 width)))))
	       (- byte (ash 1 (* 8 width)))
	       byte)))))))

(defun file-byte-writer (signedp width)
  (let ((low (if signedp (- (ash 1 (1- (* 8 width)))) 0))
	(high (1- (ash 1 (if signedp (1- (* 8 width)) (* 8 width))))))
    (lambda (byte stream)
      (unless (and (integerp byte) (<= low byte high))
	(type-error byte (list 'INTEGER low high)))
      (let ((bytes (make-string width 0)))
	(dotimes (i width)
	  (aset bytes i (logand byte 255))
	  (setq byte (ash byte -8)))
	(write-file-string bytes stream)))))

(defun save-file-stream (stream)
  "Write the contents of an output file stream to the file."
  (when (FILE-STREAM-modifiedp stream)
    (with-current-buffer (STREAM-content stream)
      (let ((coding-system-for-write (FILE-STREAM-coding-system stream))
	    (write-region-annotate-functions nil)
	    (write-region-post-annotation-function nil)
	    (write-region-inhibit-fsync t))
	(write-region (point-min) (point-max) (FILE-STREAM-truename stream)
		      nil 'silent)))
    (setf (FILE-STREAM-modifiedp stream) nil)))

(defun read-file-into-buffer (file coding-system)
  "A new buffer with the contents of FILE, or an empty one if it's nil."
  (let ((buffer (generate-new-buffer " *file stream*" t)))
    (with-current-buffer buffer
      (when (eq coding-system 'no-conversion)
	(set-buffer-multibyte nil))
      (when file
	(condition-case error-data
	    (let ((coding-system-for-read coding-system)
		  (format-alist nil)
		  (after-insert-file-functions nil))
	      (if (eq coding-system 'no-conversion)
		  (insert-file-contents-literally file)
		  (insert-file-contents file)))
	  (error
	   (kill-buffer buffer)
	   (signal (car error-data) (cdr error-data))))))
    buffer))

(defun open-action (existsp direction if-exists if-does-not-exist)
  "What the arguments of OPEN say to do: nil (return NIL), :error, :new
(start with an empty file), :rename (the same, but keep the old file), or
:old (use the contents)."
  (cl-flet ((choice (value alternatives)
	   (let ((choice (rest (assq value alternatives))))
	     (unless choice
	       (type-error value `(MEMBER ,@(mapcar #'first alternatives))))
	     (first choice))))
    (let ((outputp (memq direction (list (kw OUTPUT) (kw IO)))))
      (cond
	((not existsp)
	 (choice if-does-not-exist
		 `((,(kw ERROR) :error) (,(kw CREATE) :new) (nil nil))))
	(outputp
	 (choice if-exists
		 `((,(kw ERROR) :error) (nil nil)
		   (,(kw NEW-VERSION) :new) (,(kw SUPERSEDE) :new)
		   (,(kw RENAME-AND-DELETE) :new) (,(kw RENAME) :rename)
		   (,(kw OVERWRITE) :old) (,(kw APPEND) :old))))
	(t
	 :old)))))

;;; The standard has :IF-EXISTS default to :NEW-VERSION for pathnames whose
;;; version is :NEWEST, as they all are when parsed.  But files have no
;;; versions here, so that would overwrite them; signal an error instead,
;;; like other implementations.
(cl:defun OPEN (filespec &KEY (DIRECTION (kw INPUT)) (ELEMENT-TYPE 'CHARACTER)
		              (IF-EXISTS (kw ERROR))
			      (IF-DOES-NOT-EXIST nil if-does-not-exist-p)
			      (EXTERNAL-FORMAT (kw DEFAULT)))
  (unless (memq DIRECTION (list (kw INPUT) (kw OUTPUT) (kw IO) (kw PROBE)))
    (type-error DIRECTION
		`(MEMBER ,(kw INPUT) ,(kw OUTPUT) ,(kw IO) ,(kw PROBE))))
  (let* ((pathname (MERGE-PATHNAMES filespec))
	 (file (expand-file-name (physical-filename pathname)))
	 (existsp (file-exists-p file))
	 (binary (octet-type ELEMENT-TYPE))
	 (signedp (first binary))
	 (width (or (second binary) 1))
	 (coding-system (external-format-coding-system EXTERNAL-FORMAT))
	 (inputp (memq DIRECTION (list (kw INPUT) (kw IO))))
	 (outputp (memq DIRECTION (list (kw OUTPUT) (kw IO))))
	 (action (open-action
		  existsp DIRECTION IF-EXISTS
		  (cond
		    (if-does-not-exist-p	IF-DOES-NOT-EXIST)
		    ((eq DIRECTION (kw PROBE))	nil)
		    ((or (not outputp)
			 (memq IF-EXISTS (list (kw OVERWRITE) (kw APPEND))))
		     (kw ERROR))
		    (t				(kw CREATE))))))
    (when binary
      (setq coding-system 'no-conversion))
    (when (or (eq action :error)
	      (and action outputp
		   (or (file-directory-p file) (not (file-writable-p file)))))
      (file-error pathname))
    (when action
      (when (eq action :rename)
	(rename-file file (make-backup-file-name file) t))
      ;; Make the file at once, so that it can be found.
      (when (and (eq action :new) (not existsp))
	(let ((write-region-inhibit-fsync t))
	  (write-region "" nil file nil 'silent)))
      (let ((buffer (unless (eq DIRECTION (kw PROBE))
		      (read-file-into-buffer (and (eq action :old) file)
					     coding-system))))
	(mk-FILE-STREAM
	 (kw openp) (if buffer 'T nil)
	 (kw direction) DIRECTION
	 (kw ELEMENT-TYPE) (if (eq ELEMENT-TYPE (kw DEFAULT))
			       'CHARACTER
			       ELEMENT-TYPE)
	 (kw filename) pathname
	 (kw truename) file
	 (kw external-format) EXTERNAL-FORMAT
	 (kw coding-system) coding-system
	 (kw width) width
	 (kw createdp) (not existsp)
	 (kw modifiedp) (and existsp (memq action '(:new :rename)))
	 (kw content) buffer
	 (kw position) (if (and buffer (eq action :old)
				(eq IF-EXISTS (kw APPEND)) outputp)
			   (buffer-size buffer)
			   0)
	 (kw read-fn) (and inputp (not binary) #'read-file-char)
	 (kw read-byte-fn) (and inputp binary (file-byte-reader signedp width))
	 (kw write-fn) (and outputp (not binary) #'write-file-char)
	 (kw write-string-fn) (and outputp (not binary) #'write-file-string)
	 (kw write-byte-fn) (and outputp binary
				 (file-byte-writer signedp width)))))))

(defun STREAM-EXTERNAL-FORMAT (stream)
  (check-stream stream)
  (cond
    ((gray-stream-p stream)
     (kw DEFAULT))
    ((and (eq (aref stream 0) 'BROADCAST-STREAM)
	  (BROADCAST-STREAM-STREAMS stream))
     (STREAM-EXTERNAL-FORMAT (last-broadcast-stream stream)))
    ((eq (aref stream 0) 'SYNONYM-STREAM)
     (STREAM-EXTERNAL-FORMAT (synonym-target stream)))
    ((eq (aref stream 0) 'FILE-STREAM)
     (FILE-STREAM-external-format stream))
    (t
     (kw DEFAULT))))

(cl:defun CLOSE (stream &KEY ABORT)
  (check-stream stream)
  (cond
    ((gray-stream-p stream)
     (gray-stream-call "STREAM-CLOSE" stream (kw ABORT) ABORT))
    ((STREAM-openp stream)
     (when (eq (aref stream 0) 'FILE-STREAM)
       (unwind-protect
	    (cond
	      ((not ABORT)
	       (save-file-stream stream))
	      ((and (FILE-STREAM-createdp stream)
		    (file-exists-p (FILE-STREAM-truename stream)))
	       (delete-file (FILE-STREAM-truename stream))))
	 (kill-buffer (STREAM-content stream))
	 (setf (STREAM-openp stream) nil)))
     (setf (STREAM-openp stream) nil)
     T)
    (t
     T)))

(defun split-declarations (body)
  "Return the declarations at the start of BODY, and the forms after them."
  (let ((declarations nil))
    (while (and (consp (first body)) (eq (first (first body)) 'DECLARE))
      (push (pop body) declarations))
    (values (nreverse declarations) body)))

(cl:defmacro WITH-OPEN-STREAM ((var stream) &body body)
  (multiple-value-bind (declarations forms) (split-declarations body)
    (with-gensyms (abort)
      `(LET ((,var ,stream))
	 ,@declarations
	 (LET ((,abort T))
	   (UNWIND-PROTECT
		(MULTIPLE-VALUE-PROG1 (PROGN ,@forms)
		  (SETQ ,abort nil))
	     (WHEN ,var
	       (CLOSE ,var ,(kw ABORT) ,abort))))))))

(defmacro* WITH-OPEN-STREAM ((var stream) &body body)
  (with-gensyms (abort)
    `(let ((,var ,stream)
	   (,abort 'T))
       (unwind-protect
	    (prog1 (progn ,@body)
	      (setq ,abort nil))
	 (when ,var
	   (CLOSE ,var (kw ABORT) ,abort))))))

(defmacro* WITH-OPEN-FILE ((stream filespec &rest options) &body body)
  `(WITH-OPEN-STREAM (,stream (OPEN ,filespec ,@options))
     ,@body))

(cl:defmacro WITH-OPEN-FILE ((stream filespec &rest options) &body body)
  `(WITH-OPEN-STREAM (,stream (OPEN ,filespec ,@options))
     ,@body))

(cl:defun LISTEN (&OPTIONAL stream-designator)
  (let ((stream (input-stream stream-designator)))
    (cond
     ((gray-stream-p stream) (gray-open-stream-call "STREAM-LISTEN" stream))
     ((eq (STREAM-read-fn stream) #'read-char-exclusive-ignoring-arg)
      (not (sit-for 0)))
     (t (if (eq (PEEK-CHAR nil stream nil :eof) :eof) nil 'T)))))

(defun CLEAR-INPUT (&optional stream-designator)
  (let ((stream (input-stream stream-designator)))
    (cond
     ((gray-stream-p stream) (gray-open-stream-call "STREAM-CLEAR-INPUT" stream))
     ((eq (STREAM-read-fn stream) #'read-char-exclusive-ignoring-arg)
      (while (LISTEN stream)
        (READ-CHAR stream)))))
  nil)

(defun flush-output (stream gray-operation)
  (cond
    ((gray-stream-p stream)
     (when (gray-output-stream-p stream)
       (gray-stream-call gray-operation stream)))
    ((eq (aref stream 0) 'BROADCAST-STREAM)
     (dolist (component (BROADCAST-STREAM-STREAMS stream))
       (flush-output (output-stream component) gray-operation)))
    ((eq (aref stream 0) 'FILE-STREAM)
     (save-file-stream stream)))
  nil)

(defun FINISH-OUTPUT (&optional stream-designator)
  (flush-output (output-stream stream-designator) "STREAM-FINISH-OUTPUT"))

(defun FORCE-OUTPUT (&optional stream-designator)
  (flush-output (output-stream stream-designator) "STREAM-FORCE-OUTPUT"))

(defun CLEAR-OUTPUT (&optional stream-designator)
  (let ((stream (output-stream stream-designator)))
    (when (gray-output-stream-p stream)
      (gray-stream-call "STREAM-CLEAR-OUTPUT" stream)))
  nil)

(defun Y-OR-N-P (&optional format &rest args)
  (when format
    (FRESH-LINE *QUERY-IO*)
    (apply #'FORMAT *QUERY-IO* format args))
  (catch 'Y-OR-N-P
    (loop
     (let ((char (READ-CHAR *QUERY-IO*)))
       (cond
	 ((CHAR-EQUAL char (ch 89))
	  (throw 'Y-OR-N-P T))
	 ((CHAR-EQUAL char (ch 78))
	  (throw 'Y-OR-N-P nil))
	 (t
	  (WRITE-LINE "Please answer 'y' or 'n'. " *QUERY-IO*)))))))

(defun YES-OR-NO-P (&optional format &rest args)
  (when format
    (FRESH-LINE *QUERY-IO*)
    (apply #'FORMAT *QUERY-IO* format args))
  (catch 'YES-OR-NO-P
    (loop
     (let ((line (READ-LINE *QUERY-IO*)))
       (cond
	 ((STRING-EQUAL line "yes")
	  (throw 'YES-OR-NO-P T))
	 ((STRING-EQUAL line "no")
	  (throw 'YES-OR-NO-P nil))
	 (t
	  (WRITE-LINE "Please answer 'yes' or 'no'. " *QUERY-IO*)))))))

(defun MAKE-SYNONYM-STREAM (symbol)
  (unless (SYMBOLP symbol)
    (type-error symbol 'SYMBOL))
  (mk-SYNONYM-STREAM (kw SYMBOL) symbol))

;;; SYNONYM-STREAM-SYMBOL defined by defstruct.

;;; BROADCAST-STREAM-STREAMS defined by defstruct.

(defun MAKE-BROADCAST-STREAM (&rest streams)
  (mapc #'check-output-stream streams)
  (cl-flet ((for-all (function)
	   (lambda (object stream)
	     (dolist (component (BROADCAST-STREAM-STREAMS stream))
	       (funcall function object component)))))
    (mk-BROADCAST-STREAM
     (kw direction) (kw OUTPUT)
     (kw STREAMS) streams
     (kw write-fn) (for-all #'WRITE-CHAR)
     (kw write-string-fn) (for-all #'WRITE-STRING)
     (kw write-byte-fn) (for-all #'WRITE-BYTE))))

(defun MAKE-TWO-WAY-STREAM (input output)
  (mk-TWO-WAY-STREAM
   (kw direction) (kw IO)
   (kw INPUT-STREAM) (check-input-stream input)
   (kw OUTPUT-STREAM) (check-output-stream output)))

;;; TWO-WAY-STREAM-INPUT-STREAM and TWO-WAY-STREAM-OUTPUT-STREAM
;;; defined by defstruct.

;;; ECHO-STREAM-INPUT-STREAM and ECHO-STREAM-OUTPUT-STREAM defined
;;; by defstruct.

(defun MAKE-ECHO-STREAM (input output)
  (cl-flet ((echo (reader writer)
	   (lambda (stream)
	     (let ((object (funcall reader (ECHO-STREAM-INPUT-STREAM stream)
				    nil :eof)))
	       (unless (eq object :eof)
		 (funcall writer object (ECHO-STREAM-OUTPUT-STREAM stream)))
	       object))))
    (mk-ECHO-STREAM
     (kw direction) (kw IO)
     (kw INPUT-STREAM) (check-input-stream input)
     (kw OUTPUT-STREAM) (check-output-stream output)
     (kw read-fn) (echo #'READ-CHAR #'WRITE-CHAR)
     (kw read-byte-fn) (echo #'READ-BYTE #'WRITE-BYTE))))

;;; CONCATENATED-STREAM-STREAMS defined by defstruct.

(defun MAKE-CONCATENATED-STREAM (&rest streams)
  (mapc #'check-input-stream streams)
  (cl-flet ((in-turn (reader)
	   (lambda (stream)
	     (let ((object :eof))
	       (while (and (eq object :eof)
			   (CONCATENATED-STREAM-STREAMS stream))
		 (setq object (funcall reader
				       (first (CONCATENATED-STREAM-STREAMS
					       stream))
				       nil :eof))
		 (when (eq object :eof)
		   (pop (CONCATENATED-STREAM-STREAMS stream))))
	       object))))
    (mk-CONCATENATED-STREAM
     (kw direction) (kw INPUT)
     (kw STREAMS) streams
     (kw read-fn) (in-turn #'READ-CHAR)
     (kw read-byte-fn) (in-turn #'READ-BYTE))))

(defun read-string-char (stream)
  (let ((position (STREAM-position stream)))
    (if (>= position (STREAM-end stream))
	:eof
	(setf (STREAM-position stream) (1+ position))
	(cl-char (aref (STREAM-content stream) position)))))

(cl:defun MAKE-STRING-INPUT-STREAM (string &OPTIONAL (start 0) end)
  (unless (STRINGP string)
    (type-error string 'STRING))
  (setq end (check-bounds start end (LENGTH string)))
  (mk-STRING-STREAM
   (kw direction) (kw INPUT)
   (kw content) (el-string string)
   (kw position) start
   (kw end) end
   (kw read-fn) #'read-string-char))

;;; The content of a string output stream is a list of strings in reverse.
(cl:defun MAKE-STRING-OUTPUT-STREAM (&KEY (ELEMENT-TYPE 'CHARACTER))
  (mk-STRING-STREAM
   (kw direction) (kw OUTPUT)
   (kw ELEMENT-TYPE) ELEMENT-TYPE
   (kw write-fn) (lambda (char stream)
		   (push (string (CHAR-CODE char)) (STREAM-content stream)))
   (kw write-string-fn) (lambda (string stream)
			  (push string (STREAM-content stream)))))

(defun GET-OUTPUT-STREAM-STRING (stream)
  (unless (and (vector-and-typep stream 'STRING-STREAM)
	       (listp (STREAM-content stream)))
    (type-error stream '(AND STRING-STREAM (SATISFIES OUTPUT-STREAM-P))))
  (prog1 (if (and (null (STREAM-ELEMENT-TYPE stream))
		  (null (STREAM-content stream)))
	     (vector-from-list nil nil)
	     (apply #'concat (nreverse (STREAM-content stream))))
    (setf (STREAM-content stream) nil
	  (STREAM-column stream) 0)))

(cl:defun expand-with-input-from-string (var string body &KEY (START 0) END
								INDEX)
  (multiple-value-bind (declarations forms) (split-declarations body)
    `(WITH-OPEN-STREAM (,var (MAKE-STRING-INPUT-STREAM ,string ,START ,END))
       ,@declarations
       ,@(if INDEX
	     `((MULTIPLE-VALUE-PROG1 (PROGN ,@forms)
		 (SETF ,INDEX (FILE-POSITION ,var))))
	     forms))))

(cl:defmacro WITH-INPUT-FROM-STRING ((var string &rest options) &body body)
  (apply #'expand-with-input-from-string var string body options))

(defmacro* WITH-OUTPUT-TO-STRING ((var &optional string) &body body)
  (if string
      `(WITH-OPEN-STREAM (,var (make-fill-pointer-output-stream ,string))
	 ,@body)
      `(WITH-OPEN-STREAM (,var (MAKE-STRING-OUTPUT-STREAM))
	 ,@body
	 (GET-OUTPUT-STREAM-STRING ,var))))

(cl:defun expand-with-output-to-string (var string body &KEY (ELEMENT-TYPE '(QUOTE CHARACTER)))
  (if string
      `(WITH-OPEN-STREAM (,var (make-fill-pointer-output-stream
				,string ,ELEMENT-TYPE))
	 ,@body)
      (multiple-value-bind (declarations forms) (split-declarations body)
	`(WITH-OPEN-STREAM (,var (MAKE-STRING-OUTPUT-STREAM
				  ,(kw ELEMENT-TYPE) ,ELEMENT-TYPE))
	   ,@declarations
	   ,@forms
	   (GET-OUTPUT-STREAM-STRING ,var)))))

(cl:defmacro WITH-OUTPUT-TO-STRING ((var &optional string &rest options) &body body)
  (apply #'expand-with-output-to-string var string body options))

(DEFVAR *DEBUG-IO* nil)
(DEFVAR *ERROR-OUTPUT* nil)
(DEFVAR *QUERY-IO* nil)
;;; *STANDARD-INPUT* defined above.
;;; *STANDARD-OUTPUT* defined above.
(DEFVAR *TRACE-OUTPUT* nil)
;;; *TERMINAL-IO* defined above.

;;; STREAM-ERROR, STREAM-ERROR-STREAM, and END-OF-FILE defined by
;;; cl-conditions.el.


(defun make-buffer-output-stream (buffer)
  (MAKE-STREAM (kw direction) (kw OUTPUT)
	       (kw content) buffer
	       (kw write-fn) (lambda (char stream)
			       (with-current-buffer (STREAM-content stream)
				 (insert (el-char char)))
			       (when (ch= char 10)
				 (sit-for 0)))
	       (kw write-string-fn) (lambda (string stream)
				      (with-current-buffer
					  (STREAM-content stream)
					(insert string))
				      (when (string-search "\n" string)
					(sit-for 0)))))

(defun make-buffer-input-stream (buffer)
  (MAKE-STREAM
   (kw direction) (kw INPUT)
   (kw content) buffer
   (kw position) 0
   (kw read-fn) #'read-file-char))

(defun make-read-char-exclusive-input-stream ()
  (MAKE-STREAM (kw direction) (kw INPUT)
	       (kw read-fn) #'read-char-exclusive-ignoring-arg))

(defun make-fill-pointer-output-stream (string &optional element-type)
  "A stream whose output is added to STRING, which has a fill pointer."
  (unless (STRINGP string)
    (type-error string 'STRING))
  (check-has-fill-pointer string)
  (let ((stream (mk-STRING-STREAM
		 (kw direction) (kw OUTPUT)
		 (kw content) string
		 (kw write-fn) (lambda (char stream)
				 (VECTOR-PUSH-EXTEND
				  char (STREAM-content stream)))))
	(newline (POSITION (ch 10) string (kw FROM-END) T)))
    (setf (STREAM-column stream) (- (LENGTH string)
				    (if newline (1+ newline) 0)))
    stream))

(defun make-princ-stream ()
  (MAKE-STREAM (kw direction) (kw OUTPUT)
	       (kw write-fn) (lambda (char stream)
			       (princ (string (el-char char))))
	       (kw write-string-fn) (lambda (string stream)
				      (princ string))))

;;; *STANDARD-OUTPUT* (and the error/trace streams that default to it)
;;; must never be nil: CL code loaded straight on top of load-cl.el, with
;;; no interactive frontend (M-x emacs-cl) or batch driver (emcl.el) yet
;;; started, can still legitimately print (e.g. informational messages
;;; during bootstrap).  A frontend's own (setq *STANDARD-OUTPUT* ...)
;;; still simply overrides this.
(setq *STANDARD-OUTPUT* (make-princ-stream)
      *ERROR-OUTPUT* *STANDARD-OUTPUT*
      *TRACE-OUTPUT* *STANDARD-OUTPUT*)
