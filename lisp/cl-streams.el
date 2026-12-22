;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 21, Streams.

(IN-PACKAGE "EMACS-CL")

(DEFSTRUCT (STREAM (:predicate STREAMP) (:copier nil))
  (openp T)
  (ELEMENT-TYPE 'CHARACTER)
  direction
  content
  (position 0)
  end
  fresh-line-p
  (column 0)
  (unread-buffer nil)
  read-fn
  write-fn)

(defalias 'native-stream-p (symbol-function 'STREAMP))
(defalias 'native-stream-element-type (symbol-function 'STREAM-ELEMENT-TYPE))

(defvar *gray-stream-class* nil)
(defvar *gray-input-stream-class* nil)
(defvar *gray-output-stream-class* nil)

(defun gray-stream-p (stream)
  (and *gray-stream-class*
       (clos-instance-p stream)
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

(defun STREAM-ELEMENT-TYPE (stream)
  (if (gray-stream-p stream)
      (gray-stream-call "STREAM-ELEMENT-TYPE" stream)
    (native-stream-element-type stream)))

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
(defstream FILE-STREAM filename)
(defstream STRING-STREAM string)
(defstream SYNONYM-STREAM SYMBOL)
(defstream TWO-WAY-STREAM INPUT-STREAM OUTPUT-STREAM)

(defun stream-error (stream)
  (ERROR 'STREAM-ERROR (kw STREAM) stream))

(DEFVAR *STANDARD-INPUT* nil)

(DEFVAR *STANDARD-OUTPUT* nil)

(DEFVAR *TERMINAL-IO* nil)

(defun input-stream (designator)
  (case designator
    ((nil)	*STANDARD-INPUT*)
    ((T t)	*TERMINAL-IO*)
    (t		designator)))

(defun output-stream (designator)
  (case designator
    ((nil)	*STANDARD-OUTPUT*)
    ((T t)	*TERMINAL-IO*)
    (t		designator)))

(defun INPUT-STREAM-P (stream)
  (if (gray-stream-p stream)
      (gray-input-stream-p stream)
    (let ((direction (STREAM-direction stream)))
      (or (eq direction (kw INPUT))
	  (eq direction (kw IO))))))

(defun OUTPUT-STREAM-P (stream)
  (if (gray-stream-p stream)
      (gray-output-stream-p stream)
      (let ((direction (STREAM-direction stream)))
        (or (eq direction (kw OUTPUT))
	    (eq direction (kw IO))))))

(defun INTERACTIVE-STREAM-P (stream)
  (unless (gray-stream-p stream)
    (ecase (TYPE-OF stream)
      (STREAM T)
      ((BROADCAST-STREAM CONCATENATED-STREAM FILE-STREAM STRING-STREAM) nil)
      (ECHO-STREAM (INTERACTIVE-STREAM-P (ECHO-STREAM-INPUT-STREAM stream)))
      (SYNONYM-STREAM
       (INTERACTIVE-STREAM-P (symbol-value (SYNONYM-STREAM-SYMBOL stream))))
      (TWO-WAY-STREAM
       (and (INTERACTIVE-STREAM-P (TWO-WAY-STREAM-INPUT-STREAM stream))
            (INTERACTIVE-STREAM-P (TWO-WAY-STREAM-OUTPUT-STREAM stream)))))))

(defun OPEN-STREAM-P (stream)
  (if (gray-stream-p stream)
      (gray-stream-call "STREAM-OPEN-P" stream)
    (STREAM-openp stream)))

(defun gray-read-result (result stream eof-error-p eof-value)
  (if (eq result (kw EOF))
      (if eof-error-p
          (ERROR 'END-OF-FILE (kw STREAM) stream)
        eof-value)
    result))

(defun* READ-BYTE (stream &optional (eof-error-p T) eof-value)
  (if (gray-stream-p stream)
      (gray-read-result (gray-open-stream-call "STREAM-READ-BYTE" stream)
                        stream eof-error-p eof-value)
    (let ((char (READ-CHAR stream eof-error-p nil)))
      (if char (CHAR-CODE char) eof-value))))

(defun WRITE-BYTE (byte stream)
  (if (gray-stream-p stream)
      (gray-open-stream-call "STREAM-WRITE-BYTE" stream byte)
    (WRITE-CHAR (ch byte) stream))
  byte)

(defun* PEEK-CHAR (&optional peek-type stream (eof-error-p T)
			     eof-value recursive-p)
  (let ((input (input-stream stream)))
    (when (and (null peek-type) (gray-stream-p input))
      (return-from PEEK-CHAR
        (gray-read-result (gray-open-stream-call "STREAM-PEEK-CHAR" input)
                          input eof-error-p eof-value))))
  (loop
   (let ((char (READ-CHAR stream eof-error-p eof-value recursive-p)))
     (cond
       ((EQL char eof-value)
	(return-from PEEK-CHAR eof-value))
       ((or (eq peek-type nil)
	    (and (eq peek-type T) (not (whitespacep char)))
	    (and (not (eq peek-type T)) (CHAR= char peek-type)))
	(UNREAD-CHAR char stream)
	(return-from PEEK-CHAR char))))))

(defun* READ-CHAR (&optional stream-designator (eof-error-p T)
			     eof-value recursive-p)
  (let ((stream (input-stream stream-designator)))
    (when (gray-stream-p stream)
      (return-from READ-CHAR
        (gray-read-result (gray-open-stream-call "STREAM-READ-CHAR" stream)
                          stream eof-error-p eof-value)))
    (when (STREAM-unread-buffer stream)
      (return-from READ-CHAR (pop (STREAM-unread-buffer stream))))
    (let* ((fn (STREAM-read-fn stream))
	   (char (funcall (or fn (stream-error stream)) stream)))
      (if (eq char :eof)
	  (if eof-error-p
	      (ERROR 'END-OF-FILE (kw STREAM) stream)
	      eof-value)
	  char))))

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
     ((eq (STREAM-read-fn stream) (cl:function read-char-exclusive-ignoring-arg))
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
      (unless (if (bufferp (STREAM-content stream))
	          (with-current-buffer (STREAM-content stream)
	            (or (bobp) (eql (char-before (point)) (ch 10))))
	          (STREAM-fresh-line-p stream))
        (TERPRI stream)
        T))))

(cl:defun UNREAD-CHAR (char &OPTIONAL stream-designator)
  (let ((stream (input-stream stream-designator)))
    (cond
     ((gray-stream-p stream) (gray-open-stream-call "STREAM-UNREAD-CHAR" stream char))
     ((STREAM-position stream)
      (when (> (STREAM-position stream) 0)
        (decf (STREAM-position stream))))
     (t (push char (STREAM-unread-buffer stream))))))

(cl:defun WRITE-CHAR (char &OPTIONAL stream-designator)
  (let ((stream (output-stream stream-designator)))
    (if (gray-stream-p stream)
        (gray-open-stream-call "STREAM-WRITE-CHAR" stream char)
      (let ((fn (STREAM-write-fn stream)))
        (unless fn
          (stream-error stream))
        (funcall fn char stream)
        (if (setf (STREAM-fresh-line-p stream) (ch= char 10))
            (setf (STREAM-column stream) 0)
          (incf (STREAM-column stream)))))
    char))

(defun stream-output-column (stream)
  "The column the next character written to STREAM goes to."
  (case (aref stream 0)
    (SYNONYM-STREAM
     (output-stream-column (symbol-value (SYNONYM-STREAM-SYMBOL stream))))
    (TWO-WAY-STREAM
     (output-stream-column (TWO-WAY-STREAM-OUTPUT-STREAM stream)))
    (t
     (if (bufferp (STREAM-content stream))
         (with-current-buffer (STREAM-content stream)
           (current-column))
       (STREAM-column stream)))))

(defun output-stream-column (stream)
  (if (gray-stream-p stream)
      (gray-open-stream-call "STREAM-LINE-COLUMN" stream)
    (stream-output-column stream)))

(cl:defun READ-LINE (&OPTIONAL stream-designator (eof-error-p T)
			       eof-value recursive-p)
  (let ((stream (input-stream stream-designator)))
    (if (gray-stream-p stream)
        (MULTIPLE-VALUE-BIND (line eof-p) (gray-open-stream-call "STREAM-READ-LINE" stream)
          (cl:values (if (and eof-p (zerop (length line)))
                         (gray-read-result (kw EOF) stream eof-error-p eof-value)
                       line)
                     eof-p))
      (let ((line ""))
        (catch 'READ-LINE
          (loop
           (let ((char (READ-CHAR stream eof-error-p eof-value recursive-p)))
             (cond
              ((EQL char eof-value)
               (throw 'READ-LINE
                 (cl:values (if (= (length line) 0) eof-value line) t)))
              ((ch= char 10)
               (throw 'READ-LINE (cl:values line nil))))
             (setq line (concat line (list (CHAR-CODE char)))))))))))

(cl:defun WRITE-STRING (string &OPTIONAL stream-designator &KEY (START 0) END)
  (let ((stream (output-stream stream-designator))
        (end (or END (LENGTH string))))
    (if (gray-stream-p stream)
        (gray-open-stream-call "STREAM-WRITE-STRING" stream string START end)
      (do ((i START (1+ i)))
          ((>= i end))
        (WRITE-CHAR (CHAR string i) stream))))
  string)

(cl:defun WRITE-LINE (string &OPTIONAL stream-designator &KEY (START 0) END)
  (let ((stream (output-stream stream-designator)))
    (WRITE-STRING string stream (kw START) START (kw END) END)
    (TERPRI stream)
    string))

(cl:defun READ-SEQUENCE (seq stream &KEY (START 0) END)
  (unless END
    (setq END (LENGTH seq)))
  (if (gray-stream-p stream)
      (gray-open-stream-call "STREAM-READ-SEQUENCE" stream seq START END)
    (catch 'READ-SEQUENCE
      (do ((i START (1+ i)))
          ((eq i END) i)
        (let ((char (READ-CHAR stream nil)))
          (if (null char)
              (throw 'READ-SEQUENCE i)
            (setf (ELT seq i) char)))))))

(cl:defun WRITE-SEQUENCE (seq stream &KEY (START 0) END)
  (unless END
    (setq END (LENGTH seq)))
  (if (gray-stream-p stream)
      (gray-open-stream-call "STREAM-WRITE-SEQUENCE" stream seq START END)
    (do ((i START (1+ i)))
        ((eq i END))
      (WRITE-CHAR (ELT seq i) stream)))
  seq)

(defun FILE-LENGTH (stream)
  (unless (TYPEP stream 'FILE-STREAM)
    (type-error stream 'FILE-STREAM))
  (let ((len (file-attributes (FILE-STREAM-filename stream))))
    (cond
      ((integerp len)	len)
      ((null len)	nil)
      ;; TODO: return integer
      ((floatp len)	len)
      (t		(error "?")))))

(defun FILE-POSITION (stream &optional position)
  (cond
   ((gray-stream-p stream)
    (if position
        (let ((symbol (FIND-SYMBOL "STREAM-FILE-POSITION" "NONTRIVIAL-GRAY-STREAMS")))
          (FUNCALL (FDEFINITION (list 'SETF symbol)) position stream))
      (gray-stream-call "STREAM-FILE-POSITION" stream)))
   (position
      ;; TODO: implement setting position
    (setf (STREAM-position stream) position)
    T)
   (t (STREAM-position stream))))

(defun FILE-STRING-LENGTH (stream object)
  (LENGTH (let ((s (MAKE-STRING-OUTPUT-STREAM)))
	    (unwind-protect
		 (PRINT object s)
	      (CLOSE s)))))

(cl:defun OPEN (filespec &KEY (DIRECTION (kw INPUT)) (ELEMENT-TYPE 'CHARACTER)
		              IF-EXISTS IF-DOES-NOT-EXIST
			      (EXTERNAL-FORMAT (kw DEFAULT)))
  (setq filespec (NAMESTRING (physical-pathname filespec)))
  (mk-FILE-STREAM
   (kw direction) DIRECTION
   (kw filename) filespec
   (kw content) (let ((buffer (create-file-buffer filespec)))
		  (when (eq DIRECTION (kw INPUT))
		    (save-current-buffer
		      (set-buffer buffer)
                      (if (memq ELEMENT-TYPE '(CHARACTER BASE-CHAR STANDARD-CHAR))
                          (let ((coding-system-for-read 'utf-8-unix))
                            (insert-file-contents filespec))
                        (set-buffer-multibyte nil)
                        (insert-file-contents-literally filespec))))
		  buffer)
   (kw position) 0
   (kw read-fn)
     (lambda (stream)
       (save-current-buffer
	 (set-buffer (STREAM-content stream))
	 (if (= (STREAM-position stream) (buffer-size))
	     :eof
	     (cl-char (char-after (incf (STREAM-position stream)))))))
   (kw write-fn)
     (lambda (char stream)
       (with-current-buffer (STREAM-content stream)
	 (goto-char (incf (STREAM-position stream)))
	 (insert (el-char char))))))

(defun STREAM-EXTERNAL-FORMAT (stream)
  (kw DEFAULT))

(defmacro* WITH-OPEN-FILE ((stream filespec &rest options) &body body)
  `(WITH-OPEN-STREAM (,stream (OPEN ,filespec ,@options))
     ,@body))

(cl:defmacro WITH-OPEN-FILE ((stream filespec &rest options) &body body)
  `(WITH-OPEN-STREAM (,stream (OPEN ,filespec ,@options))
     ,@body))

(cl:defun CLOSE (stream &KEY ABORT)
  (cond
    ((gray-stream-p stream)
     (gray-stream-call "STREAM-CLOSE" stream (kw ABORT) ABORT))
    ((STREAM-openp stream)
     (when (and (TYPEP stream 'FILE-STREAM)
		(OUTPUT-STREAM-P stream))
       (save-current-buffer
	 (set-buffer (STREAM-content stream))
	 (write-region 1 (1+ (buffer-size)) (FILE-STREAM-filename stream))))
     (when (bufferp (STREAM-content stream))
       (kill-buffer (STREAM-content stream)))
     (setf (STREAM-openp stream) nil)
     T)
    (t
     nil)))

(cl:defmacro WITH-OPEN-STREAM ((var stream) &body body)
  `(LET ((,var ,stream))
     (UNWIND-PROTECT
	  (PROGN ,@body)
       (CLOSE ,var))))

(defmacro* WITH-OPEN-STREAM ((var stream) &body body)
  `(let ((,var ,stream))
     (unwind-protect
	  (progn ,@body)
       (CLOSE ,var))))

(cl:defun LISTEN (&OPTIONAL stream-designator)
  (let ((stream (input-stream stream-designator)))
    (cond
     ((gray-stream-p stream) (gray-open-stream-call "STREAM-LISTEN" stream))
     ((eq (STREAM-read-fn stream) (cl:function read-char-exclusive-ignoring-arg))
      (not (sit-for 0)))
     (t (not (eq (PEEK-CHAR nil stream nil :eof) :eof))))))

(defun CLEAR-INPUT (&optional stream-designator)
  (let ((stream (input-stream stream-designator)))
    (cond
     ((gray-stream-p stream) (gray-open-stream-call "STREAM-CLEAR-INPUT" stream))
     ((eq (STREAM-read-fn stream) (cl:function read-char-exclusive-ignoring-arg))
      (while (LISTEN stream)
        (READ-CHAR stream)))))
  nil)

(defun FINISH-OUTPUT (&optional stream-designator)
  (let ((stream (output-stream stream-designator)))
    (when (gray-output-stream-p stream)
      (gray-stream-call "STREAM-FINISH-OUTPUT" stream)))
  nil)

(defun FORCE-OUTPUT (&optional stream-designator)
  (let ((stream (output-stream stream-designator)))
    (when (gray-output-stream-p stream)
      (gray-stream-call "STREAM-FORCE-OUTPUT" stream)))
  nil)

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
	  (WRITE-LINE "Please answer 'y' or 'n'. ")))))))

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
	  (WRITE-LINE "Please answer 'yes' or 'no'. ")))))))

(defun MAKE-SYNONYM-STREAM (symbol)
  (mk-SYNONYM-STREAM
   (kw SYMBOL) symbol
   (kw read-fn)
     (lambda (stream)
       (let ((s (symbol-value (SYNONYM-STREAM-SYMBOL stream))))
	 (funcall (STREAM-read-fn s) s)))
   (kw write-fn)
     (lambda (char stream)
       (let ((s (symbol-value (SYNONYM-STREAM-SYMBOL stream))))
	 (funcall (STREAM-read-fn s) char s)))))

;;; SYNONYM-STREAM-SYMBOL defined by defstruct.

;;; BROADCAST-STREAM-STREAMS defined by defstruct.

(defun MAKE-BROADCAST-STREAM (&rest streams)
  (mk-BROADCAST-STREAM
   (kw direction) (kw OUTPUT)
   (kw STREAMS) streams
   (kw write-fn) (lambda (char stream)
		   (dolist (s (BROADCAST-STREAM-STREAMS stream))
		     (WRITE-CHAR char s)))))

(defun MAKE-TWO-WAY-STREAM (input output)
  (mk-TWO-WAY-STREAM
   (kw direction) (kw IO)
   (kw INPUT-STREAM) input
   (kw OUTPUT-STREAM) output
   (kw read-fn)
     (lambda (stream)
       (READ-CHAR (TWO-WAY-STREAM-INPUT-STREAM stream)))
   (kw write-fn)
     (lambda (char stream)
       (WRITE-CHAR char (TWO-WAY-STREAM-OUTPUT-STREAM stream)))))

;;; TWO-WAY-STREAM-INPUT-STREAM and TWO-WAY-STREAM-OUTPUT-STREAM
;;; defined by defstruct.

;;; ECHO-STREAM-INPUT-STREAM and ECHO-STREAM-OUTPUT-STREAM defined
;;; by defstruct.

(defun MAKE-ECHO-STREAM (input output)
  (mk-ECHO-STREAM
   (kw direction) (kw INPUT)
   (kw INPUT-STREAM) input
   (kw OUTPUT-STREAM) output
   (kw read-fn)
     (lambda (stream)
       (let ((char (READ-CHAR (ECHO-STREAM-INPUT-STREAM stream))))
	 (WRITE-CHAR char (ECHO-STREAM-OUTPUT-STREAM stream))
	 char))))

;;; CONCATENATED-STREAM-STREAMS defined by defstruct.

(defun MAKE-CONCATENATED-STREAM (&rest streams)
  (mk-CONCATENATED-STREAM
   (kw direction) (kw INPUT)
   (kw STREAMS) streams
   (kw read-fn)
     (lambda (stream)
       (let ((streams (CONCATENATED-STREAM-STREAMS stream)))
	 (if (null streams)
	     :eof
	     (let ((char (READ-CHAR (first streams) nil)))
	       (if (null char)
		   (progn
		     (pop (CONCATENATED-STREAM-STREAMS stream))
		     (funcall (STREAM-read-fn stream) stream))
		   char)))))))

(defun GET-OUTPUT-STREAM-STRING (stream)
  (let ((contents (STRING-STREAM-string stream)))
    (if (listp contents)
        (prog1 (concat (nreverse contents))
          (setf (STRING-STREAM-string stream) nil
                (STREAM-fresh-line-p stream) T
                (STREAM-column stream) 0))
      contents)))

(cl:defun MAKE-STRING-INPUT-STREAM (string &OPTIONAL (start 0) end)
  (mk-STRING-STREAM
   (kw direction) (kw INPUT)
   (kw string) (if (> (length string) 0) string :eof)
   (kw position) start
   (kw end) (or end (LENGTH string))
   (kw read-fn)
     (lambda (stream)
       (cond
	 ((eq (STRING-STREAM-string stream) :eof)
	  :eof)
	 ((= (STREAM-position stream) (STREAM-end stream))
	  (setf (STRING-STREAM-string stream) :eof))
	 (t
	  (CHAR (STRING-STREAM-string stream)
		(1- (incf (STREAM-position stream)))))))))

(cl:defun MAKE-STRING-OUTPUT-STREAM (&KEY (ELEMENT-TYPE 'CHARACTER))
  (mk-STRING-STREAM
   (kw direction) (kw OUTPUT)
   (kw fresh-line-p) T
   (kw write-fn)
     (lambda (char stream)
       (setf (STRING-STREAM-string stream)
             (cons (el-char char) (STRING-STREAM-string stream))))))

(cl:defun expand-with-input-from-string (var string body &KEY (START 0) END INDEX)
  (let ((body `(LOCALLY ,@body)))
    `(WITH-OPEN-STREAM (,var (MAKE-STRING-INPUT-STREAM ,string ,START ,END))
       ,(if INDEX
            `(MULTIPLE-VALUE-PROG1 ,body
               (SETQ ,INDEX (FILE-POSITION ,var)))
          body))))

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
      `(WITH-OPEN-STREAM (,var (make-fill-pointer-output-stream ,string))
	 (LOCALLY ,@body))
      `(WITH-OPEN-STREAM (,var (MAKE-STRING-OUTPUT-STREAM
				,(kw ELEMENT-TYPE) ,ELEMENT-TYPE))
	 (LOCALLY ,@body)
	 (GET-OUTPUT-STREAM-STRING ,var))))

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
				 (sit-for 0)))))

(defun make-buffer-input-stream (buffer)
  (MAKE-STREAM
   (kw direction) (kw INPUT)
   (kw content) buffer
   (kw position) 0
   (kw read-fn)
   (lambda (stream)
     (with-current-buffer (STREAM-content stream)
       (if (= (STREAM-position stream) (buffer-size))
	   :eof
	   (cl-char (char-after (incf (STREAM-position stream)))))))))

(defun make-read-char-exclusive-input-stream ()
  (MAKE-STREAM (kw direction) (kw INPUT)
	       (kw read-fn) (cl:function read-char-exclusive-ignoring-arg)
	       (kw position) nil))

(defun make-fill-pointer-output-stream (string)
  (mk-STRING-STREAM (kw direction) (kw OUTPUT)
		    (kw string) string
		    (kw write-fn) (lambda (char stream)
				    (VECTOR-PUSH-EXTEND
				     char
				     (STRING-STREAM-string stream)))))

(defun make-princ-stream ()
  (MAKE-STREAM (kw direction) (kw OUTPUT)
	       (kw write-fn)
	         (lambda (char stream) (princ (string (el-char char))))))

;;; *STANDARD-OUTPUT* (and the error/trace streams that default to it)
;;; must never be nil: CL code loaded straight on top of load-cl.el, with
;;; no interactive frontend (M-x emacs-cl) or batch driver (emcl.el) yet
;;; started, can still legitimately print (e.g. informational messages
;;; during bootstrap).  A frontend's own (setq *STANDARD-OUTPUT* ...)
;;; still simply overrides this.
(setq *STANDARD-OUTPUT* (make-princ-stream)
      *ERROR-OUTPUT* *STANDARD-OUTPUT*
      *TRACE-OUTPUT* *STANDARD-OUTPUT*)
