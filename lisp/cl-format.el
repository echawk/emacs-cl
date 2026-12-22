;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements the FORMAT function from chapter 22, Printer.

;;; The interpreter below handles the directives that need nothing but the
;;; printer: ~A ~S ~W ~D ~B ~O ~X, ~R with a radix, ~C ~% ~& ~| ~~ ~P ~* ~?
;;; ~{ ~} ~[ ~; ~] ~^ and tilde newline.  A control string that uses another
;;; one, or is malformed, goes to Invistra, which is loaded on first use; see
;;; contrib/printing-emcl.lisp.

(IN-PACKAGE "EMACS-CL")

;;; Parsing ----------------------------------------

;;; A parsed control string is a list of strings and directives.  A directive
;;; is (CHAR PARAMETERS COLONP ATP . REST).  REST is
;;;   for ~{	the parsed body, and whether ~:} ends it
;;;   for ~[	a list of parsed clauses, and whether the last is a default

(defvar *format-control-cache* (make-hash-table :test #'equal))

(defvar format-text)
(defvar format-position)

(defun parse-format-control (string)
  "The parsed form of STRING, as (host . ITEMS) or (library . ITEMS)."
  (or (gethash string *format-control-cache*)
      (progn
	(when (> (hash-table-count *format-control-cache*) 1000)
	  (clrhash *format-control-cache*))
	(let ((items (let ((format-text string)
			   (format-position 0))
		       (catch 'format-library
			 (car (parse-format-items nil))))))
	  (puthash (copy-sequence string)
		   (if (eq items 'library)
		       (cons 'library
			     (printing-library-call "PARSE-CONTROL-STRING"
						    string))
		       (cons 'host items))
		   *format-control-cache*)))))

(defun format-needs-library ()
  (throw 'format-library 'library))

(defun parse-format-char ()
  (if (< format-position (length format-text))
      (prog1 (aref format-text format-position)
	(incf format-position))
      (format-needs-library)))

(defun parse-format-items (terminators)
  "Parse up to a directive in TERMINATORS.  Return (ITEMS . DIRECTIVE)."
  (let ((items nil)
	(result nil))
    (while (null result)
      (let* ((start format-position)
	     (end (or (string-match "~" format-text start)
		      (length format-text))))
	(when (> end start)
	  (push (substring format-text start end) items))
	(setq format-position end)
	(if (= end (length format-text))
	    (if terminators
		(format-needs-library)
		(setq result (list (nreverse items))))
	    (let* ((directive (parse-format-directive))
		   (char (car directive)))
	      (cond
		((memq char terminators)
		 (setq result (cons (nreverse items) directive)))
		((eq char ?\n)
		 (when (cl-fourth directive)
		   (push "\n" items))
		 (unless (cl-third directive)
		   (while (and (< format-position (length format-text))
			       (memq (aref format-text format-position)
				     '(32 9 10 12 13)))
		     (incf format-position))))
		((eq char ?{)
		 ;; Only ~{~} takes its body from the arguments, not a body
		 ;; without output.
		 (let* ((emptyp (eq (string-match "~:?}" format-text
						  format-position)
				    format-position))
			(body (parse-format-items '(?}))))
		   (push (append directive
				 (list (or (car body) (if emptyp nil '("")))
				       (cl-fourth body)))
			 items)))
		((eq char ?\[)
		 (push (append directive (parse-format-clauses directive))
		       items))
		(t
		 (push directive items)))))))
    result))

(defun parse-format-clauses (directive)
  (let ((clauses nil)
	(default nil)
	(colonp (cl-third directive))
	(atp (cl-fourth directive))
	(clause nil))
    (while (progn
	     (setq clause (parse-format-items '(?\; ?\])))
	     (push (car clause) clauses)
	     (eq (cadr clause) ?\;))
      (when default
	(format-needs-library))
      (setq default (cl-fourth clause)))
    (when (or (and colonp atp)
	      (and colonp (/= (length clauses) 2))
	      (and atp (/= (length clauses) 1))
	      (and default (or colonp atp)))
      (format-needs-library))
    (list (nreverse clauses) default)))

(defconst format-directive-parameters
  ;; The number of parameters, and the modifiers handled here.
  '((?A 4 ":@") (?S 4 ":@") (?W 0 ":@")
    (?D 4 ":@") (?B 4 ":@") (?O 4 ":@") (?X 4 ":@") (?R 5 ":@")
    (?C 0 ":@") (?% 1 "") (?& 1 "") (?| 1 "") (?~ 1 "") (?\n 0 ":@")
    (?P 0 ":@") (?* 1 ":@") (?? 0 "@") (?^ 3 ":")
    (?{ 1 ":@") (?} 0 ":") (?\[ 1 ":@") (?\; 0 ":") (?\] 0 "")))

(defun parse-format-directive ()
  (incf format-position)
  (let ((parameters nil)
	(colonp nil)
	(atp nil)
	(char nil)
	(more t))
    (while more
      (setq more nil)
      (cond
	((eq (string-match "[-+]?[0-9]+" format-text format-position)
	     format-position)
	 (push (string-to-number (match-string 0 format-text)) parameters)
	 (setq format-position (match-end 0)
	       char (parse-format-char)))
	(t
	 (setq char (parse-format-char))
	 (when (memq char '(39 ?v ?V ?# ?,))
	   (push (case char
		   (39		(cl-char (parse-format-char)))
		   ((?v ?V)	'argument)
		   (?#		'count))
		 parameters)
	   (unless (eq char ?,)
	     (setq char (parse-format-char))))))
      (when (eq char ?,)
	(setq more t)))
    (while (memq char '(?: ?@))
      (cond
	((eq char ?:)
	 (when colonp (format-needs-library))
	 (setq colonp t))
	(t
	 (when atp (format-needs-library))
	 (setq atp t)))
      (setq char (parse-format-char)))
    (setq char (upcase char)
	  parameters (nreverse parameters))
    (let ((entry (assq char format-directive-parameters)))
      (when (or (null entry)
		(> (length parameters) (cl-second entry))
		(and colonp (not (find ?: (cl-third entry))))
		(and atp (not (find ?@ (cl-third entry))))
		;; ~:@C can describe a key sequence.
		(and (eq char ?C) colonp atp)
		;; Without a radix, ~R prints words.
		(and (eq char ?R) (not (integerp (car parameters)))))
	(format-needs-library)))
    (list char parameters colonp atp)))

;;; Interpretation ----------------------------------------

(defvar format-all-arguments)
(defvar format-arguments)
;; The sublists after the current one in ~:{.
(defvar format-outer-arguments nil)

(defun next-format-argument ()
  (cond
    ((consp format-arguments)	(pop format-arguments))
    ((null format-arguments)	(ERROR "No more arguments for FORMAT."))
    (t				(type-error format-arguments 'LIST))))

(defun format-parameters (parameters)
  (mapcar (lambda (parameter)
	    (case parameter
	      (argument	(next-format-argument))
	      (count	(length format-arguments))
	      (t	parameter)))
	  parameters))

(defun move-format-argument (position)
  (if (<= 0 position (length format-all-arguments))
      (setq format-arguments (nthcdr position format-all-arguments))
      (ERROR "There is no FORMAT argument ~D." position)))

(defun format-argument-position ()
  (- (length format-all-arguments) (length format-arguments)))

(defun write-padded (string stream leftp mincol colinc minpad padchar)
  (let ((padding (or minpad 0))
	(colinc (or colinc 1)))
    (unless (PLUSP colinc)
      (type-error colinc '(INTEGER 1)))
    (while (< (+ (length string) padding) (or mincol 0))
      (incf padding colinc))
    (unless leftp
      (WRITE-STRING string stream))
    (dotimes (_ padding)
      (WRITE-CHAR (or padchar (ch 32)) stream))
    (when leftp
      (WRITE-STRING string stream))))

(defun format-integer (number stream base atp colonp &optional mincol padchar
			      commachar interval)
  (if (INTEGERP number)
      (let ((digits (integer-digits (ABS number) base)))
	(when colonp
	  (let ((interval (or interval 3))
		(groups nil))
	    (unless (and (integerp interval) (plusp interval))
	      (type-error interval '(INTEGER 1)))
	    (while (> (length digits) interval)
	      (push (substring digits (- interval)) groups)
	      (setq digits (substring digits 0 (- interval))))
	    (setq digits
		  (mapconcat #'identity (cons digits groups)
			     (if commachar (string (el-char commachar)) ",")))))
	(write-padded (concat (cond ((MINUSP number) "-") (atp "+")) digits)
		      stream t mincol 1 0 padchar))
      (let* ((*PRINT-BASE* base)
	     (*PRINT-RADIX* nil))
	(write-padded (PRINC-TO-STRING number) stream t mincol 1 0 padchar))))

(defun format-directive (directive stream)
  (let* ((char (car directive))
	 (parameters (format-parameters (cl-second directive)))
	 (colonp (cl-third directive))
	 (atp (cl-fourth directive))
	 (n (car parameters)))
    (case char
      ((?A ?S)
       (let ((arg (next-format-argument)))
	 (if (and (null parameters) (not (and colonp (null arg))))
	     (if (eq char ?A) (PRINC arg stream) (PRIN1 arg stream))
	     (write-padded (cond
			     ((and colonp (null arg))	"()")
			     ((eq char ?A)		(PRINC-TO-STRING arg))
			     (t				(PRIN1-TO-STRING arg)))
			   stream atp n (cl-second parameters)
			   (cl-third parameters) (cl-fourth parameters)))))
      (?W
       (let ((*PRINT-PRETTY* (or colonp *PRINT-PRETTY*))
	     (*PRINT-LEVEL* (if atp nil *PRINT-LEVEL*))
	     (*PRINT-LENGTH* (if atp nil *PRINT-LENGTH*)))
	 (WRITE (next-format-argument) (kw STREAM) stream)))
      (?D
       (apply #'format-integer (next-format-argument) stream 10 atp colonp
	      parameters))
      (?B
       (apply #'format-integer (next-format-argument) stream 2 atp colonp
	      parameters))
      (?O
       (apply #'format-integer (next-format-argument) stream 8 atp colonp
	      parameters))
      (?X
       (apply #'format-integer (next-format-argument) stream 16 atp colonp
	      parameters))
      (?R
       (unless (<= 2 n 36)
	 (type-error n '(INTEGER 2 36)))
       (apply #'format-integer (next-format-argument) stream n atp colonp
	      (cdr parameters)))
      (?C
       (let ((arg (next-format-argument)))
	 (unless (CHARACTERP arg)
	   (type-error arg 'CHARACTER))
	 (cond
	   (atp
	    (let ((*PRINT-ESCAPE* T))
	      (PRINT-OBJECT arg stream)))
	   ((and colonp
		 (or (ch= arg 32) (not (GRAPHIC-CHAR-P arg)))
		 (CHAR-NAME arg))
	    (WRITE-STRING (CHAR-NAME arg) stream))
	   (t
	    (WRITE-CHAR arg stream)))))
      (?%
       (dotimes (_ (or n 1))
	 (TERPRI stream)))
      (?&
       (when (plusp (or n 1))
	 (FRESH-LINE stream)
	 (dotimes (_ (1- (or n 1)))
	   (TERPRI stream))))
      (?|
       (dotimes (_ (or n 1))
	 (WRITE-CHAR (ch 12) stream)))
      (?~
       (dotimes (_ (or n 1))
	 (WRITE-CHAR (ch 126) stream)))
      (?P
       (when colonp
	 (move-format-argument (1- (format-argument-position))))
       (let ((pluralp (not (EQL (next-format-argument) 1))))
	 (WRITE-STRING (if atp
			   (if pluralp "ies" "y")
			   (if pluralp "s" ""))
		       stream)))
      (?*
       (move-format-argument
	(cond
	  (atp		(or n 0))
	  (colonp	(- (format-argument-position) (or n 1)))
	  (t		(+ (format-argument-position) (or n 1))))))
      (??
       (let ((control (next-format-argument)))
	 (if atp
	     (format-in-place control stream)
	     (let ((args (next-format-argument)))
	       (unless (listp args)
		 (type-error args 'LIST))
	       (format-to-stream stream control args)))))
      (?^
       ;; A parameter ~V that is nil counts as omitted.
       (setq parameters (remq nil parameters)
	     n (car parameters))
       (when (cond
	       ((null parameters)
		(null (if colonp format-outer-arguments format-arguments)))
	       ((cl-third parameters)
		(cl:<= n (cl-second parameters) (cl-third parameters)))
	       ((cl-second parameters)
		(EQL n (cl-second parameters)))
	       (t
		(EQL n 0)))
	 (throw (if colonp 'format-outer-exit 'format-exit) t)))
      (?\[
       (format-conditional stream n colonp atp (nth 4 directive)
			   (nth 5 directive)))
      (?{
       (format-iteration stream n colonp atp (nth 4 directive)
			 (nth 5 directive))))))

(defun format-in-place (control stream)
  "Process CONTROL using the arguments of the control string around it."
  (let ((parsed (and (STRINGP control)
		     (parse-format-control (el-string control)))))
    (if (eq (car parsed) 'host)
	(catch 'format-exit
	  (format-items (cdr parsed) stream))
	(setq format-arguments
	      (format-to-stream stream control format-arguments)))))

(defun format-conditional (stream n colonp atp clauses default)
  (cond
    (colonp
     (format-items (if (next-format-argument) (cl-second clauses) (car clauses))
		   stream))
    (atp
     (if (car format-arguments)
	 (format-items (car clauses) stream)
	 (next-format-argument)))
    (t
     (let ((index (or n (next-format-argument))))
       (unless (INTEGERP index)
	 (type-error index 'INTEGER))
       (cond
	 ((and (integerp index) (< -1 index (length clauses)))
	  (format-items (nth index clauses) stream))
	 (default
	  (format-items (car (last clauses)) stream)))))))

(defun format-iteration (stream limit colonp atp body at-least-once)
  (let* ((control (unless body (next-format-argument)))
	 (parsed (and (STRINGP control)
		      (parse-format-control (el-string control))))
	 (args (if atp format-arguments (next-format-argument))))
    (when (eq (car parsed) 'host)
      (setq body (cdr parsed)
	    control nil))
    (unless (listp args)
      (type-error args 'LIST))
    (when atp
      (setq format-arguments nil))
    (setq args
	  (let ((format-all-arguments args)
		(format-arguments args))
	    (catch 'format-outer-exit
	      (while (and (or format-arguments at-least-once)
			  (or (null limit) (plusp limit)))
		(setq at-least-once nil)
		(when limit
		  (decf limit))
		(if colonp
		    (let* ((sublist (and format-arguments
					 (next-format-argument)))
			   (format-outer-arguments format-arguments)
			   (format-all-arguments sublist)
			   (format-arguments sublist))
		      (unless (listp sublist)
			(type-error sublist 'LIST))
		      (catch 'format-exit
			(if control
			    (format-in-place control stream)
			    (format-items body stream))))
		    (when (catch 'format-exit
			    (if control
				(format-in-place control stream)
				(format-items body stream))
			    nil)
		      (setq limit 0)))))
	    format-arguments))
    (when atp
      (setq format-arguments args))))

(defun format-items (items stream)
  (dolist (item items)
    (if (stringp item)
	(WRITE-STRING item stream)
	(format-directive item stream))))

(defun format-to-stream (stream control args)
  "Format ARGS to STREAM.  Return the arguments CONTROL did not use."
  (if (FUNCTIONP control)
      (APPLY control stream args)
      (let ((parsed (parse-format-control (el-string control))))
	(if (eq (car parsed) 'host)
	    (let ((format-all-arguments args)
		  (format-arguments args)
		  (format-outer-arguments nil))
	      (catch 'format-outer-exit
		(catch 'format-exit
		  (format-items (cdr parsed) stream)))
	      format-arguments)
	    (printing-library-call "FORMAT-ITEMS" stream (cdr parsed) args)))))

(cl:defmacro FORMATTER (control)
  (unless (STRINGP control)
    (type-error control 'STRING))
  (with-gensyms (stream args)
    `(FUNCTION (LAMBDA (,stream &REST ,args)
		 (format-to-stream ,stream ,control ,args)))))

(defun FORMAT (destination control &rest args)
  (cond
    ((null destination)
     (let ((stream (MAKE-STRING-OUTPUT-STREAM)))
       (format-to-stream stream control args)
       (GET-OUTPUT-STREAM-STRING stream)))
    ((STRINGP destination)
     (format-to-stream (make-fill-pointer-output-stream destination)
		       control args)
     (cl:values nil))
    (t
     (format-to-stream (if (memq destination '(T t))
			   *STANDARD-OUTPUT*
			   destination)
		       control args)
     (cl:values nil))))
