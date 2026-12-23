;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 25, Environment.

(IN-PACKAGE "EMACS-CL")

(defconst days-before-1900 693901
  "Days from March 1st in the year 0 to the start of 1900.")

(defun decode-days (days)
  "The date, month and year of a number of DAYS since the start of 1900."
  ;; Years start in March here, so the leap day comes last.
  (let* ((days (+ days days-before-1900))
	 (era (floor days 146097))
	 (day (mod days 146097))
	 (year (/ (- (+ day (/ day 36524)) (/ day 1460) (/ day 146096)) 365))
	 (day (- day (+ (* 365 year) (/ year 4) (- (/ year 100)))))
	 (month (/ (+ (* 5 day) 2) 153)))
    (list (1+ (- day (/ (+ (* 153 month) 2) 5)))
	  (if (< month 10) (+ month 3) (- month 9))
	  (+ year (* 400 era) (if (< month 10) 0 1)))))

(defun encode-days (date month year)
  (let* ((year (if (< month 3) (1- year) year))
	 (month (mod (+ month 9) 12)))
    (- (+ (* 365 year) (floor year 4) (- (floor year 100)) (floor year 400)
	  (/ (+ (* 153 month) 2) 5) date -1)
       days-before-1900)))

(defun DECODE-UNIVERSAL-TIME (universal-time &optional time-zone)
  (let ((daylight-p nil)
	(zone time-zone))
    (unless time-zone
      (let* ((unix-time (- universal-time universal-time-offset))
	     (offset (first (current-time-zone unix-time))))
	(when (nth 7 (decode-time unix-time))
	  (setq daylight-p T))
	(setq zone (cl:/ (- (if daylight-p 3600 0) offset) 3600)
	      time-zone (cl:/ (- offset) 3600))))
    (let* ((time (- universal-time (cl:* 3600 time-zone)))
	   (days (floor time 86400))
	   (seconds (mod time 86400)))
      (cl-destructuring-bind (date month year) (decode-days days)
	(cl:values (% seconds 60) (% (/ seconds 60) 60) (/ seconds 3600)
		   date month year (mod days 7) daylight-p zone)))))

(defun ENCODE-UNIVERSAL-TIME (second minute hour date month year
			      &optional time-zone)
  (when (< -1 year 100)
    ;; The year within 50 years of the current one.
    (let ((now (nth 5 (decode-time))))
      (setq year (+ year (* 100 (floor (- (+ now 49) year) 100))))))
  (if time-zone
      (+ second (* 60 minute) (* 3600 hour) (cl:* 3600 time-zone)
	 (* 86400 (encode-days date month year)))
    (+ (time-convert (encode-time (list second minute hour date month year
					nil -1 nil))
		     'integer)
       universal-time-offset)))

;;; Difference between Unix time and Common Lisp universal time is 70 years.
(defconst universal-time-offset (ENCODE-UNIVERSAL-TIME 0 0 0 1 1 1970 0))

(defun GET-UNIVERSAL-TIME ()
  (let* ((time (current-time))
	 (high (first time))
	 (low (second time)))
    (cl:+ (binary* high 65536) low universal-time-offset)))

(defun GET-DECODED-TIME ()
  (DECODE-UNIVERSAL-TIME (GET-UNIVERSAL-TIME)))

(defun SLEEP (seconds)
  (sleep-for (if (or (integerp seconds) (floatp seconds))
		 seconds
		 (FLOAT seconds)))
  nil)

(defun APROPOS (string &optional package)
  (dolist (symbol (APROPOS-LIST string package))
    (PRINT symbol))
  (cl:values))

(defun APROPOS-LIST (string-designator &optional package)
  (let ((string (STRING string-designator))
	(packages (if (null package)
		      *all-packages*
		      (list (FIND-PACKAGE package))))
	(result nil))
    (dolist (p packages)
      (DO-SYMBOLS (symbol p)
	(when (SEARCH string (SYMBOL-NAME symbol))
	  (push symbol result))))
    result))

(defun DESCRIBE (object &optional stream-designator)
  (let ((stream (output-stream stream-designator)))
    (DESCRIBE-OBJECT object stream)
    (cl:values)))

;;; Closette makes DESCRIBE-OBJECT a generic function, whose method for T
;;; calls this.
(defun built-in-describe-object (object stream)
  (cond
    ((symbolp object)
     (cond
       ((SYMBOL-PACKAGE object)
	(FORMAT stream
		"~&~S is an ~:[internal~;external~] symbol in ~S."
		object (external-symbol-p object) (SYMBOL-PACKAGE object))
	(FORMAT stream "~%It is also accessible in packages ~{~A~^, ~}"
		(let ((name (SYMBOL-NAME object))
		      (home (SYMBOL-PACKAGE object))
		      (packages nil))
		  (dolist (p *all-packages* packages)
		    (MULTIPLE-VALUE-BIND (sym found) (FIND-SYMBOL name p)
		      (when (and found (eq sym object) (not (eq p home)))
			(push (PACKAGE-NAME p) packages)))))))
       (t
	(FORMAT stream "~&~S is an uninterned symbol." object)))
     (when (SPECIAL-OPERATOR-P object)
       (FORMAT stream "~%It is a special operator."))
     (when (boundp object)
       (FORMAT stream "~%~:[Constant ~;~]Value: ~S"
	       (not (CONSTANTP object)) (symbol-value object)))
     (cond
       ((MACRO-FUNCTION object)
	(FORMAT stream "~%Macro Function: ~S" (MACRO-FUNCTION object)))
       ((fboundp object)
	(FORMAT stream "~%Function: ~S" (SYMBOL-FUNCTION object))))
     (when (COMPILER-MACRO-FUNCTION object)
       (FORMAT stream "~%Compiler Macro Function: ~S"
	       (COMPILER-MACRO-FUNCTION object)))
     (when (symbol-plist object)
       (FORMAT stream "~%Property list: ~S" (symbol-plist object))))
    ((integerp object)
     (FORMAT stream (if (<= most-negative-fixnum object most-positive-fixnum)
			"~&~A is a fixnum."
			"~&~A is a bignum.")
	     object))
    ((ratiop object)
     (FORMAT stream "~&~A is a ratio." object)
     (FORMAT stream "~%Numerator: ~D" (NUMERATOR object))
     (FORMAT stream "~%Denominator: ~D" (DENOMINATOR object)))
    ((floatp object)
     ;; TODO: better description
     (FORMAT stream "~&~A is a float." object))
    ((COMPLEXP object)
     (FORMAT stream "~&~A is a complex." object)
     (FORMAT stream "~%Real part: ~A" (REALPART object))
     (FORMAT stream "~%Imaginary part: ~A" (IMAGPART object)))
    ((INTERPRETED-FUNCTION-P object)
     (FORMAT stream "~&~A is an interpreted function." object)
     (FORMAT stream "~%Lambda expression: ~S"
	     (FUNCTION-LAMBDA-EXPRESSION object))
     (when (function-name object)
       (FORMAT stream "~%Name: ~A" (function-name object))))
    ((byte-code-function-p object)
     (FORMAT stream "~&~A is a byte-compiled function." object)
     (when (function-name object)
       (FORMAT stream "~%Name: ~A" (function-name object)))
     (FORMAT stream "~%Lambda list: ~A"
	     (help-function-arglist object t))
     (FORMAT stream "~%Byte code: ...")
     (when (> (length object) 2)
       (FORMAT stream "~%Constants: ..."))
     (when (> (length object) 3)
       (FORMAT stream "~%Maximum stack size: ~D" (aref object 3)))
     (when (documentation object)
       (FORMAT stream "~%Documentation: ~A" (documentation object)))
     (when (> (length object) 5)
       (FORMAT stream "~%Interactive: ~S" (aref object 5))))
    ((subrp object)
     (FORMAT stream "~&~A is a built-in subroutine." object)
     (FORMAT stream "~%Name: ~A" (function-name object))
     (when (documentation object)
       (FORMAT stream "~%Documentation: ~A" (documentation object))))
    ((PACKAGEP object)
     (FORMAT stream "~&~A is a package." object)
     (FORMAT stream "~%Nicknames:~{ ~S~}" (PACKAGE-NICKNAMES object))
     (let* ((ext (hash-table-count (package-exported object)))
	    (int (- (hash-table-count (package-table object)) ext)))
       (FORMAT stream "~%Internal symbols: ~D" int)
       (FORMAT stream "~%External symbols: ~D" ext))
     (FORMAT stream "~%Shadowing symbols: ~D"
	     (length (PACKAGE-SHADOWING-SYMBOLS object)))
     (FORMAT stream "~%Use list: ~S" (PACKAGE-USE-LIST object))
     (FORMAT stream "~%Used by list: ~S" (PACKAGE-USED-BY-LIST object)))
    ((BIT-VECTOR-P object)
     (FORMAT stream "~&~S is a bit vector of length ~D."
	     object (LENGTH object))
     (when (ARRAY-HAS-FILL-POINTER-P object)
       (FORMAT stream "~%Fill pointer: ~A" (FILL-POINTER object))))
    ((STRINGP object)
     (FORMAT stream "~&~S is a string of length ~D." object (LENGTH object))
     (when (ARRAY-HAS-FILL-POINTER-P object)
       (FORMAT stream "~%Fill pointer: ~A" (FILL-POINTER object))))
    ((VECTORP object)
     (FORMAT stream "~&~S is a vector of length ~D." object (LENGTH object))
     (when (ARRAY-HAS-FILL-POINTER-P object)
       (FORMAT stream "~%Fill pointer: ~A" (FILL-POINTER object))))
    ((ARRAYP object)
     (FORMAT stream "~&~S is an array with dimensions ~A."
	     object (ARRAY-DIMENSIONS object))
     (FORMAT stream "~@[~%It is specialized to hold ~A.~]"
	     (case (aref object 0)
	       (bit-array "bits")
	       (char-array "characters"))))
    ((consp object)
     (catch 'done
       (HANDLER-BIND
	   ((ERROR (lambda (c)
		     (if (atom (cdr object))
			 (FORMAT stream "~&~S is a cons cell." object)
			 (FORMAT stream "~&~S is a dotted list." object))
		     (throw 'done nil))))
	 (if (LIST-LENGTH object)
	     (FORMAT stream "~&~S is a list of length ~D."
		     object (length object))
	     (FORMAT stream "~&~S is a circular list." object)))))
    ((vectorp object)
     ;; TODO:
     (FORMAT stream "~&FIXME: This is a fall-back description.")
     (FORMAT stream "~%~A is an instance of ~S" object (TYPE-OF object))
     (FORMAT stream "~%The values of its slots are:")
     (do* ((len (length object))
	   (i 1 (1+ i)))
	  ((eq i len))
       (FORMAT stream "~%  Slot ~D: ~S" i (aref object i))))
    (t
     (FORMAT stream "~&Don't know how to describe ~A" object))))

(defun DESCRIBE-OBJECT (object stream)
  (built-in-describe-object object stream))

(defvar *traced-functions* nil)

(defun traced-fn (name)
  (apply-partially
   (lambda (name function &rest args)
     (FORMAT *TRACE-OUTPUT* "~&Trace: ~S~%" (cons name args))
     (let ((values (MULTIPLE-VALUE-LIST (APPLY function args))))
       (FORMAT *TRACE-OUTPUT* "~&Trace: ~S returned~{ ~S~}~%" name values)
       (VALUES-LIST values)))
   name (FDEFINITION name)))

(defun untraced-fdefinition (name)
  "The function NAME, without the wrapper that TRACE puts around it."
  (or (cdr (assoc name *traced-functions*))
      (FDEFINITION name)))

(defun trace-fn (name)
  (unless (assoc name *traced-functions*)
    (push (cons name (FDEFINITION name)) *traced-functions*)
    (setf (FDEFINITION name) (traced-fn name))))

(cl:defmacro TRACE (&rest names)
  (if (null names)
      '(MAPCAR (FUNCTION CAR) *traced-functions*)
      `(DOLIST (name (QUOTE ,names))
	 (trace-fn name))))
      
(defun untrace-fn (name)
  (let ((fn (assoc name *traced-functions*)))
    (when fn
      (setq *traced-functions* (delq fn *traced-functions*))
      (setf (FDEFINITION name) (cdr fn)))))

(cl:defmacro UNTRACE (&rest names)
  `(MAPC (FUNCTION untrace-fn) ,(if (null names) '(TRACE) `(QUOTE ,names))))

(cl:defmacro STEP (form)
  ;; TODO: stepping
  `(LET () ,form))

(cl:defmacro TIME (form)
  (with-gensyms (start val end time)
    `(LET* ((,start (GET-INTERNAL-REAL-TIME))
	    (,val (MULTIPLE-VALUE-LIST ,form))
	    (,end (GET-INTERNAL-REAL-TIME))
	    (,time (,(INTERN "-" "CL") ,end ,start)))
       (FORMAT *TRACE-OUTPUT* "~&Elapsed real time: ~A seconds"
	       (,(INTERN "*" "CL")
		(ROUND (,(INTERN "*" "CL") ,time
			 ,(/ 1000.0 INTERNAL-TIME-UNITS-PER-SECOND)))
		0.001))
       (VALUES-LIST ,val))))

(DEFCONSTANT INTERNAL-TIME-UNITS-PER-SECOND 1000000)

(defun GET-INTERNAL-REAL-TIME ()
  (let* ((time (current-time))
	 (high (first time))
	 (low (second time))
	 (microsec (third time)))
    (binary+ (binary* (binary+ (binary* high 65536) low) 1000000) microsec)))

;;; TODO: Function GET-INTERNAL-RUN-TIME
(if (fboundp 'get-internal-run-time)
    (defun GET-INTERNAL-RUN-TIME ()
      (let* ((time (get-internal-run-time))
	     (high (first time))
	     (low (second time))
	     (microsec (third time)))
	(binary+ (binary* (binary+ (binary* high 65536) low) 1000000)
		 microsec)))
    (defun GET-INTERNAL-RUN-TIME ()
      (GET-INTERNAL-REAL-TIME)))

(defun DISASSEMBLE (fn)
  (when (or (symbolp fn) (setf-name-p fn))
    (setq fn (or (FDEFINITION fn) (MACRO-FUNCTION fn))))
  (cond
    ((INTERPRETED-FUNCTION-P fn)
     (setq fn (cl:values (COMPILE nil fn))))
    ((eq (car-safe fn) 'LAMBDA)
     (setq fn (cl:values (COMPILE nil fn))))
    ((not (FUNCTIONP fn))
     (type-error fn '(OR FUNCTION SYMBOL (CONS (EQL SETF) (CONS SYMBOL NULL))))))
  (if (emacs-cl-primitive-function-p fn)
      (FORMAT T "~&~A is a primitive of Emacs.~%" (function-name fn))
    (WRITE-STRING (with-temp-buffer
		    ;; Closures can refer to themselves.
		    (let ((print-circle t))
		      (with-host-errors (disassemble fn (current-buffer))))
		    (buffer-string))))
  nil)

(defvar *documentation* (make-hash-table :test 'eq :weakness 'key)
  "Maps objects to property lists of documentation types and strings.")

(defun documentation-type (object type)
  (if (and (FUNCTIONP object) (eq type 'FUNCTION)) 'T type))

(defun set-documentation (object type string)
  (puthash object (plist-put (gethash object *documentation*)
			     (documentation-type object type) string)
	   *documentation*)
  string)

(cl:defun DOCUMENTATION (object type)
  (cond
    ((plist-get (gethash object *documentation*)
		(documentation-type object type)))
    ((and (eq type 'FUNCTION) (or (symbolp object) (setf-name-p object)))
     (when (FBOUNDP object)
       (let ((function (or (FDEFINITION object)
			   (when (symbolp object) (MACRO-FUNCTION object)))))
	 (when function
	   (DOCUMENTATION function 'FUNCTION)))))
    ((INTERPRETED-FUNCTION-P object)
     (interp-fn-doc object))
    ((COMPILED-FUNCTION-P object)
     ;; The host compiler adds the lambda list.
     (let ((doc (documentation object t)))
       (when (and doc (string-match "\\(\n\n\\|\\`\\)(fn .*)\\'" doc))
	 (setq doc (substring doc 0 (match-beginning 0))))
       (unless (equal doc "")
	 doc)))))

(set-fun '(SETF DOCUMENTATION)
	 (lambda (value object type) (set-documentation object type value)))

(cl:defun ROOM (&OPTIONAL (x (kw DEFAULT)))
  (unless (memq x (list nil T (kw DEFAULT)))
    (type-error x `(MEMBER nil T ,(kw DEFAULT))))
  (let ((info (garbage-collect)))
    (dolist (entry (if x info (list (first info))))
      (cl-destructuring-bind (name size used &optional free) entry
	(FORMAT T "~&~A: ~D used~@[, ~D free~], ~D bytes each~%"
		(symbol-name name) used free size))))
  nil)

(defun ED (&optional x)
  (cond
    ((null x)
     (switch-to-buffer (generate-new-buffer "*ED*")))
    ((or (PATHNAMEP x) (STRINGP x))
     (find-file (NAMESTRING (PATHNAME x))))
    ((or (SYMBOLP x) (setf-name-p x))
     (find-tag (prin1-to-string x)))
    (t
     (type-error x '(OR NULL PATHNAME STRING SYMBOL
		        (CONS (EQ SETF) (CONS SYMBOL NULL)))))))

(cl:defun INSPECT (object)
  (DESCRIBE object))

(defvar *dribble* nil
  "The dribble file's stream and the standard output it's added to.")

(defun DRIBBLE (&optional pathname)
  (when *dribble*
    (CLOSE (car *dribble*))
    (setq *STANDARD-OUTPUT* (cdr *dribble*)
	  *dribble* nil))
  (when pathname
    (let ((stream (OPEN pathname (kw DIRECTION) (kw OUTPUT)
			(kw IF-EXISTS) (kw APPEND)
			(kw IF-DOES-NOT-EXIST) (kw CREATE))))
      (setq *dribble* (cons stream *STANDARD-OUTPUT*)
	    *STANDARD-OUTPUT* (MAKE-BROADCAST-STREAM *STANDARD-OUTPUT* stream))))
  nil)

(defvar cl:- nil)
(defvar cl:+ nil)
(defvar ++ nil)
(defvar +++ nil)
(defvar cl:* nil)
(defvar ** nil)
(defvar *** nil)
(defvar cl:/ nil)
(defvar // nil)
(defvar /// nil)

(defun LISP-IMPLEMENTATION-TYPE ()
  "Emacs Common Lisp")

(defun LISP-IMPLEMENTATION-VERSION ()
  (if emacs-cl-native-compiler
      (progn
        (emacs-cl-require-native-compiler)
        (concat "0.8-native-" comp-native-version-dir))
    "0.8"))

(defun SHORT-SITE-NAME ()
  nil)

(defun LONG-SITE-NAME ()
  nil)

(defun MACHINE-INSTANCE ()
  (system-name))

(defun MACHINE-TYPE ()
  (subseq system-configuration 0 (position 45 system-configuration)))

(defun MACHINE-VERSION ()
  nil)

(defun SOFTWARE-TYPE ()
  (STRING system-type))

(defun SOFTWARE-VERSION ()
  nil)

(defun USER-HOMEDIR-PATHNAME (&optional host)
  ;; TODO: look at host
  (PATHNAME "~/"))
