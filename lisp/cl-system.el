;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 24, System Construction.

(IN-PACKAGE "EMACS-CL")

;;; COMPILE-FILE is defined in cl-compile.el.

;;; The type and name come from INPUT-FILE.  A relative OUTPUT-FILE isn't
;;; relative to it.
(cl:defun COMPILE-FILE-PATHNAME (input-file &KEY OUTPUT-FILE &ALLOW-OTHER-KEYS)
  (let ((output (MAKE-PATHNAME (kw TYPE) (if emacs-cl-native-compiler
					     "eln" "elc")
			       (kw DEFAULTS) (MERGE-PATHNAMES input-file))))
    (if OUTPUT-FILE
	(MERGE-PATHNAMES (MERGE-PATHNAMES OUTPUT-FILE) output)
	output)))

(defun existing-file (pathname)
  (or (PROBE-FILE pathname)
      (ERROR 'FILE-ERROR (kw PATHNAME) pathname)))

(defun compiled-file-format (pathname)
  "Recognize compiled files even when OUTPUT-FILE gave them another suffix."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (NAMESTRING (physical-pathname pathname)) nil 0 4)
    (let ((magic (buffer-string)))
      (cond
       ((equal magic ";ELC") 'byte)
       ;; Native compilers emit ELF shared objects and Mach-O libraries.
       ((member magic '("\177ELF" "\316\372\355\376" "\317\372\355\376"
                        "\376\355\372\316" "\376\355\372\317"))
        'native)
       ;; PE executables begin with an MZ header and a DOS stub.
       ((and (eq system-type 'windows-nt)
             (string-prefix-p "MZ" magic)
             (string-match-p "[\0\200-\377]" magic))
        'native)))))

;;; Like SBCL, ignore a leading "#!" line so scripts can be loaded.
(defun skip-shebang-line (stream)
  (let ((c1 (READ-CHAR stream nil nil)))
    (cond
      ((null c1))
      ((not (eql (CHAR-CODE c1) 35))
       (UNREAD-CHAR c1 stream))
      (t
       (let ((c2 (READ-CHAR stream nil nil)))
	 (if (and c2 (eql (CHAR-CODE c2) 33))
	     (READ-LINE stream nil nil)
	   (when c2
	     (UNREAD-CHAR c2 stream))
	   (UNREAD-CHAR c1 stream)))))))

(defun load-source (stream print)
  (let ((eof (gensym))
	form)
    (while (not (eq (setq form (READ stream nil eof)) eof))
      (let ((values (MULTIPLE-VALUE-LIST (EVAL form))))
	(when print
	  (FORMAT T "~&~{~S~^~%~}~%" values))))))

(cl:defun LOAD (file &KEY (VERBOSE *LOAD-VERBOSE*)
		     	  (PRINT *LOAD-PRINT*)
		     	  (IF-DOES-NOT-EXIST T)
		     	  (EXTERNAL-FORMAT (kw DEFAULT)))
  (let* ((*PACKAGE* *PACKAGE*)
	 (*READTABLE* *READTABLE*)
	 (stream (when (STREAMP file) file))
	 (pathname (unless (and stream (not (TYPEP stream 'FILE-STREAM)))
		     (MERGE-PATHNAMES file)))
	 (truename (when pathname
		     (if (or stream IF-DOES-NOT-EXIST)
			 (existing-file pathname)
		       (PROBE-FILE pathname))))
	 (*LOAD-PATHNAME* pathname)
	 (*LOAD-TRUENAME* truename))
    (when (or truename stream)
      (when VERBOSE
	(FORMAT T "~&; Loading ~A~%" (if pathname (NAMESTRING pathname) stream)))
      (let ((filename (when truename (NAMESTRING truename))))
	(cond
	  (stream
	   (load-source stream PRINT))
	  (t
	   (pcase (compiled-file-format truename)
	     ('byte
	      (load filename nil nil t))
	     ('native
	      (unless (fboundp 'native-elisp-load)
		(error "Cannot load native code with this Emacs"))
	      (let ((load-file-name filename)
		    (load-in-progress t))
		(native-elisp-load filename)))
	     (_
	      (WITH-OPEN-FILE (stream truename)
		(skip-shebang-line stream)
		(load-source stream PRINT)))))))
      (cl:values T))))

(DEFVAR *compilation-unit* nil)
(DEFVAR *deferred-compilation-actions* nil)

(defun finish-compilation-unit (override)
  (when (or override (not *compilation-unit*))
    (let ((actions (nreverse *deferred-compilation-actions*)))
      (setq *deferred-compilation-actions* nil)
      (dolist (fn actions)
	(FUNCALL fn)))))

(cl:defmacro WITH-COMPILATION-UNIT ((&rest options) &body body)
  `(MULTIPLE-VALUE-PROG1
       (LET ((*compilation-unit* T))
	 ,@body)
     (finish-compilation-unit ,(GETF options (kw OVERRIDE)))))

(defmacro* WITH-COMPILATION-UNIT ((&key OVERRIDE) &body body)
  `(prog1 (let ((*compilation-unit* T))
	    ,@body)
     (finish-compilation-unit ,OVERRIDE)))

(DEFVAR *FEATURES* (list ;; TODO: (kw ANSI-CL)
			 (kw EMACS-CL)
		         (kw COMMON-LISP)))

(let ((cons (ASSOC (emacs-version)
		   `(("GNU Emacs" .	,(kw GNU-EMACS))
		     ("XEmacs" .	,(kw XEMACS))
		     ("Hemlock" .	,(kw HEMLOCK)))
		   (kw TEST) (lambda (version string)
			       (STRING= version string
					(kw END1) (LENGTH string))))))
  (push (if cons (cdr cons) (kw UNKNOWN-EMACS)) *FEATURES*))

;; ASDF and portable libraries commonly select Unix pathname/process code
;; through these implementation features.  They describe the Emacs host, not
;; another Common Lisp implementation.
(when (memq system-type '(darwin gnu/linux berkeley-unix usg-unix))
  (pushnew (kw UNIX) *FEATURES*))
(when (eq system-type 'darwin)
  (pushnew (kw DARWIN) *FEATURES*))

(DEFVAR *COMPILE-FILE-PATHNAME* nil)
(DEFVAR *COMPILE-FILE-TRUENAME* nil)

(DEFVAR *LOAD-PATHNAME* nil)
(DEFVAR *LOAD-TRUENAME* nil)

(DEFVAR *COMPILE-PRINT* nil)
(DEFVAR *COMPILE-VERBOSE* nil)

(DEFVAR *LOAD-PRINT* nil)
(DEFVAR *LOAD-VERBOSE* nil)

(DEFVAR *MODULES* nil)

(defun PROVIDE (name)
  (let ((string (STRING name)))
    (pushnew string *MODULES* :test #'STRING=)
    string))

(defun REQUIRE (name &optional pathnames)
  (let ((string (STRING name)))
    (unless (find string *MODULES* :test #'STRING=)
      (cond
        (pathnames
         (do-list-designator (file pathnames)
           (LOAD file)))
        ((string= (upcase (el-string string)) "ASDF")
         (unless (find "ASDF" *MODULES* :test #'STRING=)
           (emacs-cl-require-asdf)))
	(t
	 (ERROR "Don't know how to find the module ~A." string))))))
