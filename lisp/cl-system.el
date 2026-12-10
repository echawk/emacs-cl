;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 24, System Construction.

(IN-PACKAGE "EMACS-CL")

;;; COMPILE-FILE is defined in cl-compile.el.

(defun compiled-file (filename)
  (let ((type (if emacs-cl-native-compiler "eln" "elc")))
    (MERGE-PATHNAMES (MAKE-PATHNAME (kw TYPE) type) filename)))

(cl:defun COMPILE-FILE-PATHNAME (input-file
				 &KEY (OUTPUT-FILE (compiled-file input-file))
				 &ALLOW-OTHER-KEYS)
  (let* ((input (MERGE-PATHNAMES input-file)))
    (MERGE-PATHNAMES OUTPUT-FILE input)))

(defun compiled-file-format (pathname)
  "Recognize compiled files even when OUTPUT-FILE gave them another suffix."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (NAMESTRING pathname) nil 0 4)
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

(cl:defun LOAD (file &KEY (VERBOSE *LOAD-VERBOSE*)
		     	  (PRINT *LOAD-PRINT*)
		     	  (IF-DOES-NOT-EXIST T)
		     	  (EXTERNAL-FORMAT (kw DEFAULT)))
  (let* ((*PACKAGE* *PACKAGE*)
	 (*READTABLE* *READTABLE*)
	 (*LOAD-PATHNAME* (MERGE-PATHNAMES file))
	 (*LOAD-TRUENAME* (TRUENAME *LOAD-PATHNAME*)))
    (cond
      ((STREAMP file)
       (let ((eof (gensym)))
	 (do ((form (READ file nil eof) (READ file nil eof)))
	     ((eq form eof)
	      (cl:values T))
	   (let ((val (EVAL form)))
	     (when PRINT
	       (PRINT val))))))
      ((or (STRINGP file) (PATHNAMEP file))
       (when VERBOSE
	 (FORMAT T "~&;Loading ~A" (NAMESTRING *LOAD-PATHNAME*)))
       (pcase (compiled-file-format *LOAD-PATHNAME*)
         ('byte (load (NAMESTRING *LOAD-PATHNAME*) nil nil t))
         ('native
          (unless (fboundp 'native-elisp-load)
            (error "Cannot load native code with this Emacs"))
          (let ((load-file-name (NAMESTRING *LOAD-PATHNAME*))
                (load-in-progress t))
            (native-elisp-load load-file-name)))
         (_ (WITH-OPEN-FILE (stream *LOAD-PATHNAME*)
              (skip-shebang-line stream)
              (LOAD stream (kw PRINT) PRINT))))
       (cl:values T))
      (t
       (type-error file '(OR PATHNAME STRING STREAM))))))

(DEFVAR *compilation-unit* nil)
(DEFVAR *deferred-compilation-actions* nil)

(cl:defmacro WITH-COMPILATION-UNIT ((&key OVERRIDE) &body body)
  `(PROGN
     (LET ((*compilation-unit* T))
       ,@body)
     (WHEN (OR ,OVERRIDE (NOT *compilation-unit*))
       (DOLIST (fn (NREVERSE *deferred-compilation-actions*))
	 (FUNCALL fn))
       (SETQ *deferred-compilation-actions* nil))))

(defmacro* WITH-COMPILATION-UNIT ((&key OVERRIDE) &body body)
  `(progn
     (let ((*compilation-unit* T))
       ,@body)
     (when (or ,OVERRIDE (not *compilation-unit*))
       (dolist (fn (nreverse *deferred-compilation-actions*))
	 (FUNCALL fn))
       (setq *deferred-compilation-actions* nil))))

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
           (let ((file (expand-file-name "asdf/build/asdf-emcl.lisp"
                                         emacs-cl-root-directory)))
             (unless (file-readable-p file)
               (ERROR "Build ASDF first with make asdf-emcl in ~A"
                      emacs-cl-root-directory))
             (LOAD file))))))))
