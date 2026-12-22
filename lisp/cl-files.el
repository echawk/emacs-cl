;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 20, Files.

(IN-PACKAGE "EMACS-CL")

(defun file-error (pathname)
  (ERROR 'FILE-ERROR (kw PATHNAME) pathname))

;;; DIRECTORY finds the files itself, instead of expanding a namestring, so
;;; that the names of files can have characters that are special in patterns.

(defun matching-directories (base components)
  "The existing directories below BASE, a host directory name, that match a
list of directory components."
  (if (null components)
      (list base)
      (let ((component (first components))
	    (components (rest components)))
	(cond
	  ((memq component (list (kw WILD) (kw WILD-INFERIORS)))
	   (append
	    (when (eq component (kw WILD-INFERIORS))
	      (matching-directories base components))
	    (mappend (lambda (directory)
		       (matching-directories
			directory
			(if (eq component (kw WILD))
			    components
			    (cons component components))))
		     (subdirectories base (eq component (kw WILD-INFERIORS))))))
	  (t
	   (let ((directory (concat base
				    (if (STRINGP component)
					(el-string component)
					"..")
				    "/")))
	     (when (file-directory-p directory)
	       (matching-directories directory components))))))))

(defun files-in-directory (directory)
  (when (file-readable-p directory)
    (directory-files directory nil "\\`\\(?:[^.]\\|\\.[^.]\\|\\.\\..\\)")))

(defun subdirectories (directory recursivep)
  (let ((result nil))
    (dolist (file (files-in-directory directory) (nreverse result))
      (let ((name (concat directory file)))
	;; Links could lead back to a directory above.
	(when (and (file-directory-p name)
		   (not (and recursivep (file-symlink-p name))))
	  (push (concat name "/") result))))))

(defun check-directory-components (pathname)
  (let ((previous nil))
    (dolist (component (pathname-directory pathname))
      (when (and (memq component (list (kw UP) (kw BACK)))
		 (memq previous (list (kw ABSOLUTE) (kw WILD-INFERIORS))))
	(file-error pathname))
      (setq previous component))))

(defun DIRECTORY (pathname-designator &rest keys)
  (check-no-keywords keys)
  (let* ((pathname (physical-pathname pathname-designator))
	 (directory (pathname-directory pathname))
	 (name (pathname-name pathname))
	 (type (pathname-type pathname))
	 (found (make-hash-table :test 'equal))
	 (result nil))
    (when (eq directory (kw WILD))
      (setq directory (list (kw ABSOLUTE) (kw WILD-INFERIORS))))
    (check-directory-components pathname)
    (dolist (base (matching-directories
		   (if (eq (first directory) (kw ABSOLUTE)) "/" "./")
		   (remove-back-components (rest directory))))
      (dolist (file (cond
		      ((and (null name) (null type))
		       (list base))
		      ((wild-pathname-p pathname nil)
		       (let ((files nil))
			 (dolist (file (files-in-directory base)
				       (nreverse files))
			   (let ((x (parse-physical-namestring file)))
			     (when (and (component-match-p (pathname-name x)
							   name)
					(component-match-p (pathname-type x)
							   type))
			       (push (concat base file) files))))))
		      (t
		       (let ((file (concat base (physical-file-namestring
						 pathname))))
			 (and (file-exists-p file)
			      (list file))))))
	(when (file-exists-p file)
	  (let ((truename (host-truename file)))
	    (unless (gethash truename found)
	      (puthash truename t found)
	      (push truename result))))))
    (cl:values (mapcar #'PATHNAME (nreverse result)))))

(defun host-truename (filename)
  (let ((truename (file-truename filename)))
    (if (file-directory-p truename)
	(file-name-as-directory truename)
	truename)))

(defun PROBE-FILE (pathname-designator)
  (let ((filename (physical-filename pathname-designator)))
    (cl:values (if (file-exists-p filename)
		   (parse-physical-namestring (host-truename filename))
		   nil))))

(cl:defun ENSURE-DIRECTORIES-EXIST (pathname-designator &KEY VERBOSE)
  (let* ((pathname (physical-pathname pathname-designator))
	 (directory (DIRECTORY-NAMESTRING pathname)))
    (when (or (wild-pathname-p pathname (kw HOST))
	      (wild-pathname-p pathname (kw DEVICE))
	      (wild-pathname-p pathname (kw DIRECTORY)))
      (file-error (PATHNAME pathname-designator)))
    (cl:values pathname-designator
	       (unless (file-exists-p directory)
		 (when VERBOSE
		   (FORMAT T "~&; Creating directory ~A~%" directory))
		 (with-host-errors (make-directory directory t))
		 'T))))

(defun existing-filename (pathname-designator)
  (let ((filename (physical-filename pathname-designator)))
    (unless (file-exists-p filename)
      (file-error (PATHNAME pathname-designator)))
    filename))

(defun TRUENAME (pathname-designator)
  (cl:values (parse-physical-namestring
	      (host-truename (existing-filename pathname-designator)))))

(defun FILE-AUTHOR (pathname-designator)
  (cl:values (user-login-name
	      (file-attribute-user-id
	       (file-attributes (existing-filename pathname-designator))))))

(defun FILE-WRITE-DATE (pathname-designator)
  (cl:values (+ (time-convert (file-attribute-modification-time
			       (file-attributes
				(existing-filename pathname-designator)))
			      'integer)
		universal-time-offset)))

(defun RENAME-FILE (old-pathname-designator new-pathname-designator)
  (let* ((old-pathname (MERGE-PATHNAMES old-pathname-designator))
	 (new-pathname (MERGE-PATHNAMES new-pathname-designator old-pathname))
	 (old-truename (TRUENAME old-pathname)))
    (rename-file (existing-filename old-pathname)
		 (physical-filename new-pathname) t)
    (cl:values new-pathname old-truename (TRUENAME new-pathname))))

(defun DELETE-FILE (pathname-designator)
  (delete-file (existing-filename pathname-designator))
  (cl:values 'T))

;;; FILE-ERROR and FILE-ERROR-PATHNAME are defined in cl-conditions.el.
