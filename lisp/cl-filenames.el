;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 19, Filenames.

(IN-PACKAGE "EMACS-CL")

(define-storage-layout pathname (host device directory name type version))

(defun PATHNAME (pathspec)
  (while (vector-and-typep pathspec 'SYNONYM-STREAM)
    (setq pathspec (synonym-target pathspec)))
  (cond
    ((PATHNAMEP pathspec)
     pathspec)
    ((STRINGP pathspec)
     (cl:values (PARSE-NAMESTRING pathspec)))
    ((vector-and-typep pathspec 'FILE-STREAM)
     (PATHNAME (FILE-STREAM-filename pathspec)))
    (t
     (type-error pathspec
		 '(OR PATHNAME STRING FILE-STREAM SYNONYM-STREAM)))))

(defun mkpathname (host device directory name type version)
  (vector 'PATHNAME host device directory name type version))

(defun mklogpathname (host device directory name type version)
  (vector 'LOGICAL-PATHNAME host device directory name type version))

(cl:defun MAKE-PATHNAME (&KEY (HOST not-found) (DEVICE not-found)
                              (DIRECTORY not-found) (NAME not-found)
                              (TYPE not-found) (VERSION not-found) DEFAULTS
			      (CASE (kw LOCAL)))
  (let ((default (if DEFAULTS
                     (PATHNAME DEFAULTS)
                   (mkpathname (PATHNAME-HOST *DEFAULT-PATHNAME-DEFAULTS*)
                               nil nil nil nil nil))))
    (setq DIRECTORY
          (cond ((eq DIRECTORY not-found) (PATHNAME-DIRECTORY default))
                ((eq DIRECTORY (kw WILD)) (list (kw ABSOLUTE) (kw WILD-INFERIORS)))
                ((STRINGP DIRECTORY) (list (kw ABSOLUTE) DIRECTORY))
                (t DIRECTORY)))
    (when (eq HOST not-found)
      (setq HOST (PATHNAME-HOST default)))
    (setq DIRECTORY (convert-component DIRECTORY HOST CASE))
    (funcall (if (logical-host-p HOST) #'mklogpathname #'mkpathname)
		(if (logical-host-p HOST) (logical-host-name HOST) HOST)
                (if (eq DEVICE not-found) (PATHNAME-DEVICE default) DEVICE)
                DIRECTORY
                (if (eq NAME not-found)
		    (PATHNAME-NAME default)
		    (convert-component NAME HOST CASE))
                (if (eq TYPE not-found)
		    (PATHNAME-TYPE default)
		    (convert-component TYPE HOST CASE))
                (if (eq VERSION not-found) (PATHNAME-VERSION default) VERSION))))

(defun PATHNAMEP (object)
  (if (and (vectorp object)
	   (> (length object) 0)
	   (memq (aref object 0) '(PATHNAME LOGICAL-PATHNAME)))
      'T
      nil))

(defun convert-component (component host case)
  "Convert between a component of a pathname in local case and the same in
the CASE of a :CASE argument.  This works in both directions."
  (cond
    ((consp component)
     (mapcar (lambda (x) (convert-component x host case)) component))
    ((not (STRINGP component))
     component)
    ;; The components of logical pathnames are upper case, which is also
    ;; their common case.
    ((logical-host-p host)
     (upcase (el-string component)))
    ((eq case (kw LOCAL))
     component)
    ((eq case (kw COMMON))
     ;; Lower case is customary on the file system.
     (let* ((string (el-string component))
	    (upper (upcase string))
	    (lower (downcase string)))
       (cond
	 ((equal string upper)	lower)
	 ((equal string lower)	upper)
	 (t			string))))
    (t
     (type-error case `(MEMBER ,(kw LOCAL) ,(kw COMMON))))))

(defun component-in-case (component pathname case)
  (convert-component component (pathname-host pathname) case))

(cl:defun PATHNAME-HOST (pathname-designator &KEY (CASE (kw LOCAL)))
  (cl:values (pathname-host (PATHNAME pathname-designator))))

(cl:defun PATHNAME-DEVICE (pathname-designator &KEY (CASE (kw LOCAL)))
  (let ((pathname (PATHNAME pathname-designator)))
    (cl:values (component-in-case (pathname-device pathname) pathname CASE))))

(cl:defun PATHNAME-DIRECTORY (pathname-designator &KEY (CASE (kw LOCAL)))
  (let ((pathname (PATHNAME pathname-designator)))
    (cl:values (component-in-case (pathname-directory pathname) pathname CASE))))

(cl:defun PATHNAME-NAME (pathname-designator &KEY (CASE (kw LOCAL)))
  (let ((pathname (PATHNAME pathname-designator)))
    (cl:values (component-in-case (pathname-name pathname) pathname CASE))))

(cl:defun PATHNAME-TYPE (pathname-designator &KEY (CASE (kw LOCAL)))
  (let ((pathname (PATHNAME pathname-designator)))
    (cl:values (component-in-case (pathname-type pathname) pathname CASE))))

(defun PATHNAME-VERSION (pathname-designator)
  (pathname-version (PATHNAME pathname-designator)))

;;; Logical hosts are strings compared without regard to case.
(defvar *logical-pathname-translations* (make-hash-table :test #'equal))

(defun logical-host-name (host)
  (el-string (STRING-UPCASE host)))

(defun logical-host-p (host)
  (and (STRINGP host)
       (not (eq (gethash (logical-host-name host)
			 *logical-pathname-translations* not-found)
		not-found))))

(defun LOGICAL-PATHNAME-TRANSLATIONS (host)
  (unless (logical-host-p host)
    (ERROR 'SIMPLE-TYPE-ERROR (kw DATUM) host (kw EXPECTED-TYPE) 'STRING
	   (kw FORMAT-CONTROL) "~S is not a logical host."
	   (kw FORMAT-ARGUMENTS) (list host)))
  (gethash (logical-host-name host) *logical-pathname-translations*))

(defun set-logical-pathname-translations (host translations)
  (let ((name (logical-host-name host)))
    ;; Define the host first so its own patterns parse as logical pathnames.
    (unless (logical-host-p name)
      (puthash name nil *logical-pathname-translations*))
    (puthash name
	     (mapcar (lambda (translation)
		       (list (let ((from (first translation)))
			       (if (STRINGP from)
				   (cl:values (parse-logical-namestring from name))
				 from))
			     (PATHNAME (second translation))))
		     translations)
	     *logical-pathname-translations*))
  translations)

(defsetf LOGICAL-PATHNAME-TRANSLATIONS set-logical-pathname-translations)

(DEFSETF LOGICAL-PATHNAME-TRANSLATIONS (host) (trans)
  `(set-logical-pathname-translations ,host ,trans))

(defun LOAD-LOGICAL-PATHNAME-TRANSLATIONS (host)
  (if (logical-host-p host)
      nil
    (ERROR "No translations are known for the logical host ~S" host)))

(defun logical-namestring-host (string)
  "Return the logical host that prefixes STRING, or nil."
  (let ((colon (string-match ":" string)))
    (when colon
      (let ((host (logical-host-name (substring string 0 colon))))
	(when (logical-host-p host)
	  host)))))

(defun logical-component (string)
  (cond
    ((equal string "") nil)
    ((equal string "*") (kw WILD))
    ((equal string "**") (kw WILD-INFERIORS))
    (t (upcase string))))

(defvar logical-junk-allowed nil)

(defun logical-parse-error ()
  (if logical-junk-allowed
      (throw 'logical-junk nil)
      (ERROR 'PARSE-ERROR)))

(defun parse-logical-namestring (string &optional host)
  "Parse a logical STRING, using HOST when it doesn't name one."
  (let ((prefix (logical-namestring-host string)))
    (when prefix
      (when (and host (not (equal prefix (logical-host-name host))))
	(ERROR "The logical host of ~S is not ~S." string host))
      (setq host prefix
	    string (substring string (1+ (string-match ":" string)))))
    (when (string-match "[^-A-Za-z0-9*;.]" string)
      (logical-parse-error))
    (let* ((parts (split-string string ";"))
	   (file (split-string (car (last parts)) "\\."))
	   (directory (butlast parts))
	   (version (third file)))
      (when (> (length file) 3)
	(logical-parse-error))
      (mklogpathname
       (logical-host-name host) (kw UNSPECIFIC)
       (cond
	 ((equal (first directory) "")
	  (cons (kw RELATIVE) (mapcar #'logical-component (rest directory))))
	 (t
	  (cons (kw ABSOLUTE) (mapcar #'logical-component directory))))
       (logical-component (first file))
       (and (rest file) (logical-component (second file)))
       (cond
	 ((or (null version) (equal version "")) nil)
	 ((equal version "*") (kw WILD))
	 ((equal (upcase version) "NEWEST") (kw NEWEST))
	 ((string-match "\\`[0-9]+\\'" version) (string-to-number version))
	 (t (logical-parse-error)))))))

(defun logical-component-string (component)
  (cond
    ((null component) "")
    ((eq component (kw WILD)) "*")
    ((eq component (kw WILD-INFERIORS)) "**")
    ((eq component (kw NEWEST)) "NEWEST")
    ((integerp component) (number-to-string component))
    (t (el-string component))))

(defun logical-namestring (pathname)
  (concat (el-string (pathname-host pathname)) ":"
	  (logical-directory-namestring pathname)
	  (logical-file-namestring pathname)))

(defun logical-directory-namestring (pathname)
  (let ((directory (pathname-directory pathname)))
    (concat (if (eq (first directory) (kw RELATIVE)) ";" "")
	    (mapconcat (lambda (x) (concat (logical-component-string x) ";"))
		       (rest directory) ""))))

(defun logical-file-namestring (pathname)
  (let ((type (pathname-type pathname))
	(version (pathname-version pathname)))
    (concat (logical-component-string (pathname-name pathname))
	    (if type (concat "." (logical-component-string type)) "")
	    (if (and type version)
		(concat "." (logical-component-string version))
	      ""))))

(defun logical-pathname-p (object)
  (vector-and-typep object 'LOGICAL-PATHNAME))

(defun LOGICAL-PATHNAME (pathspec)
  (cond
    ((logical-pathname-p pathspec)
     pathspec)
    ((and (STRINGP pathspec) (logical-namestring-host (el-string pathspec)))
     (parse-logical-namestring (el-string pathspec)))
    ((and (vectorp pathspec) (> (length pathspec) 0)
	  (memq (aref pathspec 0) '(FILE-STREAM SYNONYM-STREAM))
	  (logical-pathname-p (PATHNAME pathspec)))
     (PATHNAME pathspec))
    (t
     (ERROR 'SIMPLE-TYPE-ERROR (kw DATUM) pathspec
	    (kw EXPECTED-TYPE) 'LOGICAL-PATHNAME
	    (kw FORMAT-CONTROL) "~S does not name a logical pathname."
	    (kw FORMAT-ARGUMENTS) (list pathspec)))))

(defun check-no-keywords (arguments)
  "Check the keyword arguments of a function that has none of its own."
  (when (cl-oddp (length arguments))
    (ERROR 'PROGRAM-ERROR))
  (unless (plist-get arguments (kw ALLOW-OTHER-KEYS))
    (while arguments
      (unless (eq (first arguments) (kw ALLOW-OTHER-KEYS))
	(ERROR 'PROGRAM-ERROR))
      (setq arguments (cddr arguments)))))

(defun TRANSLATE-LOGICAL-PATHNAME (pathname-designator &rest keys)
  (check-no-keywords keys)
  (translate-logical-pathname pathname-designator))

(defun translate-logical-pathname (pathname-designator)
  (let ((pathname (PATHNAME pathname-designator))
	(count 0))
    (while (logical-pathname-p pathname)
      (when (> (incf count) 100)
	(ERROR "Circular logical pathname translations for ~S" pathname))
      (let ((rule (find-if (lambda (rule) (PATHNAME-MATCH-P pathname (first rule)))
			   (LOGICAL-PATHNAME-TRANSLATIONS (pathname-host pathname)))))
	(unless rule
	  (file-error pathname))
	(setq pathname (TRANSLATE-PATHNAME pathname (first rule) (second rule)))))
    (cl:values pathname)))

(defun physical-pathname (pathname-designator)
  "Merge PATHNAME-DESIGNATOR with the defaults and resolve logical hosts."
  (translate-logical-pathname (MERGE-PATHNAMES pathname-designator)))

(defun physical-filename (pathname-designator)
  "The host's name for the file that a pathname designator specifies."
  (let ((pathname (physical-pathname pathname-designator)))
    (when (WILD-PATHNAME-P pathname)
      (file-error (PATHNAME pathname-designator)))
    (el-string (NAMESTRING pathname))))

;;; *DEFAULT-PATHNAME-DEFAULTS* defined below.

(defun maybe-empty (component)
  (cond
    ((null component)			"")
    ((eq component (kw UNSPECIFIC))	"")
    ((eq component (kw NEWEST))		"")
    ((eq component (kw WILD))		"*")
    ((eq component (kw PREVIOUS))	"~")
    ((INTEGERP component)		(format ".~%d~" component))
    (t					component)))

(defun NAMESTRING (pathname-designator)
  (let ((pathname (PATHNAME pathname-designator)))
    (if (logical-pathname-p pathname)
	(logical-namestring pathname)
      (physical-namestring pathname))))

(defun physical-namestring (pathname)
  (concat (physical-directory-namestring pathname)
	  (physical-file-namestring pathname)))

(defun physical-file-namestring (pathname)
  (let ((type (pathname-type pathname)))
    (concat (el-string (maybe-empty (pathname-name pathname)))
	    ;; An empty type isn't the same as none.
	    (if (memq type (list nil (kw UNSPECIFIC))) "" ".")
	    (el-string (maybe-empty type))
	    (maybe-empty (pathname-version pathname)))))

(defun FILE-NAMESTRING (pathname-designator)
  (let ((pathname (PATHNAME pathname-designator)))
    (cl:values (if (logical-pathname-p pathname)
		   (logical-file-namestring pathname)
		   (physical-file-namestring pathname)))))

(defun DIRECTORY-NAMESTRING (pathname-designator)
  (let ((pathname (PATHNAME pathname-designator)))
    (cl:values (if (logical-pathname-p pathname)
		   (logical-directory-namestring pathname)
		   (physical-directory-namestring pathname)))))

(defun physical-directory-namestring (pathname)
  (let ((directory (pathname-directory pathname)))
    (when (eq directory (kw WILD))
      (setq directory (list (kw ABSOLUTE) (kw WILD-INFERIORS))))
    (cond
      ((atom directory)
       "")
      ((equal directory (list (kw RELATIVE)))
       "./")
      (t
       (concat (if (eq (first directory) (kw ABSOLUTE)) "/" "")
	       (mapconcat
		(lambda (component)
		  (concat (cond
			    ((STRINGP component)	(el-string component))
			    ((memq component (list (kw UP) (kw BACK)))
							"..")
			    ((eq component (kw WILD))	"*")
			    ((eq component (kw WILD-INFERIORS))
							"**")
			    (t
			     (type-error component
					 `(OR STRING
					      (MEMBER
					       ,(kw BACK) ,(kw WILD) ,(kw UP)
					       ,(kw WILD-INFERIORS))))))
			  "/"))
		(remove-back-components (rest directory)) ""))))))

(defun remove-back-components (directory)
  "Remove each :BACK in a list of directories, and the string before it."
  (let ((result nil))
    (dolist (component directory (nreverse result))
      (if (and (eq component (kw BACK))
	       result
	       (or (STRINGP (first result)) (eq (first result) (kw WILD))))
	  (pop result)
	  (push component result)))))

(defun HOST-NAMESTRING (pathname-designator)
  (cl:values (maybe-empty (pathname-host (PATHNAME pathname-designator)))))

(cl:defun ENOUGH-NAMESTRING (pathname-designator &OPTIONAL
			     (defaults *DEFAULT-PATHNAME-DEFAULTS*))
  ;; It is required that
  ;;   (merge-pathnames (enough-namestring pathname defaults) defaults)
  ;;   == (merge-pathnames (parse-namestring pathname nil defaults) defaults)
  (let* ((pathname (PATHNAME pathname-designator))
	 (defaults (PATHNAME defaults))
	 (directory (pathname-directory pathname))
	 (prefix (pathname-directory defaults)))
    (cl:values
     (if (and (EQUAL (pathname-host pathname) (pathname-host defaults))
	      (EQUAL (pathname-device pathname) (pathname-device defaults))
	      (consp directory) (consp prefix)
	      (eq (first directory) (kw ABSOLUTE))
	      (progn
		(while (and directory prefix
			    (EQUAL (first directory) (first prefix)))
		  (pop directory)
		  (pop prefix))
		(null prefix)))
	 (NAMESTRING (MAKE-PATHNAME (kw DIRECTORY)
				    (and directory
					 (cons (kw RELATIVE) directory))
				    (kw DEFAULTS) pathname))
	 (NAMESTRING pathname)))))

(defun slashp (char)
  (ch= char 47))

(defun parse-dir (string)
  (when string
    (when (ch= (CHAR string 0) 126)
      (setq string (expand-file-name string)))
    (let* ((start 0)
	   (dir (if (slashp (CHAR string 0))
		    (progn (incf start)
			   (list (kw ABSOLUTE)))
		    (list (kw RELATIVE)))))
      (do ((i start)
	   (j 1 (1+ j)))
	  ((eq j (LENGTH string))
	   (when (> j i)
	     (push (SUBSEQ string i j) dir)))
	(when (slashp (CHAR string j))
	  (let ((component (SUBSEQ string i j)))
	    (cond
	      ((STRING= component "*")		(push (kw WILD) dir))
	      ((STRING= component "**")		(push (kw WILD-INFERIORS) dir))
	      ((STRING= component "..")		(push (kw UP) dir))
	      ((STRING= component "."))		;Nothing.
	      (t				(push component dir))))
	  (setq i (1+ j))))
      (nreverse dir))))

(DEFVAR *DEFAULT-PATHNAME-DEFAULTS*
  (mkpathname nil nil (parse-dir default-directory) nil nil nil))

(defun parse-ver (name string)
  (if (STRING= name "")
      nil
      (cond
	((STRING= string "")		(kw NEWEST))
	((STRING= string "~")		(kw PREVIOUS))
	((and (ch= (CHAR string 0) 46)
	      (ch= (CHAR string 1) 126)
	      (ch= (CHAR string (1- (LENGTH string))) 126))
					(PARSE-INTEGER string (kw START) 2
						       (kw JUNK-ALLOWED) t))
	(t				(error "invalid version")))))

(defun maybe-wild (string)
  (cond
    ((equal string "")		nil)
    ((equal string "*")		(kw WILD))
    (t				string)))

(defun parse-physical-namestring (string)
  (let* ((dir (parse-dir (file-name-directory string)))
	 (file (file-name-nondirectory string))
	 (base (file-name-sans-versions file))
	 (version (parse-ver base (substring file (length base))))
	 (dot (string-match "\\.[^.]*\\'" base)))
    (cond
      ((equal file ".")
       (mkpathname nil nil (or dir (list (kw RELATIVE))) nil nil nil))
      ((equal file "..")
       (mkpathname nil nil (append (or dir (list (kw RELATIVE)))
				   (list (kw UP)))
		   nil nil nil))
      ;; The name of a dot file includes the first dot.
      ((and dot (> dot 0))
       (let ((type (substring base (1+ dot))))
	 (mkpathname nil nil dir
		     (maybe-wild (substring base 0 dot))
		     (if (equal type "") "" (maybe-wild type))
		     version)))
      (t
       (mkpathname nil nil dir (maybe-wild base) nil version)))))

(cl:defun PARSE-NAMESTRING (thing &OPTIONAL host
			    (default *DEFAULT-PATHNAME-DEFAULTS*)
			    &KEY (START 0) END JUNK-ALLOWED)
  (cond
    ((not (STRINGP thing))
     (let ((pathname (PATHNAME thing)))
       (unless (or (null host)
		   (EQUAL (pathname-host pathname) host)
		   (and (logical-host-p host)
			(EQUAL (pathname-host pathname)
			       (logical-host-name host))))
	 (ERROR "The host of ~S isn't ~S." pathname host))
       (cl:values pathname START)))
    (t
     (let* ((end (check-bounds START END (LENGTH thing)))
	    (string (substring (el-string thing) START end))
	    (default (PATHNAME default))
	    (logical-host (or (logical-namestring-host string)
			      (and (logical-host-p host) host)
			      (and (null host)
				   (logical-pathname-p default)
				   (pathname-host default)))))
       (cond
	 ((null logical-host)
	  (cl:values (parse-physical-namestring string) end))
	 (JUNK-ALLOWED
	  (let ((pathname (let ((logical-junk-allowed t))
			    (catch 'logical-junk
			      (parse-logical-namestring
			       string (or host logical-host))))))
	    (cl:values pathname (if pathname end START))))
	 (t
	  (cl:values (parse-logical-namestring string (or host logical-host))
		     end)))))))

(cl:defun WILD-PATHNAME-P (pathname-designator &OPTIONAL field)
  (if (wild-pathname-p (PATHNAME pathname-designator) field)
      (cl:values 'T)
      (cl:values nil)))

(defun wild-pathname-p (pathname field)
  (cond
    ((eq field (kw HOST))
     (eq (pathname-host pathname) (kw WILD)))
    ((eq field (kw DEVICE))
     (eq (pathname-device pathname) (kw WILD)))
    ((eq field (kw DIRECTORY))
     (let ((directory (pathname-directory pathname)))
       (if (consp directory)
           (or (memq (kw WILD) directory)
               (memq (kw WILD-INFERIORS) directory))
           (eq directory (kw WILD)))))
    ((eq field (kw NAME))
     (eq (pathname-name pathname) (kw WILD)))
    ((eq field (kw TYPE))
     (eq (pathname-type pathname) (kw WILD)))
    ((eq field (kw VERSION))
     (eq (pathname-version pathname) (kw WILD)))
    ((null field)
     (some (lambda (f) (wild-pathname-p pathname f))
           `(,(kw HOST) ,(kw DEVICE) ,(kw DIRECTORY)
             ,(kw NAME) ,(kw TYPE) ,(kw VERSION))))
    (t
     (type-error field `(MEMBER NULL ,(kw HOST) ,(kw DEVICE) ,(kw DIRECTORY)
                                ,(kw NAME) ,(kw TYPE) ,(kw VERSION))))))

(defun component-match-p (component wildcard)
  (or (eq wildcard (kw WILD))
      (EQUAL component wildcard)
      ;; Files have no versions here.
      (and (memq component (list nil (kw NEWEST) (kw UNSPECIFIC)))
	   (memq wildcard (list nil (kw NEWEST) (kw UNSPECIFIC))))))

(defun directories-match-p (directories wildcards)
  (cond
    ((null wildcards)
     (null directories))
    ((eq (first wildcards) (kw WILD-INFERIORS))
     (or (directories-match-p directories (rest wildcards))
	 (and directories
	      (directories-match-p (rest directories) wildcards))))
    ((null directories)
     nil)
    ((component-match-p (first directories) (first wildcards))
     (directories-match-p (rest directories) (rest wildcards)))))

(defvar *wild-pathname* (mkpathname (kw WILD) (kw WILD) (kw WILD)
				    (kw WILD) (kw WILD) (kw WILD)))

(defun PATHNAME-MATCH-P (pathname-designator wildcard)
  (let* ((pathname (PATHNAME pathname-designator))
	 (wildcard (MERGE-PATHNAMES wildcard *wild-pathname* (kw WILD)))
	 (directory (pathname-directory pathname))
	 (wild-directory (pathname-directory wildcard)))
    (if (and (component-match-p (pathname-host pathname)
				(pathname-host wildcard))
	     (component-match-p (pathname-device pathname)
				(pathname-device wildcard))
	     (or (atom wild-directory)
		 (directories-match-p (ensure-list directory) wild-directory))
	     (component-match-p (pathname-name pathname)
				(pathname-name wildcard))
	     (component-match-p (pathname-type pathname)
				(pathname-type wildcard))
	     (component-match-p (pathname-version pathname)
				(pathname-version wildcard)))
	(cl:values 'T)
	(cl:values nil))))

(defun wild-or-nil (x y)
  (if (or (null x) (eq x (kw WILD)))
      y
      x))

(defun translate-dir (source from to)
  (let ((captures nil)
        (translated nil))
    (while (consp from)
      (let ((component (pop from)))
        (cond
          ((eq component (kw WILD-INFERIORS))
           (let ((matched nil))
             (while (and source (not (directories-match-p source from)))
               (push (pop source) matched))
             (push (nreverse matched) captures)))
          ((eq component (kw WILD))
           (push (list (pop source)) captures))
          (t (pop source)))))
    (setq captures (nreverse captures))
    (dolist (component to (nreverse translated))
      (if (or (eq component (kw WILD)) (eq component (kw WILD-INFERIORS)))
          (progn
            (unless captures (ERROR 'ERROR))
            (dolist (directory (pop captures))
              (push directory translated)))
        (push component translated)))))

(defun logical-to-host-case (pathname)
  (let ((down (lambda (x) (if (STRINGP x) (downcase (el-string x)) x))))
    (mklogpathname (pathname-host pathname) (pathname-device pathname)
		   (mapcar down (pathname-directory pathname))
		   (funcall down (pathname-name pathname))
		   (funcall down (pathname-type pathname))
		   (pathname-version pathname))))

(defun TRANSLATE-PATHNAME (source from-wildcard to-wildcard &rest keys)
  (check-no-keywords keys)
  (let ((source (PATHNAME source))
	(from-wildcard (PATHNAME from-wildcard))
	(to-wildcard (PATHNAME to-wildcard)))
    (unless (PATHNAME-MATCH-P source from-wildcard)
      (ERROR "~S doesn't match ~S." source from-wildcard))
    ;; Logical pathnames are upper case; files on the host normally aren't.
    (when (and (logical-pathname-p source) (not (logical-pathname-p to-wildcard)))
      (setq source (logical-to-host-case source)))
    (funcall
     (if (logical-pathname-p to-wildcard) #'mklogpathname #'mkpathname)
     (if (or (logical-pathname-p to-wildcard) (not (logical-pathname-p source)))
	 (wild-or-nil (pathname-host to-wildcard) (pathname-host source))
       (pathname-host to-wildcard))
     (if (or (logical-pathname-p to-wildcard) (not (logical-pathname-p source)))
	 (wild-or-nil (pathname-device to-wildcard) (pathname-device source))
       (pathname-device to-wildcard))
     (translate-dir (pathname-directory source)
		    (pathname-directory from-wildcard)
		    (pathname-directory to-wildcard))
     (wild-or-nil (pathname-name to-wildcard) (pathname-name source))
     (wild-or-nil (pathname-type to-wildcard) (pathname-type source))
     (wild-or-nil (pathname-version to-wildcard) (pathname-version source)))))

(defun merge-directories (dir1 dir2)
  (cond
    ((null dir1)
     dir2)
    ((and (consp dir1) (eq (first dir1) (kw RELATIVE)) (consp dir2))
     (cons (first dir2)
	   (remove-back-components (append (rest dir2) (rest dir1)))))
    (t
     dir1)))

(cl:defun MERGE-PATHNAMES (pathname-designator
			   &OPTIONAL
			   (default-designator *DEFAULT-PATHNAME-DEFAULTS*)
			   (default-version (kw NEWEST)))
  (let* ((pathname (PATHNAME pathname-designator))
	 (default (PATHNAME default-designator))
	 (host (or (pathname-host pathname) (pathname-host default)))
	 (logicalp (or (logical-pathname-p pathname)
		       (and (null (pathname-host pathname))
			    (logical-pathname-p default))))
	 ;; The components of physical pathnames may be in lower case.
	 (convert (if logicalp
		      (lambda (x) (convert-component x host (kw LOCAL)))
		      #'identity)))
    (cl:values
     (funcall (if logicalp #'mklogpathname #'mkpathname)
	      host
	      (or (pathname-device pathname) (pathname-device default))
	      (funcall convert (merge-directories (pathname-directory pathname)
						  (pathname-directory default)))
	      (funcall convert (or (pathname-name pathname)
				   (pathname-name default)))
	      (funcall convert (or (pathname-type pathname)
				   (pathname-type default)))
	      (or (pathname-version pathname)
		  (if (pathname-name pathname)
		      default-version
		      (or (pathname-version default) default-version)))))))
