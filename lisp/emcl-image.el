;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;; emcl-image.el --- save emacs-cl in an image that bin/emcl starts from

;;; Commentary:

;; Loading emacs-cl takes about half a second.  Emacs can save its state
;; with DUMP-EMACS-PORTABLE and start from it in a tenth of that time.  `make'
;; does so at the end of the build:
;;
;;   emacs -Q --batch -l emcl-image.el
;;
;; It writes two files to the directory .eln:
;;
;;   emcl-FINGERPRINT.pdmp  the image for the Emacs with this fingerprint
;;   emcl-image-inputs      the root directory, and the files in the image
;;
;; bin/emcl loads the source instead when one of those files is newer than
;; the image.

;;; Code:

(defvar emcl-image-directory
  (expand-file-name ".eln/" (file-name-directory load-file-name)))

(defvar emcl-image-hash-tables nil
  "Alist of variables and the contents of their hash tables.
Emacs can't save tables that use one of our own tests.")

(defun emcl-image-inputs ()
  (append (mapcar (lambda (name) (concat "lisp/" name ".el"))
		  (append '("load-cl" "bootstrap-cl" "cl-clos" "emcl-image")
			  *cl-files*))
	  (mapcan (lambda (group)
		    (mapcar (lambda (file) (concat (car group) file ".lisp"))
			    (cdr group)))
		  (append '(("lisp/" "closette"))
			  emacs-cl-library-files emacs-cl-printing-files))))

(defun emcl-image-fingerprint ()
  (with-temp-buffer
    (call-process (expand-file-name invocation-name invocation-directory)
		  nil t nil "--fingerprint")
    (goto-char (point-min))
    (and (re-search-forward "^[0-9a-f]\\{64\\}$" nil t)
	 (match-string 0))))

(defun emcl-image-fix-native-code ()
  "Make the names of native code relative to Emacs, as it wants to save them."
  (when (fboundp 'subr-native-elisp-p)
    (let ((units (make-hash-table :test 'eq)))
      (mapatoms
       (lambda (symbol)
	 (let ((function (symbol-function symbol)))
	   (when (eq (car-safe function) 'macro)
	     (setq function (cdr function)))
	   (when (subr-native-elisp-p function)
	     (puthash (subr-native-comp-unit function) t units)))))
      ;; Nothing but closures may refer to the others.
      (when (boundp 'comp-loaded-comp-units-h)
	(maphash (lambda (file unit) (puthash unit t units))
		 comp-loaded-comp-units-h))
      (maphash
       (lambda (unit value)
	 (let ((file (file-relative-name (native-comp-unit-file unit)
					 invocation-directory)))
	   (native-comp-unit-set-file unit (cons file file))))
       units))))

(defun emcl-image-save ()
  (let* ((fingerprint (emcl-image-fingerprint))
	 (image (expand-file-name (format "emcl-%s.pdmp" fingerprint)
				  emcl-image-directory))
	 (inputs (expand-file-name "emcl-image-inputs" emcl-image-directory)))
    (dolist (file (directory-files emcl-image-directory t "\\`emcl-.*pdmp"))
      (delete-file file))
    (when fingerprint
      (with-temp-file inputs
	(insert emacs-cl-root-directory "\n")
	(dolist (file (emcl-image-inputs))
	  (insert file "\n")))
      (emacs-cl-require-printing)
      (dolist (variable (list (FIND-SYMBOL "*EQL-SPECIALIZERS*" "CLOSETTE")))
	(let ((entries nil))
	  (maphash (lambda (key value) (push (cons key value) entries))
		   (symbol-value variable))
	  (push (cons variable entries) emcl-image-hash-tables)
	  (set variable nil)))
      (emcl-image-fix-native-code)
      ;; Replace the image in one step, in case it's in use.
      (let ((temporary (concat image ".new")))
	(unwind-protect
	    (progn
	      (dump-emacs-portable temporary)
	      (rename-file temporary image t))
	  (when (file-exists-p temporary)
	    (delete-file temporary)))))))

(defun emcl-image-restore ()
  "Set what depends on the running Emacs, or can't be saved."
  (dolist (entry emcl-image-hash-tables)
    (let ((table (MAKE-HASH-TABLE (kw TEST) 'EQL)))
      (dolist (pair (cdr entry))
	(puthash (car pair) (cdr pair) table))
      (set (car entry) table)))
  (setq *DEFAULT-PATHNAME-DEFAULTS*
	(mkpathname nil nil (parse-dir default-directory) nil nil nil)))

(when (fboundp 'dump-emacs-portable)
  (let ((inhibit-message t))
    (load (expand-file-name "load-cl.el" (file-name-directory load-file-name))
	  nil t))
  (condition-case error
      (emcl-image-save)
    (error
     (message "No image for bin/emcl: %s" (error-message-string error)))))

;;; emcl-image.el ends here
