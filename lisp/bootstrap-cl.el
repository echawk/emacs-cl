;;; bootstrap-cl.el --- Common Lisp libraries built with emacs-cl -*- lexical-binding: nil -*-

(defvar emacs-cl-building-libraries nil)
(defconst emacs-cl-closette-source "lisp/closette.lisp")
(defconst emacs-cl-asdf-source "asdf/build/asdf-emcl.lisp")

(defconst emacs-cl-common-macros
  '("RETURN" "UNLESS" "WHEN" "WITH-ACCESSORS" "WITH-SLOTS"))
(defconst emacs-cl-constrictor-functions '("COPY-TREE" "LIST-LENGTH" "NRECONC"))

;; Keep each group in dependency order. The first two groups install selected
;; operators. The subsequent groups are whole runtime ASDF systems.
(defconst emacs-cl-library-files
  (list
   (cons "lib/constrictor/Code/" (mapcar #'downcase emacs-cl-constrictor-functions))
   (cons "lib/common-macros/Common-macro-definitions/Low/"
         (mapcar #'downcase emacs-cl-common-macros))
   '("lib/acclimation/" "packages" "locale" "date" "language"
     "language-english" "language-french" "language-swedish"
     "language-vietnamese" "language-japanese" "language-polish"
     "language-german" "language-afrikaans" "condition" "restart"
     "documentation" "init")
   '("lib/trivial-package-locks/code/" "packages" "locks")
   '("lib/trinsic/code/" "packages" "interface")
   '("lib/trivial-with-current-source-form/code/" "package" "unsupported" "macro")
   '("contrib/" "closer-mop-emcl")
   '("lib/closer-mop/" "closer-mop-shared")
   '("lib/khazern/code/" "packages" "interface" "utilities" "types" "conditions"
     "conditions-english" "binding" "parser" "clause" "expansion"
     "variable-init-and-stepping-clauses" "value-accumulation-clauses"
     "termination-test-clauses" "unconditional-execution-clauses"
     "conditional-execution-clauses" "miscellaneous-clauses"
     "extrinsic/packages" "extrinsic/loop")
   '("lib/ecclesia/" "packages" "conditions" "condition-reporters-english"
     "argcount" "list-structure" "form" "declarations" "lambda-list-parsing"
     "lambda-list-canonicalization" "destructuring" "canonicalized-destructuring")
   '("lib/clostrophilia/Code/" "Package/packages"
     "Method-combination/condition-types" "Method-combination/method-group-specifier"
     "Method-combination/method-discriminator" "Method-combination/long-form-expansion")
   '("contrib/" "clostrophilia-classes-emcl")
   '("lib/clostrophilia/Code/" "Dependent-maintenance/generic-functions"
     "Dependent-maintenance/methods")
   '("contrib/" "clostrophilia-emcl")
   '("lib/concrete-syntax-tree/" "packages" "generic-functions" "conditions"
     "utilities" "cst" "cons-cst" "listify" "cstify" "cst-from-expression"
     "quasiquotation" "reconstruct" "declarations" "body" "list-structure"
     "bindings" "condition-reporters-english")
   '("contrib/" "gray-streams-emcl")))

(defconst emacs-cl-preloaded-systems
  '("acclimation" "trivial-package-locks" "trinsic"
    "trivial-with-current-source-form" "closer-mop" "khazern" "khazern-extrinsic"
    "ecclesia" "clostrophilia-package" "concrete-syntax-tree"
    "nontrivial-gray-streams"))

;; The pretty printer and the full FORMAT. They take longer to load than
;; everything above together, and ordinary printing does not need them, so
;; emacs-cl-require-printing loads them on first use.
(defconst emacs-cl-printing-files
  '(("lib/quaviver/code/" "packages" "schubfach/packages")
    ("contrib/" "quaviver-host-emcl")
    ("lib/quaviver/code/" "write-digits")
    ("lib/incless/code/" "packages" "interface" "write-object")
    ("lib/inravina/code/" "packages" "types" "interface" "logical-block"
     "list-printers" "form-printers" "object-printers" "dispatch"
     "pretty-stream" "implementation")
    ("lib/invistra/code/" "packages" "utilities" "conditions" "generic-functions"
     "directive" "parse-control-string" "format" "expansion" "basic-output"
     "radix-control" "floating-point-printers" "printer-operations"
     "pretty-printer-operations" "layout-control" "control-flow-operations"
     "miscellaneous-operations" "miscellaneous-pseudo-operations"
     "condition-reporters-en")
    ("contrib/" "printing-emcl")))

(defun emacs-cl-native-capable-p ()
  (and (fboundp 'native-comp-available-p) (native-comp-available-p)))

(defun emacs-cl-build-native-p ()
  (pcase (getenv "EMACS_CL_COMPILER")
    ("native" (emacs-cl-require-native-compiler) t)
    ("byte" nil)
    (_ (emacs-cl-native-capable-p))))

(defun emacs-cl-library-cache (native)
  (expand-file-name
   (if native
       (progn (require 'comp) (concat "lisp/.eln/common-lisp/" comp-native-version-dir "/"))
     (concat "lisp/.eln/common-lisp/byte-" emacs-version "/"))
   emacs-cl-root-directory))

(defun emacs-cl-runtime-library-cache ()
  (let ((native (and (not (equal (getenv "EMACS_CL_COMPILER") "byte"))
                     (emacs-cl-native-capable-p)
                     (emacs-cl-library-cache t))))
    (if (and native (file-directory-p native)) native (emacs-cl-library-cache nil))))

(defun emacs-cl-library-output (source cache)
  (concat (file-name-sans-extension (expand-file-name source cache))
          (if (string-prefix-p "byte-" (file-name-nondirectory (directory-file-name cache)))
              ".elc" ".eln")))

(defun emacs-cl-library-input-time ()
  (let ((directory (expand-file-name "lisp/" emacs-cl-root-directory))
        (latest 0))
    (dolist (file (cons "closette.lisp"
                        (mapcar (lambda (name) (concat name ".el"))
                                (append '("bootstrap-cl" "load-cl" "cl-clos") *cl-files*))))
      (let ((time (file-attribute-modification-time
                   (file-attributes (expand-file-name file directory)))))
        (when (time-less-p latest time)
          (setq latest time))))
    latest))

(defun emacs-cl-load-library-file (source cache latest build &optional compile-only)
  (let* ((input (expand-file-name source emacs-cl-root-directory))
         (output (emacs-cl-library-output source cache))
         (input-time (file-attribute-modification-time (file-attributes input)))
         (output-time (file-attribute-modification-time (file-attributes output))))
    (unless input-time
      (error "Missing %s. Initialize the library submodules with git submodule update --init" source))
    (when (time-less-p latest input-time)
      (setq latest input-time))
    (when (and build (or (not output-time) (time-less-p output-time latest)))
      (make-directory (file-name-directory output) t)
      (message "Compiling %s" source)
      (when (cl-third (MULTIPLE-VALUE-LIST
                       (COMPILE-FILE input (kw OUTPUT-FILE) output)))
        (error "Compilation failed for %s" source)))
    (unless compile-only
      (let ((compiled (or build (and output-time (not (time-less-p output-time latest))))))
        (LOAD (if compiled output input))))
    latest))

(defvar emacs-cl-legacy-loop nil)
(defvar emacs-cl-khazern-loop nil)
(defvar emacs-cl-expanding-loop nil)

;; The evaluator expands a macro form each time it evaluates it.  Khazern takes
;; far longer to expand a LOOP than most loops take to run, and its expansion
;; depends on the form alone.
(defvar emacs-cl-loop-expansions (make-hash-table :test 'eq :weakness 'key)
  "Maps a LOOP form to a copy of it, to notice changes, and its expansion.")

(defun emacs-cl-expand-loop (form environment)
  ;; Khazern's expansion uses LOOP internally.
  (if emacs-cl-expanding-loop
      (FUNCALL emacs-cl-legacy-loop form environment)
    (let ((known (gethash form emacs-cl-loop-expansions)))
      (if (and known (emacs-cl-same-elements-p form (car known)))
          (cdr known)
        (let* ((emacs-cl-expanding-loop t)
               (expansion (FUNCALL emacs-cl-khazern-loop form environment)))
          (puthash form (cons (copy-sequence form) expansion)
                   emacs-cl-loop-expansions)
          expansion)))))

(defun emacs-cl-same-elements-p (list1 list2)
  (while (and (consp list1) (consp list2) (eq (car list1) (car list2)))
    (setq list1 (cdr list1) list2 (cdr list2)))
  (eq list1 list2))

(defun emacs-cl-install-bootstrap-operators (directory)
  (cond
   ((equal directory "lib/constrictor/Code/")
    (dolist (name emacs-cl-constrictor-functions)
      (let ((source (FIND-SYMBOL name "CONSTRICTOR"))
            (target (FIND-SYMBOL name "COMMON-LISP")))
        (when (INTERPRETED-FUNCTION-P (FDEFINITION source))
          (COMPILE source))
        (fset target (FDEFINITION source))))
    (pushnew (kw CONSTRICTOR) *FEATURES*))
   ((equal directory "lib/common-macros/Common-macro-definitions/Low/")
    (dolist (name emacs-cl-common-macros)
      (let* ((source (FIND-SYMBOL name "COMMON-MACRO-DEFINITIONS"))
             (target (FIND-SYMBOL name "COMMON-LISP"))
             (function (MACRO-FUNCTION source))
             (implementation (if (INTERPRETED-FUNCTION-P function)
                                 (COMPILE nil function)
                               function)))
        (puthash source implementation *macro-functions*)
        (puthash target implementation *macro-functions*)
        ;; The ASDF system of Common Macros puts more in the package, and
        ;; expects these names to be those of Common Lisp there.
        (UNINTERN source "COMMON-MACRO-DEFINITIONS")))
    (pushnew (kw COMMON-MACROS) *FEATURES*))))

;; The time of the newest input of the libraries loaded at startup.
(defvar emacs-cl-library-latest-input nil)

(defun emacs-cl-load-library-groups (groups cache latest build)
  (dolist (group groups latest)
    (dolist (file (cdr group))
      (setq latest
            (emacs-cl-load-library-file (concat (car group) file ".lisp") cache latest build)))
    (emacs-cl-install-bootstrap-operators (car group))))

(defvar emacs-cl-printing-state nil "Nil, `loading' or `loaded'.")

(defun emacs-cl-require-printing (&optional build)
  (when (eq emacs-cl-printing-state 'loading)
    (error "The printing libraries need themselves to load"))
  (unless emacs-cl-printing-state
    (unless emacs-cl-library-latest-input
      (error "The printing libraries are not available yet"))
    (setq emacs-cl-printing-state 'loading)
    (unwind-protect
        (let ((inhibit-message (not build))
              (gc-cons-threshold (max gc-cons-threshold (* 128 1024 1024)))
              (*condition-handler-alist* nil))
          (EVAL
           `(WITH-STANDARD-IO-SYNTAX
             (LET ((*PRINT-READABLY* nil))
              (emacs-cl-load-library-groups
               emacs-cl-printing-files
               ,(if build (emacs-cl-library-cache emacs-cl-native-compiler)
                  (emacs-cl-runtime-library-cache))
               (QUOTE ,emacs-cl-library-latest-input) (QUOTE ,build)))))
          (setq emacs-cl-printing-state 'loaded))
      (when (eq emacs-cl-printing-state 'loading)
        (setq emacs-cl-printing-state nil)))))

(defun emacs-cl-bootstrap-libraries (&optional build)
  (let* ((cache (if build (emacs-cl-library-cache emacs-cl-native-compiler)
                  (emacs-cl-runtime-library-cache)))
         (latest (emacs-cl-library-input-time))
         (gc-cons-threshold (max gc-cons-threshold (* 128 1024 1024))))
    (pushnew (kw CLOSETTE) *FEATURES*)
    (EVAL `(DEFPACKAGE "CONSTRICTOR"
             (,(keyword "USE") "COMMON-LISP")
             (,(keyword "SHADOW") ,@emacs-cl-constrictor-functions)
             (,(keyword "EXPORT") ,@emacs-cl-constrictor-functions)))
    (EVAL `(DEFPACKAGE "COMMON-MACRO-DEFINITIONS"
             (,(keyword "USE") "COMMON-LISP")
             (,(keyword "SHADOW") ,@emacs-cl-common-macros)))
    (setq emacs-cl-library-latest-input
          (emacs-cl-load-library-groups emacs-cl-library-files cache latest build))
    (let* ((loop (FIND-SYMBOL "LOOP" "COMMON-LISP"))
           (finish (FIND-SYMBOL "LOOP-FINISH" "COMMON-LISP")))
      (setq emacs-cl-legacy-loop (MACRO-FUNCTION loop)
            emacs-cl-khazern-loop (MACRO-FUNCTION (FIND-SYMBOL "LOOP" "KHAZERN-EXTRINSIC")))
      (puthash loop #'emacs-cl-expand-loop *macro-functions*)
      (puthash finish (MACRO-FUNCTION (FIND-SYMBOL "LOOP-FINISH" "KHAZERN-EXTRINSIC"))
               *macro-functions*))
    (dolist (system emacs-cl-preloaded-systems)
      (pushnew (keyword (upcase system)) *FEATURES*))))

(defun emacs-cl-build-libraries ()
  (let* ((emacs-cl-native-compiler (emacs-cl-build-native-p))
         (cache (emacs-cl-library-cache emacs-cl-native-compiler))
         (latest (emacs-cl-library-input-time)))
    ;; This build process already bootstrapped CLOS from source.
    (emacs-cl-load-library-file emacs-cl-closette-source cache latest t t)
    (emacs-cl-bootstrap-libraries t)
    (emacs-cl-require-printing t)))

(defun emacs-cl-build-asdf ()
  (when (file-readable-p (expand-file-name emacs-cl-asdf-source emacs-cl-root-directory))
    (let* ((emacs-cl-native-compiler (emacs-cl-build-native-p))
           (cache (emacs-cl-library-cache emacs-cl-native-compiler))
           (output (emacs-cl-library-output emacs-cl-asdf-source cache))
           (emacs-cl-expanding-loop t)
           (gc-cons-threshold (max gc-cons-threshold (* 128 1024 1024)))
           (loaded nil))
      (emacs-cl-load-library-file emacs-cl-asdf-source cache
                                 (emacs-cl-library-input-time) t t)
      (unwind-protect
          (progn (LOAD output) (setq loaded t))
        (unless loaded
          (delete-file output))))))

(defun emacs-cl-require-asdf ()
  (unless (file-readable-p (expand-file-name emacs-cl-asdf-source emacs-cl-root-directory))
    (ERROR "Build ASDF first with make asdf-emcl in ~A" emacs-cl-root-directory))
  (let ((emacs-cl-expanding-loop t)
        (gc-cons-threshold (max gc-cons-threshold (* 128 1024 1024))))
    (emacs-cl-load-library-file emacs-cl-asdf-source
                               (emacs-cl-runtime-library-cache)
                               (emacs-cl-library-input-time) nil)
    (let ((register (FIND-SYMBOL "REGISTER-IMMUTABLE-SYSTEM" "ASDF"))
          (find-system (FIND-SYMBOL "FIND-SYSTEM" "ASDF"))
          (clear-system (FIND-SYMBOL "CLEAR-SYSTEM" "ASDF"))
          (version (FIND-SYMBOL "COMPONENT-VERSION" "ASDF"))
          (source-file (FIND-SYMBOL "SYSTEM-SOURCE-FILE" "ASDF")))
      (dolist (system emacs-cl-preloaded-systems)
        (let ((definition (FUNCALL find-system system)))
          ;; Let ASDF create the preloaded instance with completed load
          ;; actions. Preserve the version and location of the real system.
          (FUNCALL clear-system system)
          (FUNCALL register system (kw VERSION) (FUNCALL version definition)
                   (kw SOURCE-FILE) (FUNCALL source-file definition)))))))
