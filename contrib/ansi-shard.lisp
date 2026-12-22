;;;; Run part of the upstream ANSI suite for bin/emcl-ansi-report.
;;;;
;;;; The driver sets ANSI_CHAPTER to a directory of the suite, ANSI_FILES to a
;;;; space separated list of its test files (empty for the whole chapter),
;;;; ANSI_RESULTS to a file that receives one line per event, and ANSI_SKIP to
;;;; the number of tests to pass over after a restart.
;;;;
;;;; Events: "T name" before a test runs, "P name" or "F name" after it, "L file
;;;; error" for a form that failed to load, and "D" at the end.  The driver sends
;;;; SIGUSR2 when a test takes too long, which unwinds just that test.

(in-package :cl-user)

(defvar *ansi-results* (el:getenv "ANSI_RESULTS"))

(defun ansi-event (control &rest arguments)
  (let ((line (apply #'format nil control arguments)))
    (el:|write-region| (el:|concat| (el:|encode-coding-string|
                                     (substitute #\Space #\Newline line) 'el:|utf-8|)
                                    (string #\Newline))
                       nil *ansi-results* t 'el:|silent|)))

(setf (symbol-function 'ansi-guard)
      (el:|byte-compile|
       (car (el:|read-from-string|
             "(lambda (function)
                (let ((debugger (lambda (&rest ignore) (throw 'emcl-ansi-timeout :timeout)))
                      (debug-on-event 'sigusr2))
                  (catch 'emcl-ansi-timeout
                    (condition-case nil (FUNCALL function)
                      (quit :timeout)
                      (error :error)))))"))))

(defmacro ansi-try (form)
  `(ansi-guard (lambda ()
                 (handler-case ,form
                   (error (condition) (list :error (type-of condition)))))))

(defun ansi-words (string)
  (let ((words nil) (start 0))
    (dotimes (i (1+ (length string)) (nreverse words))
      (when (or (= i (length string)) (char= (char string i) #\Space))
        (when (< start i) (push (subseq string start i) words))
        (setq start (1+ i))))))

(defun ansi-load-forms (file)
  "Load FILE form by form so one bad form doesn't discard the rest."
  (let* ((*package* *package*)
         (*readtable* *readtable*)
         (*load-pathname* (merge-pathnames file))
         (*load-truename* (truename *load-pathname*))
         (eof (list nil)))
    (with-open-file (stream *load-pathname*)
      (loop
        (let ((form (ansi-guard (lambda ()
                                  (handler-case (read stream nil eof)
                                    (error () :unreadable))))))
          (when (eq form eof) (return))
          (when (member form '(:unreadable :timeout :error))
            (ansi-event "L ~A unreadable form" file)
            (return))
          (let ((result (ansi-try (progn (eval form) nil))))
            (when result
              (ansi-event "L ~A ~A in ~A" file result
                          (if (consp form)
                              (list (car form) (if (consp (cdr form)) (cadr form)))
                              form)))))))))

(defun ansi-load-chapter (chapter files)
  (let* ((*load-pathname* (merge-pathnames (concatenate 'string chapter "/load.lsp")))
         (*package* (find-package :cl-test))
         (forms nil)
         (eof (list nil)))
    (with-open-file (stream *load-pathname*)
      (do ((form (read stream nil eof) (read stream nil eof)))
          ((eq form eof))
        (if (and (consp form) (eq (car form) 'let))
            (setq forms (append forms (cddr form)))
            (setq forms (append forms (list form))))))
    (let ((*default-pathname-defaults*
            (make-pathname :directory (pathname-directory *load-pathname*))))
      (dolist (form forms)
        (cond
          ((not (eq (car form) 'load))
           (let ((result (ansi-try (progn (eval form) nil))))
             (when result (ansi-event "L ~A ~A in ~A" chapter result form))))
          ((or (null files) (member (cadr form) files :test #'string=))
           (ansi-load-forms (cadr form))))))))

(defun ansi-run (skip)
  (let ((only (ansi-words (or (el:getenv "ANSI_TEST") ""))))
    (dolist (test (rt:pending-tests))
      (cond
        ((plusp skip) (decf skip))
        ((and only (not (member (symbol-name test) only :test #'string-equal))))
        (t
         (ansi-event "T ~A" (symbol-name test))
         (let ((result (ansi-try (rt:do-test test))))
           (cond
             ((eq result :timeout) (format t "~&Test ~A timed out.~%" (symbol-name test)))
             ((or (eq result :error) (consp result))
              (format t "~&Test ~A aborted (~A).~%" (symbol-name test) result)))
           (ansi-event "~A ~A" (if (eq result test) "P" "F") (symbol-name test))))))))

(ansi-load-chapter (el:getenv "ANSI_CHAPTER") (ansi-words (el:getenv "ANSI_FILES")))
;; The suite's own drivers also run the tests in the sandbox, outside LOAD.
(let ((*package* (find-package :cl-test))
      (*default-pathname-defaults* (truename #p"sandbox/"))
      (*load-pathname* nil)
      (*load-truename* nil))
  (ansi-run (values (parse-integer (or (el:getenv "ANSI_SKIP") "0")))))
(ansi-event "D")
