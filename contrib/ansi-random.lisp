;;;; Random tests of the compiler, for bin/emcl-random-tests.
;;;;
;;;; The ANSI suite has generators of random programs and of arguments of
;;;; random types.  RANDOM_PART is a number: 0 compares what random programs
;;;; do when they are compiled and when they are evaluated, for RANDOM_SECONDS.
;;;; Another number N runs every fourth file of the suite's tests of type
;;;; propagation, from the Nth on, with RANDOM_REPETITIONS for each test.

(load "gclload1.lsp")
(in-package :cl-test)

(defun environment-integer (name)
  (parse-integer (el:getenv name)))

;; The definitions of structures in this file only work if it's compiled.
(load (compile-file "random/random-int-form.lsp"
                    :output-file (format nil "random-int-form-~A.elc"
                                         (el:getenv "RANDOM_PART"))))

(el:random (format nil "~A ~A" (get-universal-time) (el:getenv "RANDOM_PART")))

(defun outcome (function arguments)
  (handler-case
      (mapcar #'(lambda (list) (multiple-value-list (apply function list)))
              arguments)
    (error (condition) (list :error (type-of condition)))))

(defun random-program (variables)
  (let ((*previous-constants* ()))
    (make-form (1+ (random 60))
               :int-form-fn #'make-random-integer-form
               :vars variables
               :var-types (mapcar (constantly '(integer -100 100)) variables)
               :nvars (length variables))))

(defun compare-random-programs (seconds)
  (let ((end (+ (get-universal-time) seconds)) (count 0) (failures 0))
    (loop while (< (get-universal-time) end) do
      (let* ((variables (subseq '(a b c d) 0 (1+ (random 4))))
             (body (ignore-errors (random-program variables)))
             (program `(lambda ,variables ,body))
             (arguments (loop repeat 3
                              collect (loop for nil in variables
                                            collect (- (random 200) 100)))))
        ;; FN-WITH-STATE does something else each time.
        (unless (or (null body) (search "WITH-STATE" (prin1-to-string body)))
          (incf count)
          (let ((evaluated (outcome (eval program) arguments))
                (compiled (outcome (compile nil program) arguments)))
            (unless (equal evaluated compiled)
              (incf failures)
              (format t "~&~S~%with ~S~%evaluated: ~S~%compiled: ~S~2%"
                      program arguments evaluated compiled))))))
    (format t "~&~D random programs, ~D failures~%" count failures)
    failures))

(defun test-type-propagation (part repetitions)
  (load "random/random-type-prop.lsp")
  (setq *default-reps* repetitions)
  (load "random/random-type-prop-tests-structs.lsp")
  (loop for i from part to 19 by 4
        do (load (format nil "random/random-type-prop-tests-~2,'0D.lsp" i)))
  (let* ((tests (rt:pending-tests))
         (failures (count-if-not #'(lambda (test)
                                     (handler-case (rt:do-test test)
                                       (error () nil)))
                                 tests)))
    (format t "~&~D tests of random types, ~D failures~%"
            (length tests) failures)
    failures))

(let ((part (environment-integer "RANDOM_PART")))
  (el:|kill-emacs|
   (if (zerop (if (zerop part)
                  (compare-random-programs (environment-integer "RANDOM_SECONDS"))
                  (test-type-propagation
                   part (environment-integer "RANDOM_REPETITIONS"))))
       0 1)))
