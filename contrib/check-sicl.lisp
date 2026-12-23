(require :asdf)

(let ((checks
        '(("acclimation")
          ("alexandria")
          ("closer-mop")
          ("clostrophilia-environment"
           ;; Classes, generic functions and methods that are instances of
           ;; Clostrophilia's classes, and run by its code.
           "(equal
             '(((:around (:point3 (1 2) 5)) 9 (:three 9) \"ab\" (:integer :number))
               (t nil) :unbound :none)
             (clostrophilia-environment:evaluate
              '(progn
                (defclass point ()
                  ((x :initarg :x :accessor point-x)
                   (y :initform 2 :reader point-y)))
                (defclass point3 (point)
                  ((z :initarg :z :reader point-z))
                  (:default-initargs :x 7))
                (defgeneric area (object)
                  (:method ((n integer)) (* n n))
                  (:method ((p point)) (list (point-x p) (point-y p)))
                  (:method ((p point3)) (list :point3 (call-next-method) (point-z p)))
                  (:method :before ((p point)) (setf (point-x p) 1))
                  (:method :around ((p point3)) (list :around (call-next-method))))
                (defgeneric add (a b)
                  (:method ((a string) (b string)) (concatenate 'string a b)))
                (defgeneric kinds (n) (:method-combination list)
                  (:method list ((n integer)) :integer)
                  (:method list ((n number)) :number))
                (let ((point3 (make-instance 'point3 :z 5)))
                  (list (list (area point3)
                              (area 3)
                              (progn
                                (defmethod area ((n (eql 3)))
                                  (list :three (call-next-method)))
                                (area 3))
                              (add \"a\" \"b\")
                              (kinds 3))
                        (list (typep point3 'point) (typep 3 'point))
                        (handler-case (point-x (make-instance 'point))
                          (unbound-slot () :unbound))
                        (handler-case (add 1 2) (error () :none)))))
              (clostrophilia-environment:make-clos
               (clostrophilia-environment:make-clostrophilia))))")
          ("clostrophilia-package"
           "(member :clostrophilia-method-combination-expander *features*)")
          ("concrete-syntax-tree"
           "(equal '(hello 42) (cst:raw (cst:cst-from-expression '(hello 42))))")
          ("ecclesia" "(ecclesia:proper-list-p '(1 2 3))")
          ("eclector"
           "(and (equal '(hello 42) (eclector.reader:read-from-string \"(hello #x2a)\"))
                 (let ((value (eclector.reader:read-from-string \"#1=(hello . #1#)\")))
                   (eq value (cdr value))))")
          ("extrinsicl/maclina"
           "(let* ((environment (clostrophilia-environment:make-clostrophilia)))
              (clostrophilia-environment:evaluate
               '(defun factorial (n)
                 (if (zerop n) 1 (* n (factorial (1- n)))))
               environment)
              (and (equal '(120 (0 1 4) \"007 five\")
                          (clostrophilia-environment:evaluate
                           '(list (eval '(factorial 5))
                             (loop for i below 3 collect (* i i))
                             (format nil \"~3,'0d ~r\" 7 5))
                           environment))
                   (not (fboundp 'factorial))))")
          ("khazern")
          ("khazern-extrinsic"
           "(equal '(0 1 4) (khazern-extrinsic:loop for i below 3 collect (* i i)))")
          ("nontrivial-gray-streams")
          ("quaviver"
           "(and (= (quaviver:float-bits 'double-float (float-sign -1d0 0d0))
                    #x8000000000000000)
                 (= (quaviver:bits-float 'double-float 1) least-positive-double-float))")
          ("quaviver/schubfach")
          ("trinsic")
          ("trivial-gray-streams"
           "(progn
              (defclass gray-smoke-output
                  (trivial-gray-streams:fundamental-character-output-stream)
                ((target :initarg :target :reader gray-smoke-target)))
              (defmethod trivial-gray-streams:stream-write-char
                  ((stream gray-smoke-output) character)
                (write-char character (gray-smoke-target stream)))
              (defclass gray-smoke-input
                  (trivial-gray-streams:fundamental-character-input-stream)
                ((source :initarg :source :reader gray-smoke-source)))
              (defmethod trivial-gray-streams:stream-read-char ((stream gray-smoke-input))
                (read-char (gray-smoke-source stream) nil :eof))
              (let* ((target (make-string-output-stream))
                     (output (make-instance 'gray-smoke-output :target target))
                     (input (make-instance 'gray-smoke-input
                                           :source (make-string-input-stream \"abc\")))
                     (buffer (make-string 5)))
                (and (= (read-sequence buffer input :start 1) 4)
                     (close input)
                     (eq (write-sequence buffer output :start 2 :end 4) buffer)
                     (close output)
                     (string= (get-output-stream-string target) \"bc\"))))")
          ("trivial-package-locks")
          ("trivial-with-current-source-form")))
      (failures 0))
  (dolist (check checks)
    (destructuring-bind (system &optional probe) check
      (format t "~&Loading ~A~%" system)
      (finish-output)
      (handler-case
          (progn
            (asdf:load-system system)
            (when probe
              (assert (eval (read-from-string probe))))
            (format t "~&PASS ~A~%" system))
        (error (condition)
          (incf failures)
          (format t "~&FAIL ~A (~A)~%" system (type-of condition))))))
  (format t "~&~D of ~D systems passed.~%" (- (length checks) failures) (length checks))
  (finish-output)
  (el:|kill-emacs| (if (zerop failures) 0 1)))
