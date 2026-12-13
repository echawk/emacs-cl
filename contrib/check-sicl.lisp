(require :asdf)

(let ((checks
        '(("acclimation")
          ("alexandria")
          ("closer-mop")
          ("clostrophilia-package"
           "(member :clostrophilia-method-combination-expander *features*)")
          ("concrete-syntax-tree"
           "(equal '(hello 42) (cst:raw (cst:cst-from-expression '(hello 42))))")
          ("ecclesia" "(ecclesia:proper-list-p '(1 2 3))")
          ("eclector"
           "(and (equal '(hello 42) (eclector.reader:read-from-string \"(hello #x2a)\"))
                 (let ((value (eclector.reader:read-from-string \"#1=(hello . #1#)\")))
                   (eq value (cdr value))))")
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
