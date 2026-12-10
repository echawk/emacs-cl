(cl:in-package #:common-lisp-user)

(defpackage #:nontrivial-gray-streams
  (:nicknames #:ngray)
  (:use #:common-lisp)
  (:shadow #:stream-element-type)
  (:export #:fundamental-character-output-stream
           #:stream-element-type #:stream-write-char #:stream-write-string
           #:stream-line-column #:stream-advance-to-column
           #:stream-terpri #:stream-fresh-line
           #:stream-finish-output #:stream-force-output #:stream-clear-output))

(in-package #:nontrivial-gray-streams)

(defclass fundamental-character-output-stream (stream standard-object)
  ((open-p :initform t :reader stream-open-p)))

(defgeneric stream-element-type (stream))
(defgeneric stream-write-char (stream character))
(defgeneric stream-write-string (stream string &optional start end))
(defgeneric stream-line-column (stream))
(defgeneric stream-advance-to-column (stream column))
(defgeneric stream-terpri (stream))
(defgeneric stream-fresh-line (stream))
(defgeneric stream-finish-output (stream))
(defgeneric stream-force-output (stream))
(defgeneric stream-clear-output (stream))
(defgeneric stream-close (stream &key abort))

(defmethod stream-element-type ((stream fundamental-character-output-stream))
  'character)

(defmethod stream-element-type (stream)
  (cl:stream-element-type stream))

(defmethod stream-write-char (stream character)
  (cl:write-char character stream))

(defmethod stream-write-char ((stream fundamental-character-output-stream) character)
  (declare (ignore character))
  (error 'stream-error :stream stream))

(defmethod stream-write-string (stream string &optional (start 0) (end (length string)))
  (do ((index start (1+ index)))
      ((>= index end) string)
    (stream-write-char stream (char string index))))

(defmethod stream-line-column (stream)
  (declare (ignore stream))
  nil)

(defmethod stream-advance-to-column (stream column)
  (let ((current (stream-line-column stream)))
    (when current
      (dotimes (index (max 0 (- column current)))
        (stream-write-char stream #\Space))
      t)))

(defmethod stream-terpri (stream)
  (stream-write-char stream #\Newline)
  nil)

(defmethod stream-fresh-line (stream)
  (unless (eql (stream-line-column stream) 0)
    (stream-terpri stream)
    t))

(defmethod stream-finish-output (stream)
  (declare (ignore stream))
  nil)

(defmethod stream-force-output (stream)
  (declare (ignore stream))
  nil)

(defmethod stream-clear-output (stream)
  (declare (ignore stream))
  nil)

(defmethod stream-close ((stream fundamental-character-output-stream) &key abort)
  (when (stream-open-p stream)
    (if abort (stream-clear-output stream) (stream-finish-output stream))
    (setf (slot-value stream 'open-p) nil)
    t))

(setf el:|*gray-output-stream-class*|
      (find-class 'fundamental-character-output-stream))
