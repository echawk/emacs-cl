(cl:in-package #:common-lisp-user)

(defpackage #:nontrivial-gray-streams
  (:nicknames #:ngray)
  (:use #:common-lisp)
  (:shadow #:stream-element-type)
  (:export #:fundamental-stream #:fundamental-input-stream #:fundamental-output-stream
           #:fundamental-character-stream #:fundamental-binary-stream
           #:fundamental-character-input-stream #:fundamental-character-output-stream
           #:fundamental-binary-input-stream #:fundamental-binary-output-stream
           #:stream-element-type #:stream-write-char #:stream-write-string
           #:stream-line-column #:stream-line-length #:stream-start-line-p #:stream-advance-to-column
           #:stream-terpri #:stream-fresh-line
           #:stream-finish-output #:stream-force-output #:stream-clear-output
           #:stream-read-char #:stream-unread-char #:stream-read-char-no-hang
           #:stream-peek-char #:stream-listen #:stream-read-line #:stream-clear-input
           #:stream-read-byte #:stream-write-byte #:stream-read-sequence
           #:stream-write-sequence #:stream-file-position))

(in-package #:nontrivial-gray-streams)

(defclass fundamental-stream (stream standard-object)
  ((open-p :initform t :reader stream-open-p)))

(defclass fundamental-input-stream (fundamental-stream) ())
(defclass fundamental-output-stream (fundamental-stream) ())
(defclass fundamental-character-stream (fundamental-stream) ())
(defclass fundamental-binary-stream (fundamental-stream) ())
(defclass fundamental-character-input-stream
    (fundamental-input-stream fundamental-character-stream) ())
(defclass fundamental-character-output-stream
    (fundamental-output-stream fundamental-character-stream) ())
(defclass fundamental-binary-input-stream
    (fundamental-input-stream fundamental-binary-stream) ())
(defclass fundamental-binary-output-stream
    (fundamental-output-stream fundamental-binary-stream) ())

(defgeneric stream-element-type (stream))
(defgeneric stream-write-char (stream character))
(defgeneric stream-write-string (stream string &optional start end))
(defgeneric stream-line-column (stream))
(defgeneric stream-line-length (stream))
(defgeneric stream-start-line-p (stream))
(defgeneric stream-advance-to-column (stream column))
(defgeneric stream-terpri (stream))
(defgeneric stream-fresh-line (stream))
(defgeneric stream-finish-output (stream))
(defgeneric stream-force-output (stream))
(defgeneric stream-clear-output (stream))
(defgeneric stream-close (stream &key abort))
(defgeneric stream-read-char (stream))
(defgeneric stream-unread-char (stream character))
(defgeneric stream-read-char-no-hang (stream))
(defgeneric stream-peek-char (stream))
(defgeneric stream-listen (stream))
(defgeneric stream-read-line (stream))
(defgeneric stream-clear-input (stream))
(defgeneric stream-read-byte (stream))
(defgeneric stream-write-byte (stream byte))
(defgeneric stream-read-sequence (stream sequence start end))
(defgeneric stream-write-sequence (stream sequence start end))
(defgeneric stream-file-position (stream))
(defgeneric (setf stream-file-position) (position stream))

(defmethod stream-element-type ((stream fundamental-character-stream))
  'character)

(defmethod stream-element-type ((stream fundamental-binary-stream))
  '(unsigned-byte 8))

(defmethod stream-element-type (stream)
  (cl:stream-element-type stream))

(defmethod stream-write-char (stream character)
  (cl:write-char character stream))

(defmethod stream-write-char ((stream fundamental-stream) character)
  (declare (ignore character))
  (error 'stream-error :stream stream))

(defmethod stream-write-string (stream string &optional (start 0) (end (length string)))
  (do ((index start (1+ index)))
      ((>= index end) string)
    (stream-write-char stream (char string index))))

(defmethod stream-line-column (stream)
  (el:|stream-output-column| stream))

(defmethod stream-line-column ((stream fundamental-stream))
  nil)

(defmethod stream-line-length (stream)
  (declare (ignore stream))
  80)

(defmethod stream-start-line-p (stream)
  (eql (stream-line-column stream) 0))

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
  (unless (stream-start-line-p stream)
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

(defmethod stream-close ((stream fundamental-stream) &key abort)
  (when (stream-open-p stream)
    (when (typep stream 'fundamental-output-stream)
      (if abort (stream-clear-output stream) (stream-finish-output stream)))
    (setf (slot-value stream 'open-p) nil)
    t))

(defmethod stream-read-char-no-hang ((stream fundamental-character-input-stream))
  (stream-read-char stream))

(defmethod stream-peek-char ((stream fundamental-character-input-stream))
  (let ((character (stream-read-char stream)))
    (unless (eq character :eof)
      (stream-unread-char stream character))
    character))

(defmethod stream-listen ((stream fundamental-character-input-stream))
  (let ((character (stream-read-char-no-hang stream)))
    (when (characterp character)
      (stream-unread-char stream character)
      t)))

(defmethod stream-read-line ((stream fundamental-character-input-stream))
  (let ((characters nil))
    (loop for character = (stream-read-char stream)
          until (or (eq character :eof) (eql character #\Newline))
          do (push character characters)
          finally (return (values (coerce (nreverse characters) 'string)
                                  (eq character :eof))))))

(defmethod stream-clear-input ((stream fundamental-input-stream))
  (declare (ignore stream))
  nil)

(defmethod stream-read-sequence ((stream fundamental-input-stream) sequence start end)
  (let ((reader (if (typep stream 'fundamental-character-input-stream)
                    #'stream-read-char
                    #'stream-read-byte)))
    (do ((index start (1+ index)))
        ((>= index end) index)
      (let ((item (funcall reader stream)))
        (when (eq item :eof)
          (return index))
        (setf (elt sequence index) item)))))

(defmethod stream-write-sequence ((stream fundamental-output-stream) sequence start end)
  (let ((writer (if (typep stream 'fundamental-character-output-stream)
                    #'stream-write-char
                    #'stream-write-byte)))
    (do ((index start (1+ index)))
        ((>= index end) sequence)
      (funcall writer stream (elt sequence index)))))

(defmethod stream-file-position ((stream fundamental-stream))
  (declare (ignore stream))
  nil)

(defmethod (setf stream-file-position) (position (stream fundamental-stream))
  (declare (ignore position stream))
  nil)

(setf el:|*gray-stream-class*| (find-class 'fundamental-stream)
      el:|*gray-input-stream-class*| (find-class 'fundamental-input-stream)
      el:|*gray-output-stream-class*| (find-class 'fundamental-output-stream))

(pushnew :gray-streams-line-length *features*)
