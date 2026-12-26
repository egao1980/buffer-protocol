(in-package #:buffer-protocol)

;; CCL's default Gray stream methods report an open stream even after CLOSE.
(defclass octet-stream ()
  ((open-p :initform t)))

(defmethod open-stream-p ((stream octet-stream))
  (slot-value stream 'open-p))

(defmethod close :after ((stream octet-stream) &key abort)
  (declare (ignore abort))
  (setf (slot-value stream 'open-p) nil))

(defclass octet-input-stream (octet-stream trivial-gray-streams:fundamental-binary-input-stream)
  ((data :initarg :data)
   (pos :initarg :start)
   (limit :initarg :end))
  (:documentation "The stream MAKE-OCTET-INPUT-STREAM returns. Reading it never waits.
Specialize methods on it; make one only with MAKE-OCTET-INPUT-STREAM."))

(defun make-octet-input-stream (octets &key (start 0) end)
  "Read from OCTETS[START, END) without copying. END defaults to the length."
  (check-type octets (vector (unsigned-byte 8)))
  (let* ((size (length octets))
         (end (or end size)))
    (check-type start integer)
    (check-type end integer)
    (unless (<= 0 start end size)
      (error 'buffer-bounds-error :buffer nil :length size
                                  :index (if (<= 0 start size) end start)))
    (make-instance 'octet-input-stream :data octets :start start :end end)))

(defmethod stream-element-type ((stream octet-input-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-listen ((stream octet-input-stream))
  (with-slots (pos limit) stream
    (< pos limit)))

(defmethod trivial-gray-streams:stream-read-byte ((stream octet-input-stream))
  (with-slots (data pos limit) stream
    (if (< pos limit)
        (prog1 (aref data pos) (incf pos))
        :eof)))

(defmethod trivial-gray-streams:stream-read-sequence ((stream octet-input-stream) seq start end &key)
  (with-slots (data pos limit) stream
    (let ((n (min (- limit pos) (- (or end (length seq)) start))))
      (replace seq data :start1 start :end1 (+ start n) :start2 pos :end2 (+ pos n))
      (incf pos n)
      (+ start n))))

(defclass octet-output-stream (octet-stream trivial-gray-streams:fundamental-binary-output-stream)
  ((builder :initform (make-octet-builder)))
  (:documentation "The stream MAKE-OCTET-OUTPUT-STREAM returns.
Specialize methods on it; make one only with MAKE-OCTET-OUTPUT-STREAM."))

(defun make-octet-output-stream ()
  "Collect binary output for GET-OUTPUT-STREAM-OCTETS."
  (make-instance 'octet-output-stream))

(defmethod stream-element-type ((stream octet-output-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-write-byte ((stream octet-output-stream) byte)
  (check-type byte (unsigned-byte 8))
  (with-slots (builder) stream
    (setf (aref (%ensure builder 1) (octet-builder-fill builder)) byte)
    (incf (octet-builder-fill builder))
    byte))

(defmethod trivial-gray-streams:stream-write-sequence ((stream octet-output-stream) seq start end &key)
  (with-slots (builder) stream
    (builder-append builder seq :start start :end end)
    seq))

(defun get-output-stream-octets (stream)
  "Return STREAM's accumulated bytes as a simple octet vector and empty STREAM."
  (check-type stream octet-output-stream)
  (with-slots (builder) stream
    (let ((result (builder-octets builder)))
      ;; A full builder hands its storage to the caller. Only reuse unshared storage.
      (if (eq result (octet-builder-storage builder))
          (setf builder (make-octet-builder))
          (builder-reset builder))
      result)))

(defmacro with-input-from-octets ((stream octets &rest bounds) &body body)
  "Read OCTETS with optional :START and :END. Close STREAM and return BODY's values."
  (let ((input (gensym "INPUT")))
    `(with-open-stream (,input (make-octet-input-stream ,octets ,@bounds))
       (let ((,stream ,input)) ,@body))))

(defmacro with-output-to-octets ((stream) &body body)
  "Collect BODY's binary output to STREAM as a simple octet vector. Always close STREAM."
  (let ((output (gensym "OUTPUT")))
    `(with-open-stream (,output (make-octet-output-stream))
       (let ((,stream ,output)) ,@body)
       (get-output-stream-octets ,output))))
