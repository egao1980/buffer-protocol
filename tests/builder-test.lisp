(in-package #:buffer-protocol/tests)

(defun octets (&rest xs) (make-array (length xs) :element-type '(unsigned-byte 8) :initial-contents xs))

(deftest builder-appends-and-grows
  (let ((b (make-octet-builder 16)))
    (dotimes (i 100) (builder-append b (octets 1 2 3) :start 1))
    (ok (= 200 (builder-length b)))
    (let ((out (builder-octets b)))
      (ok (typep out '(simple-array (unsigned-byte 8) (200))))
      (ok (equalp (octets 2 3 2 3) (subseq out 0 4))))
    (cffi:with-foreign-object (p :uint8 3)
      (dotimes (i 3) (setf (cffi:mem-aref p :uint8 i) (+ 7 i)))
      (builder-append-foreign b p 3))
    (ok (equalp (octets 7 8 9) (subseq (builder-octets b) 200)))
    (builder-reset b)
    (ok (= 0 (length (builder-octets b))))))

(defclass chunky-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((data :initarg :data) (pos :initform 0)))
(defmethod trivial-gray-streams:stream-read-sequence ((s chunky-stream) seq start end &key)
  ;; at most 1000 octets per call, like a socket
  (with-slots (data pos) s
    (let ((n (min (- end start) (- (length data) pos) 1000)))
      (replace seq data :start1 start :end1 (+ start n) :start2 pos)
      (incf pos n)
      (+ start n))))

(deftest read-stream-octets-and-limit
  (let ((data (make-array 250003 :element-type '(unsigned-byte 8))))
    (dotimes (i (length data)) (setf (aref data i) (mod (* i 7) 256)))
    (ok (equalp data (read-stream-octets (make-instance 'chunky-stream :data data) :chunk 4096)))
    (ok (signals (read-stream-octets (make-instance 'chunky-stream :data data) :max 100000)
                 'buffer-limit-exceeded))
    (ok (= 0 (length (read-stream-octets (make-instance 'chunky-stream :data (octets))))))))
