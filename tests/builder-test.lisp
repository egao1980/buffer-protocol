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

;;; #22: the reason BUFFER-PROTOCOL/OCTETS exists.
(deftest octets-system-loads-no-cffi
  (ok (equal '("trivial-gray-streams")
             (asdf:system-depends-on (asdf:find-system "buffer-protocol/octets")))))

(deftest read-stream-octets-and-limit
  (let ((data (make-array 250003 :element-type '(unsigned-byte 8))))
    (dotimes (i (length data)) (setf (aref data i) (mod (* i 7) 256)))
    (ok (equalp data (read-stream-octets (make-instance 'chunky-stream :data data) :chunk 4096)))
    (ok (signals (read-stream-octets (make-instance 'chunky-stream :data data) :max 100000)
                 'buffer-limit-exceeded))
    (ok (= 0 (length (read-stream-octets (make-instance 'chunky-stream :data (octets))))))))

(deftest read-stream-octets-truncates
  (let ((data (make-array 5000 :element-type '(unsigned-byte 8))))
    (dotimes (i (length data)) (setf (aref data i) (mod (* i 7) 256)))
    (flet ((check (max chunk expected-length expected-cut expected-read)
             (let ((in (make-instance 'chunky-stream :data data)))
               (multiple-value-bind (octets cut)
                   (read-stream-octets in :max max :on-max :truncate :chunk chunk)
                 (ok (and (typep octets '(simple-array (unsigned-byte 8) (*)))
                          (equalp octets (subseq data 0 expected-length))
                          (eq cut expected-cut)
                          (= expected-read (slot-value in 'pos)))
                     (format nil "max ~a, chunk ~a: ~a octets, cut ~a, ~a read"
                             max chunk (length octets) cut (slot-value in 'pos)))))))
      ;; never more than one octet past MAX is taken from the stream
      (check 2500 65536 2500 t 2501)
      (check 2500 100 2500 t 2501)
      (check 2499 100 2499 t 2500)
      (check 0 65536 0 t 1)
      (check 4999 65536 4999 t 5000)
      ;; an exact fit is not cut
      (check 5000 65536 5000 nil 5000)
      (check 5001 65536 5000 nil 5000)
      (check nil 65536 5000 nil 5000)))
  (ok (null (nth-value 1 (read-stream-octets (make-instance 'chunky-stream :data (octets 1 2))
                                             :max 2)))
      "the default mode never reports a cut")
  (ok (signals (read-stream-octets (make-instance 'chunky-stream :data (octets 1)) :on-max :cut)
               'type-error)))

(deftest scoped-octet-streams
  (let ((calls 0)
        (source (make-array 8193 :element-type '(unsigned-byte 8) :initial-element 17)))
    (let ((result (with-output-to-octets (out)
                    (write-sequence source out)
                    (write-byte 255 out)
                    :ignored)))
      (ok (typep result '(simple-array (unsigned-byte 8) (*))))
      (ok (= 8194 (length result)))
      (ok (= 255 (aref result 8193)))
      (ok (equalp source (with-input-from-octets (in (progn (incf calls) result) :end 8193)
                           (read-stream-octets in :chunk 257))))
      (ok (= 1 calls))))
  (let (saved)
    (catch 'exit
      (with-output-to-octets (out)
        (setf saved out)
        (throw 'exit nil)))
    (ok (not (open-stream-p saved)))))

(deftest octet-input-slice
  (let ((source (octets 9 10 11 12 13 14))
        (target (octets 0 0 0 0 0)))
    (with-open-stream (in (make-octet-input-stream source :start 1 :end 5))
      (ok (input-stream-p in))
      (ok (listen in))
      (ok (= 10 (read-byte in)))
      (ok (= 4 (read-sequence target in :start 1)))
      (ok (equalp target #(0 11 12 13 0)))
      (ok (not (listen in)))
      (ok (eq :done (read-byte in nil :done)))
      (ok (signals (read-byte in) 'end-of-file)))
    (with-open-stream (in (make-octet-input-stream source :start 2 :end 2))
      (ok (zerop (read-sequence target in))))
    (ok (signals (make-octet-input-stream source :start 3 :end 2) 'error))
    (ok (signals (make-octet-input-stream source :end 7) 'error))))

(deftest octet-output-drain
  (with-open-stream (out (make-octet-output-stream))
    (ok (output-stream-p out))
    (write-byte 255 out)
    (write-sequence (octets 0 1 2 3) out :start 1 :end 3)
    (let ((first (get-output-stream-octets out)))
      (ok (typep first '(simple-array (unsigned-byte 8) (*))))
      (ok (equalp first #(255 1 2)))
      (ok (zerop (length (get-output-stream-octets out))))
      (write-byte 42 out)
      (ok (equalp #(42) (get-output-stream-octets out)))
      (ok (equalp first #(255 1 2))))))

;; A caller specialises its own generic function on the exported classes.
(defgeneric stream-direction (stream)
  (:method ((stream stream)) :other)
  (:method ((stream buffer-protocol:octet-input-stream)) :input)
  (:method ((stream buffer-protocol:octet-output-stream)) :output))

(deftest octet-stream-classes-dispatch
  (with-open-stream (in (buffer-protocol:make-octet-input-stream (octets 1 2)))
    (ok (eq :input (stream-direction in))))
  (with-open-stream (out (buffer-protocol:make-octet-output-stream))
    (ok (eq :output (stream-direction out))))
  (ok (eq :other (stream-direction (make-broadcast-stream)))))
