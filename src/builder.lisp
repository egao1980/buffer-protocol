(in-package #:buffer-protocol)

;;; OCTET-BUILDER: an octet accumulator that grows by doubling. Chunks come in
;;; with REPLACE (Lisp) or one MEMCPY (foreign); BUILDER-OCTETS hands back a
;;; simple octet vector of exactly the octets added. Replaces the
;;; adjustable-vector + VECTOR-PUSH-EXTEND-per-byte pattern.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defstruct (octet-builder (:constructor %make-octet-builder (storage)))
  (storage nil :type octets)
  (fill 0 :type fixnum))

(defun make-octet-builder (&optional (capacity 4096))
  (%make-octet-builder (make-array (max capacity 16) :element-type '(unsigned-byte 8))))

(defun builder-length (b) (octet-builder-fill b))

(defun builder-reset (b) (setf (octet-builder-fill b) 0) b)

(defun %ensure (b extra)
  "Room for EXTRA more octets; returns the storage."
  (let* ((storage (octet-builder-storage b))
         (need (+ (octet-builder-fill b) extra)))
    (when (> need (length storage))
      (let ((new (make-array (max need (* 2 (length storage))) :element-type '(unsigned-byte 8))))
        (replace new storage :end2 (octet-builder-fill b))
        (setf (octet-builder-storage b) new
              storage new)))
    storage))

(defun builder-append (b vector &key (start 0) end)
  "Append the octets VECTOR[START, END). Returns B."
  (let* ((end (or end (length vector)))
         (n (- end start))
         (storage (%ensure b n)))
    (replace storage vector :start1 (octet-builder-fill b) :start2 start :end2 end)
    (incf (octet-builder-fill b) n)
    b))

(defun builder-append-foreign (b pointer n)
  "Append N octets read from foreign POINTER (one memcpy). Returns B."
  (when (plusp n)
    (let ((storage (%ensure b n)))
      (cffi:with-pointer-to-vector-data (dst storage)
        (memcpy (cffi:inc-pointer dst (octet-builder-fill b)) pointer n))
      (incf (octet-builder-fill b) n)))
  b)

(defun builder-octets (b)
  "A simple octet vector holding exactly the octets added (a copy unless the
   storage is exactly full)."
  (let ((storage (octet-builder-storage b))
        (fill (octet-builder-fill b)))
    (if (= fill (length storage)) storage (subseq storage 0 fill))))

(defun read-stream-octets (stream &key max (on-max :error) (chunk 65536) (initial-size chunk))
  "The remaining octets of binary STREAM as a simple octet vector, read
   straight into the result's storage, and whether they were cut. What happens
   when there are more than MAX octets is ON-MAX: :ERROR signals
   BUFFER-LIMIT-EXCEEDED (with the count read so far); :TRUNCATE returns the
   first MAX octets and T. :TRUNCATE takes at most one octet past MAX from
   STREAM, to tell a cut from an exact fit; on a pipe or socket it waits for
   that octet or the end."
  (check-type on-max (member :error :truncate))
  (let ((b (make-octet-builder initial-size))
        (stop (and max (eq on-max :truncate) (1+ max))))
    (loop
      (let* ((fill (octet-builder-fill b))
             (count (if stop (min chunk (- stop fill)) chunk))
             (storage (%ensure b count))
             (end (read-sequence storage stream :start fill :end (+ fill count))))
        (when (= end fill) (return))
        (setf (octet-builder-fill b) end)
        (when (and max (> end max))
          (when (eq on-max :error)
            (error 'buffer-limit-exceeded :limit max :actual end))
          (setf (octet-builder-fill b) max)
          (return-from read-stream-octets (values (builder-octets b) t)))))
    (values (builder-octets b) nil)))
