(in-package #:buffer-protocol/tests)

(deftest kinds-ref-and-setf
  (dolist (kind '(:lisp :static :foreign))
    (with-buffer (b (make-buffer 8 :element-type :f64 :kind kind))
      (ok (eq kind (buffer-kind b)))
      (ok (= 64 (buffer-byte-length b)))
      (ok (= 0d0 (buffer-ref b 7)) (format nil "~a zeroed" kind))
      (setf (buffer-ref b 3) 2.5d0)
      (ok (= 2.5d0 (buffer-ref b 3)))
      (ok (equalp #(0d0 0d0 0d0 2.5d0 0d0 0d0 0d0 0d0) (buffer-to-vector b)) (format nil "~a to-vector" kind)))))

(deftest slices-share-storage
  (dolist (kind '(:lisp :static :foreign))
    (with-buffer (b (make-buffer 10 :element-type :i32 :kind kind))
      (dotimes (i 10) (setf (buffer-ref b i) i))
      (with-buffer (s (buffer-slice b 2 6))
        (ok (= 4 (buffer-length s)))
        (ok (equalp #(2 3 4 5) (buffer-to-vector s)) (format nil "~a slice" kind))
        (setf (buffer-ref s 0) 99)
        (ok (= 99 (buffer-ref b 2)) "writes through")
        (with-buffer (ss (buffer-slice s 1 3))
          (ok (equalp #(3 4) (buffer-to-vector ss)) "slice of a slice"))))))

(deftest refcount-frees-once
  (let ((freed 0))
    (cffi:with-foreign-object (p :uint8 4)
      (dotimes (i 4) (setf (cffi:mem-aref p :uint8 i) (+ 40 i)))
      (let* ((b (wrap-foreign p 4 :release (lambda () (incf freed))))
             (s (buffer-slice b 1)))
        (release b)
        (ok (= 0 freed) "the slice keeps the owner alive")
        (ok (signals (buffer-ref b 0) 'buffer-released-error) "the released header refuses access")
        (ok (= 41 (buffer-ref s 0)) "the slice still works")
        (release s)
        (ok (= 1 freed) "freed with the last reference")
        (ok (signals (buffer-ref s 0) 'buffer-released-error))
        (ok (signals (release s) 'buffer-released-error) "double release")))))

(deftest with-buffer-releases-on-unwind
  (let ((freed nil))
    (cffi:with-foreign-object (p :uint8 1)
      (ignore-errors
        (with-buffer (b (wrap-foreign p 1 :release (lambda () (setf freed t))))
          (buffer-length b)
          (error "boom")))
      (ok freed))))

(deftest read-only-and-bounds
  (with-buffer (b (wrap-vector (make-array 4 :element-type '(unsigned-byte 8)) :read-only t))
    (ok (signals (setf (buffer-ref b 0) 1) 'buffer-read-only-error))
    (ok (signals (buffer-ref b 4) 'buffer-bounds-error))
    (ok (signals (buffer-ref b -1) 'buffer-bounds-error))
    (ok (signals (buffer-slice b 2 5) 'buffer-bounds-error))))

(deftest wrap-vector-no-copy
  (let ((v (make-array 6 :element-type '(unsigned-byte 16) :initial-contents '(1 2 3 4 5 6))))
    (with-buffer (b (wrap-vector v :start 2 :end 5))
      (ok (eq :u16 (buffer-element-type b)))
      (setf (buffer-ref b 0) 300)
      (ok (= 300 (aref v 2)) "same storage")
      (ok (equalp #(300 4 5) (buffer-to-vector b))))))

(deftest pointers-and-copies
  (with-buffer (lisp (make-buffer 4 :element-type :u32))
    (ok (signals (buffer-pointer lisp) 'buffer-error) "a :lisp buffer has no stable pointer")
    (dotimes (i 4) (setf (buffer-ref lisp i) (* 1000 i)))
    (with-buffer (st (buffer-copy lisp :kind :static))
      (ok (equalp #(0 1000 2000 3000) (buffer-to-vector st)))
      (ok (cffi:pointerp (buffer-pointer st)))
      (with-buffer (fo (buffer-copy (buffer-slice st 1 3) :kind :foreign))
        (ok (equalp #(1000 2000) (buffer-to-vector fo)) "copy of a slice"))
      ;; a pinned :lisp pointer, written by memcpy
      (with-buffer-pointer (dst lisp)
        (memcpy dst (buffer-pointer st) 4))
      (ok (= 0 (buffer-ref lisp 0))))))
