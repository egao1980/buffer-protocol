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

(deftest shared-owner-frees-once
  (let ((freed 0))
    (cffi:with-foreign-object (p :uint8 16)
      (dotimes (i 16) (setf (cffi:mem-aref p :uint8 i) i))
      (let* ((anchor (wrap-foreign p 16 :release (lambda () (incf freed))))
             (a (wrap-foreign p 4 :element-type :u32 :owner anchor :read-only t))
             (b (wrap-foreign (cffi:inc-pointer p 8) 8 :owner anchor)))
        (ok (= 3 (buffer-reference-count anchor)) "anchor + two views")
        (ok (= #x03020100 (buffer-ref a 0)) "u32 view, little-endian")
        (ok (= 9 (buffer-ref b 1)) "u8 view at an offset")
        (release anchor)
        (release a)
        (ok (= 0 freed) "one view left")
        (release b)
        (ok (= 1 freed) "released once, with the last view")
        (ok (= 0 (buffer-reference-count b)))
        (ok (signals (wrap-foreign p 1 :owner b) 'buffer-released-error)
            "no new view of a released owner")
        (ok (signals (wrap-foreign p 1 :owner a :release (lambda ())) 'buffer-error)
            "OWNER and RELEASE are exclusive")))))

(deftest aligned-foreign-buffers
  (dolist (align '(8 64 4096))
    (with-buffer (b (make-buffer 100 :element-type :f64 :kind :foreign :alignment align))
      (ok (zerop (mod (cffi:pointer-address (buffer-pointer b)) align)) (format nil "~d-aligned" align))
      (ok (= 0d0 (buffer-ref b 99)) "zeroed")))
  (with-buffer (b (make-buffer 4 :element-type :i16 :kind :foreign :initial-element -7))
    (ok (equalp #(-7 -7 -7 -7) (buffer-to-vector b))))
  (with-buffer (b (make-buffer 4 :element-type :u8 :kind :foreign :initialize nil :alignment 64))
    (setf (buffer-ref b 3) 200)
    (ok (= 200 (buffer-ref b 3)) "uninitialized, then written")))

(deftest typed-foreign-access
  (dolist (type '(:u8 :i8 :u16 :i16 :u32 :i32 :u64 :i64 :f32 :f64))
    (let ((values (sample type 5)))
      (with-buffer (b (make-buffer 5 :element-type type :kind :foreign))
        (loop for v in values for i from 0 do (setf (buffer-ref b i) v))
        (ok (equalp (coerce values 'vector) (buffer-to-vector b)) (format nil "~a" type))))))

(defun aligned-p (b align)
  (zerop (mod (cffi:pointer-address (buffer-pointer b)) align)))

(deftest aligned-static-buffers
  (if (static-alignment-supported-p 64)
      (dolist (align '(8 64 4096))
        (with-buffer (b (make-buffer 100 :element-type :f64 :kind :static :alignment align))
          (ok (aligned-p b align) (format nil "~d-aligned" align))
          (ok (= 0d0 (aref (buffer-vector b) 99)) "aref-able, zeroed")
          (setf (buffer-ref b 99) 1.5d0)
          (ok (= 1.5d0 (buffer-ref b 99)))))
      (skip "static-vectors takes no alignment here (SBCL on Unix only)")))

(deftest static-default-alignment-unchanged
  (with-buffer (b (make-buffer 10 :kind :static))
    (ok (= 10 (length (buffer-vector b))) "no :alignment, no condition")
    #+sbcl (ok (aligned-p b 16) "static-vectors' default, 16")))

(deftest static-alignment-unsupported
  ;; Off SBCL/Unix any alignment; on it, above static-vectors' 4096 cap.
  (let ((align (if (static-alignment-supported-p 64) 8192 64)))
    (ok (not (static-alignment-supported-p align)))
    (ok (signals (make-buffer 4 :kind :static :alignment align) 'buffer-alignment-unsupported))
    (handler-case (make-buffer 4 :kind :static :alignment align)
      (buffer-alignment-unsupported (c)
        (ok (= align (buffer-alignment-unsupported-alignment c)))
        (ok (eq :static (buffer-alignment-unsupported-kind c)))
        (ok (typep c 'buffer-error))))
    (let ((b (handler-bind ((buffer-alignment-unsupported
                              (lambda (c) (declare (ignore c)) (invoke-restart 'use-default-alignment))))
               (make-buffer 4 :kind :static :alignment align))))
      (unwind-protect (ok (= 4 (buffer-length b)) "USE-DEFAULT-ALIGNMENT allocates anyway")
        (release b)))))

(deftest alignment-must-be-a-power-of-two
  (dolist (kind '(:static :foreign))
    (ok (signals (make-buffer 4 :kind kind :alignment 48) 'type-error) (format nil "~a 48" kind))
    (ok (signals (make-buffer 4 :kind kind :alignment 0) 'type-error) (format nil "~a 0" kind))))
