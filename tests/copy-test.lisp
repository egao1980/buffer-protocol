(in-package #:buffer-protocol/tests)

(deftest element-types
  (ok (= 8 (element-size :f64)))
  (ok (eq :uint16 (element-cffi-type :u16)))
  (ok (eq :u8 (element-type-of-vector (make-array 3 :element-type '(unsigned-byte 8)))))
  (ok (null (element-type-of-vector (vector 1 2 3))) "SIMPLE-VECTOR has none")
  (ok (signals (element-size :bogus) 'type-error)))

(deftest foreign-round-trip-every-type
  (dolist (type '(:u8 :i8 :u16 :i16 :u32 :i32 :u64 :i64 :f32 :f64))
    (let* ((values (sample type 1000))
           (v (make-array 1000 :element-type (element-lisp-type type) :initial-contents values)))
      (cffi:with-foreign-object (p (element-cffi-type type) 1000)
        ;; :element-type: ABCL boxes some types, so V need not be specialized.
        (ok (= (* 1000 (element-size type)) (vector-to-foreign v p :element-type type))
            (format nil "~a bytes" type))
        (ok (equalp v (foreign-to-vector p 1000 :element-type type)) (format nil "~a round trip" type))
        (ok (equalp (subseq v 10 20)
                    (progn (vector-to-foreign v p :start 10 :end 20 :element-type type)
                           (foreign-to-vector p 10 :element-type type)))
            (format nil "~a start/end" type))))))

(deftest empty-and-memcpy
  (ok (= 0 (length (foreign-to-vector (cffi:null-pointer) 0))))
  (cffi:with-foreign-objects ((a :uint8 4) (b :uint8 4))
    (dotimes (i 4) (setf (cffi:mem-aref a :uint8 i) (* 10 i)))
    (memcpy b a 4)
    (ok (equalp #(0 10 20 30) (foreign-to-vector b 4)))))
