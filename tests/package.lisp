(defpackage #:buffer-protocol/tests
  (:use #:cl #:rove #:buffer-protocol))
(in-package #:buffer-protocol/tests)

(defun sample (type n)
  "N distinct values representable as TYPE."
  (loop for i below n
        collect (ecase type
                  ((:u8 :u16 :u32 :u64) (mod (* i 37) 200))
                  ((:i8 :i16 :i32 :i64) (- (mod (* i 37) 200) 100))
                  (:f32 (* i 1.5f0))
                  (:f64 (* i -2.25d0)))))
