(in-package #:buffer-protocol)

;;; Element types: keyword → Lisp specialized type, CFFI type, size in octets.
;;; Arrow / C names, so a column's buffer and a C array agree byte for byte.

(defparameter +element-types+
  '((:u8  (unsigned-byte 8)  :uint8  1)
    (:i8  (signed-byte 8)    :int8   1)
    (:u16 (unsigned-byte 16) :uint16 2)
    (:i16 (signed-byte 16)   :int16  2)
    (:u32 (unsigned-byte 32) :uint32 4)
    (:i32 (signed-byte 32)   :int32  4)
    (:u64 (unsigned-byte 64) :uint64 8)
    (:i64 (signed-byte 64)   :int64  8)
    (:f32 single-float       :float  4)
    (:f64 double-float       :double 8)))

(deftype element-type () '(member :u8 :i8 :u16 :i16 :u32 :i32 :u64 :i64 :f32 :f64))

(defun %entry (type)
  (or (assoc type +element-types+)
      (error 'type-error :datum type :expected-type 'element-type)))

(defun element-lisp-type (type) (second (%entry type)))
(defun element-cffi-type (type) (third (%entry type)))
(defun element-size (type) (fourth (%entry type)))

(defun element-type-of-vector (vector)
  "The element-type keyword of a specialized VECTOR, or NIL (e.g. a SIMPLE-VECTOR,
   or an element type this Lisp does not specialize: ABCL boxes floats)."
  (let ((et (array-element-type vector)))
    (car (find-if (lambda (e) (and (subtypep et (second e)) (subtypep (second e) et)))
                  +element-types+))))
