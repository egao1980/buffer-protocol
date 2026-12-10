(in-package #:buffer-protocol)

;;; Bulk copies between foreign memory and specialized Lisp vectors.
;;; One memcpy when the Lisp vector really is specialized for the element
;;; type; a per-element loop where this Lisp boxes it (ABCL floats, 64-bit
;;; integers), so the result is the same everywhere.

(defun memcpy (dst src n)
  "Copy N octets from foreign SRC to foreign DST (non-overlapping). Returns DST."
  (when (plusp n)
    (cffi:foreign-funcall "memcpy" :pointer dst :pointer src :size n :pointer))
  dst)

(defun copy-foreign (dst src n) (memcpy dst src n))

(defun %specialized-p (vector type)
  "True when VECTOR is specialized for TYPE and CFFI lends its data for one
   memcpy. ABCL: :U8 only. Its (unsigned-byte 16 / 32) vectors are specialized,
   but cffi-abcl's WITH-POINTER-TO-VECTOR-DATA copies them back through a
   signed view (TYPE-ERROR on values past the signed range)."
  (and (eq (element-type-of-vector vector) type)
       #+abcl (eq type :u8)))

(defun foreign-to-vector (pointer count &key (element-type :u8))
  "A fresh vector of COUNT ELEMENT-TYPE elements read from POINTER."
  (let* ((lisp-type (element-lisp-type element-type))
         (v (make-array count :element-type lisp-type)))
    (when (plusp count)
      (if (%specialized-p v element-type)
          (cffi:with-pointer-to-vector-data (dst v)
            (memcpy dst pointer (* count (element-size element-type))))
          (let ((ctype (element-cffi-type element-type)))
            (dotimes (i count) (setf (aref v i) (cffi:mem-aref pointer ctype i))))))
    v))

(defun vector-to-foreign (vector pointer &key (start 0) end element-type)
  "Write VECTOR[START, END) to POINTER as ELEMENT-TYPE (default: VECTOR's own).
   Returns the number of octets written."
  (let* ((end (or end (length vector)))
         (type (or element-type (element-type-of-vector vector)
                   (error 'type-error :datum vector :expected-type '(vector (unsigned-byte 8)))))
         (n (- end start))
         (size (element-size type)))
    (when (plusp n)
      (if (and (%specialized-p vector type) (typep vector '(simple-array * (*))))
          (cffi:with-pointer-to-vector-data (src vector)
            (memcpy pointer (cffi:inc-pointer src (* start size)) (* n size)))
          (let ((ctype (element-cffi-type type)))
            (loop for i from start below end
                  for j from 0
                  do (setf (cffi:mem-aref pointer ctype j) (aref vector i))))))
    (* n size)))
