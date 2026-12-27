(in-package #:buffer-protocol)

(defun builder-append-foreign (b pointer n)
  "Append N octets read from foreign POINTER (one memcpy). Returns B."
  (when (plusp n)
    (let ((storage (%ensure b n)))
      (cffi:with-pointer-to-vector-data (dst storage)
        (memcpy (cffi:inc-pointer dst (octet-builder-fill b)) pointer n))
      (incf (octet-builder-fill b) n)))
  b)
