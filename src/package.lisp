(defpackage #:buffer-protocol
  (:use #:cl)
  (:nicknames #:stack-buffer)
  (:export
   ;; element types
   #:element-type #:element-size #:element-lisp-type #:element-cffi-type #:element-type-of-vector
   ;; bulk copies
   #:memcpy #:foreign-to-vector #:vector-to-foreign #:copy-foreign
   ;; buffers
   #:buffer #:bufferp #:buffer-kind #:buffer-element-type #:buffer-length #:buffer-offset
   #:buffer-read-only-p #:buffer-released-p #:buffer-byte-length
   #:make-buffer #:wrap-vector #:wrap-foreign
   #:retain #:release #:with-buffer #:buffer-reference-count
   #:buffer-slice #:buffer-ref #:buffer-vector #:buffer-to-vector #:buffer-copy
   #:with-buffer-pointer #:buffer-pointer
   ;; octet builder
   #:octet-builder #:make-octet-builder #:builder-length #:builder-append #:builder-append-foreign
   #:builder-octets #:builder-reset #:read-stream-octets
   ;; octet streams
   #:make-octet-input-stream #:make-octet-output-stream #:get-output-stream-octets
   #:with-input-from-octets #:with-output-to-octets
   #:octet-input-stream
   #:octet-output-stream
   ;; conditions
   #:buffer-error #:buffer-error-buffer #:buffer-released-error #:buffer-read-only-error
   #:buffer-bounds-error #:buffer-bounds-error-index #:buffer-bounds-error-length
   #:buffer-limit-exceeded #:buffer-limit-exceeded-limit #:buffer-limit-exceeded-actual
   #:buffer-alignment-unsupported #:buffer-alignment-unsupported-alignment
   #:buffer-alignment-unsupported-kind #:use-default-alignment #:static-alignment-supported-p
   #:static-vector-element-type-p
   #:buffer-leaked))
