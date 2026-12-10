(in-package #:buffer-protocol)

(define-condition buffer-error (error)
  ((buffer :initarg :buffer :initform nil :reader buffer-error-buffer))
  (:report (lambda (c s) (format s "Buffer error on ~A" (buffer-error-buffer c)))))

(define-condition buffer-released-error (buffer-error) ()
  (:report (lambda (c s) (format s "~A was released" (buffer-error-buffer c)))))

(define-condition buffer-read-only-error (buffer-error) ()
  (:report (lambda (c s) (format s "~A is read-only" (buffer-error-buffer c)))))

(define-condition buffer-bounds-error (buffer-error)
  ((index :initarg :index :reader buffer-bounds-error-index)
   (length :initarg :length :reader buffer-bounds-error-length))
  (:report (lambda (c s)
             (format s "Index ~S outside [0, ~D) of ~A" (buffer-bounds-error-index c)
                     (buffer-bounds-error-length c) (buffer-error-buffer c)))))

(define-condition buffer-limit-exceeded (buffer-error)
  ((limit :initarg :limit :reader buffer-limit-exceeded-limit)
   (actual :initarg :actual :reader buffer-limit-exceeded-actual))
  (:report (lambda (c s)
             (format s "~D octets exceed the limit of ~D"
                     (buffer-limit-exceeded-actual c) (buffer-limit-exceeded-limit c)))))

(define-condition buffer-alignment-unsupported (buffer-error)
  ((alignment :initarg :alignment :reader buffer-alignment-unsupported-alignment)
   (kind :initarg :kind :reader buffer-alignment-unsupported-kind))
  (:report (lambda (c s)
             (format s "A ~(~S~) buffer cannot be ~D-byte aligned on ~A ~A"
                     (buffer-alignment-unsupported-kind c) (buffer-alignment-unsupported-alignment c)
                     (lisp-implementation-type) (software-type)))))

(define-condition buffer-leaked (warning)
  ((description :initarg :description :reader buffer-leaked-description))
  (:report (lambda (c s)
             (format s "A ~A was garbage-collected without RELEASE; freed by its finalizer"
                     (buffer-leaked-description c)))))
