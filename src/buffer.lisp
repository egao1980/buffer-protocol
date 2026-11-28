(in-package #:buffer-protocol)

;;; A BUFFER is a typed view: KIND, ELEMENT-TYPE, OFFSET and LENGTH (both in
;;; elements) over one of
;;;   :lisp    a specialized Lisp vector (the GC owns it),
;;;   :static  a static-vectors vector (aref-able, a stable address, freed on release),
;;;   :foreign a foreign pointer (released by its owner's release function).
;;; Each header is one reference to a shared OWNER; BUFFER-SLICE retains it.
;;; The last RELEASE frees the storage. A released header signals
;;; BUFFER-RELEASED-ERROR instead of touching freed memory. A finalizer on the
;;; owner is a backstop only: it warns (BUFFER-LEAKED) and frees.

(defstruct (owner-state (:constructor %make-owner-state (release-fn description)))
  (count 1 :type fixnum)
  (released nil)
  release-fn
  description
  (lock (bt2:make-lock :name "buffer-owner")))

(defstruct (owner (:constructor %make-owner (state)))
  state)

(defstruct (buffer (:constructor %make-buffer) (:predicate bufferp))
  (kind :lisp :type (member :lisp :static :foreign) :read-only t)
  (element-type :u8 :read-only t)
  (vector nil)
  (base nil)
  (offset 0 :type fixnum :read-only t)
  (length 0 :type fixnum :read-only t)
  (owner nil :read-only t)
  (read-only-p nil)
  (header-released nil))

(defmethod print-object ((b buffer) stream)
  (print-unreadable-object (b stream :type t :identity t)
    (format stream "~(~a~) ~(~a~)[~d]~:[~; read-only~]~:[~; released~]"
            (buffer-kind b) (buffer-element-type b) (buffer-length b)
            (buffer-read-only-p b) (buffer-released-p b))))

(defun buffer-released-p (b)
  (or (buffer-header-released b)
      (owner-state-released (owner-state (buffer-owner b)))))

(defun buffer-byte-length (b)
  (* (buffer-length b) (element-size (buffer-element-type b))))

(defun %owner (release-fn description)
  "An owner; with RELEASE-FN, a finalizer backstop that warns and frees."
  (let* ((state (%make-owner-state release-fn description))
         (owner (%make-owner state)))
    (when release-fn
      (tg:finalize owner
                   (lambda ()
                     (unless (owner-state-released state)
                       (setf (owner-state-released state) t)
                       (warn 'buffer-leaked :description (owner-state-description state))
                       (funcall (owner-state-release-fn state))))))
    owner))

;;; Constructors

(defun %zero (type)
  (case type (:f32 0f0) (:f64 0d0) (t 0)))

(defun make-buffer (length &key (element-type :u8) (kind :lisp) initial-element read-only)
  "A fresh buffer of LENGTH ELEMENT-TYPE elements. KIND :LISP (GC), :STATIC
   (static-vectors: aref-able with a stable address) or :FOREIGN (foreign-alloc)."
  (check-type length (integer 0))
  (let ((ie (or initial-element (%zero element-type)))
        (lisp-type (element-lisp-type element-type)))
    (ecase kind
      (:lisp
       (%make-buffer :kind :lisp :element-type element-type :length length
                     :vector (make-array length :element-type lisp-type :initial-element ie)
                     :owner (%owner nil "lisp buffer") :read-only-p read-only))
      (:static
       (let ((v (static-vectors:make-static-vector length :element-type lisp-type :initial-element ie)))
         (%make-buffer :kind :static :element-type element-type :length length :vector v
                       :owner (%owner (lambda () (static-vectors:free-static-vector v)) "static buffer")
                       :read-only-p read-only)))
      (:foreign
       (let ((p (cffi:foreign-alloc (element-cffi-type element-type) :count (max length 1))))
         (dotimes (i length) (setf (cffi:mem-aref p (element-cffi-type element-type) i) ie))
         (%make-buffer :kind :foreign :element-type element-type :length length :base p
                       :owner (%owner (lambda () (cffi:foreign-free p)) "foreign buffer")
                       :read-only-p read-only))))))

(defun wrap-vector (vector &key element-type (start 0) end read-only)
  "A :LISP buffer over VECTOR[START, END) without copying. ELEMENT-TYPE defaults to VECTOR's."
  (let ((type (or element-type (element-type-of-vector vector)
                  (error 'type-error :datum vector :expected-type 'specialized-vector)))
        (end (or end (length vector))))
    (%make-buffer :kind :lisp :element-type type :vector vector :offset start
                  :length (- end start) :owner (%owner nil "wrapped vector") :read-only-p read-only)))

(defun wrap-foreign (pointer length &key (element-type :u8) release read-only (description "foreign memory"))
  "A :FOREIGN buffer over LENGTH elements at POINTER, without copying. RELEASE
   (a function of no arguments) runs when the last reference is released:
   e.g. the producer's free, or an Arrow release callback."
  (%make-buffer :kind :foreign :element-type element-type :base pointer :length length
                :owner (%owner release description) :read-only-p read-only))

;;; Lifetime

(defun %check (b)
  (when (buffer-released-p b)
    (error 'buffer-released-error :buffer b))
  b)

(defun retain (b)
  "Add a reference to B's owner. Returns B."
  (let ((state (owner-state (buffer-owner (%check b)))))
    (bt2:with-lock-held ((owner-state-lock state))
      (incf (owner-state-count state))))
  b)

(defun release (b)
  "Drop this header's reference; the last one frees the storage. Releasing a
   header twice signals BUFFER-RELEASED-ERROR."
  (%check b)
  (setf (buffer-header-released b) t)
  (let* ((owner (buffer-owner b))
         (state (owner-state owner))
         (free nil))
    (bt2:with-lock-held ((owner-state-lock state))
      (when (zerop (decf (owner-state-count state)))
        (setf (owner-state-released state) t
              free (owner-state-release-fn state))))
    (when free
      (tg:cancel-finalization owner)
      (funcall free)))
  (values))

(defmacro with-buffer ((var form) &body body)
  "Bind VAR to the buffer FORM returns; release it when BODY exits."
  `(let ((,var ,form))
     (unwind-protect (progn ,@body)
       (unless (buffer-header-released ,var) (release ,var)))))

(defun buffer-slice (b start &optional end)
  "A view of B's elements [START, END) sharing its storage (no copy). It
   retains B's owner: release it too."
  (%check b)
  (let ((end (or end (buffer-length b))))
    (unless (<= 0 start end (buffer-length b))
      (error 'buffer-bounds-error :buffer b :index (if (< start 0) start end) :length (buffer-length b)))
    (retain b)
    (%make-buffer :kind (buffer-kind b) :element-type (buffer-element-type b)
                  :vector (buffer-vector b) :base (buffer-base b)
                  :offset (+ (buffer-offset b) start) :length (- end start)
                  :owner (buffer-owner b) :read-only-p (buffer-read-only-p b))))

;;; Access

(declaim (inline %index))
(defun %index (b i)
  (unless (and (integerp i) (< -1 i (buffer-length b)))
    (error 'buffer-bounds-error :buffer b :index i :length (buffer-length b)))
  (+ (buffer-offset b) i))

(defun buffer-ref (b i)
  (%check b)
  (let ((j (%index b i)))
    (if (eq (buffer-kind b) :foreign)
        (cffi:mem-aref (buffer-base b) (element-cffi-type (buffer-element-type b)) j)
        (aref (buffer-vector b) j))))

(defun (setf buffer-ref) (value b i)
  (%check b)
  (when (buffer-read-only-p b)
    (error 'buffer-read-only-error :buffer b))
  (let ((j (%index b i)))
    (if (eq (buffer-kind b) :foreign)
        (setf (cffi:mem-aref (buffer-base b) (element-cffi-type (buffer-element-type b)) j) value)
        (setf (aref (buffer-vector b) j) value))))

(defun buffer-to-vector (b)
  "A fresh specialized vector with B's elements (one bulk copy)."
  (%check b)
  (if (eq (buffer-kind b) :foreign)
      (foreign-to-vector (cffi:inc-pointer (buffer-base b)
                                           (* (buffer-offset b) (element-size (buffer-element-type b))))
                         (buffer-length b) :element-type (buffer-element-type b))
      (subseq (buffer-vector b) (buffer-offset b) (+ (buffer-offset b) (buffer-length b)))))

(defun buffer-pointer (b)
  "A stable foreign pointer to B's first element (:STATIC and :FOREIGN only;
   a :LISP buffer has one only inside WITH-BUFFER-POINTER)."
  (%check b)
  (let ((off (* (buffer-offset b) (element-size (buffer-element-type b)))))
    (ecase (buffer-kind b)
      (:foreign (cffi:inc-pointer (buffer-base b) off))
      (:static (cffi:inc-pointer (static-vectors:static-vector-pointer (buffer-vector b)) off))
      (:lisp (error 'buffer-error :buffer b)))))

(defmacro with-buffer-pointer ((var b) &body body)
  "Run BODY with VAR a foreign pointer to B's first element. A :LISP buffer is
   pinned for BODY only: keep BODY short and never block in it (CCL pauses the
   GC while a vector is pinned). Use :STATIC storage across blocking calls."
  (let ((buf (gensym "BUF")) (thunk (gensym "BODY")) (ptr (gensym "PTR")))
    `(let ((,buf (%check ,b)))
       (flet ((,thunk (,var) ,@body))
         (if (eq (buffer-kind ,buf) :lisp)
             (cffi:with-pointer-to-vector-data (,ptr (buffer-vector ,buf))
               (,thunk (cffi:inc-pointer ,ptr (* (buffer-offset ,buf)
                                                 (element-size (buffer-element-type ,buf))))))
             (,thunk (buffer-pointer ,buf)))))))

(defun buffer-copy (b &key (kind :lisp))
  "A fresh, writable buffer of KIND holding a copy of B."
  (let ((new (make-buffer (buffer-length b) :element-type (buffer-element-type b) :kind kind)))
    (with-buffer-pointer (dst new)
      (with-buffer-pointer (src b)
        (memcpy dst src (buffer-byte-length b))))
    new))

