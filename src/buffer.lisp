(in-package #:buffer-protocol)

;;; A BUFFER is a typed view: KIND, ELEMENT-TYPE, OFFSET and LENGTH (both in
;;; elements) over one of
;;;   :lisp    a specialized Lisp vector (the GC owns it),
;;;   :static  a static-vectors vector (aref-able, a stable address, freed on release);
;;;            where static-vectors cannot make that element type (ABCL: only
;;;            u8 / u16 / u32), foreign memory with the same stable address and
;;;            release, and no Lisp vector (BUFFER-VECTOR is NIL); where it
;;;            cannot make a 0-length one (ABCL: JNA has no 0-byte Memory), an
;;;            empty Lisp vector plus one foreign byte for the pointer,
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

(defstruct (buffer (:constructor %make-buffer
                                 (&key kind element-type ((:vector storage)) base offset length owner read-only-p)) (:predicate bufferp))
  (kind :lisp :type (member :lisp :static :foreign) :read-only t)
  (element-type :u8 :read-only t)
  (storage nil :read-only t)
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

(defun %power-of-two-p (n)
  (= 1 (logcount n)))

(defun %aligned-alloc (octets alignment)
  "(values aligned-pointer raw-pointer): OCTETS (at least 1) at an ALIGNMENT
   (a power of two) boundary inside one foreign-alloc'd block."
  (let* ((raw (cffi:foreign-alloc :uint8 :count (+ (max octets 1) (1- alignment))))
         (misalign (logand (cffi:pointer-address raw) (1- alignment))))
    (values (if (zerop misalign) raw (cffi:inc-pointer raw (- alignment misalign))) raw)))

(defun %memset (pointer byte n)
  (when (plusp n)
    (cffi:foreign-funcall "memset" :pointer pointer :int byte :size n :pointer)))

(defun static-alignment-supported-p (alignment)
  "True when a :STATIC buffer can start on an ALIGNMENT (a power of two)
   boundary here. static-vectors aligns only on SBCL on Unix (Linux, macOS),
   up to 4096; elsewhere it takes no alignment."
  (declare (ignorable alignment))
  #+(and sbcl unix) (<= alignment 4096)
  #-(and sbcl unix) nil)

(defun %static-alignment (alignment)
  "The alignment to pass to static-vectors for a requested ALIGNMENT, or NIL
   for its default (16 on SBCL). Signals BUFFER-ALIGNMENT-UNSUPPORTED (restart
   USE-DEFAULT-ALIGNMENT) when it cannot be met."
  (cond ((null alignment) nil)
        ((static-alignment-supported-p alignment) (max 16 alignment))
        (t (restart-case (error 'buffer-alignment-unsupported :kind :static :alignment alignment)
             (use-default-alignment ()
               :report "Allocate with static-vectors' default alignment."
               nil)))))

(defun %static-vector (length lisp-type initial-element alignment)
  "A static vector; ALIGNMENT NIL or one %STATIC-ALIGNMENT returned."
  #+(and sbcl unix)
  (if alignment
      (static-vectors:make-static-vector length :element-type lisp-type
                                                :initial-element initial-element :alignment alignment)
      (static-vectors:make-static-vector length :element-type lisp-type :initial-element initial-element))
  #-(and sbcl unix)
  (progn (assert (null alignment))
         (static-vectors:make-static-vector length :element-type lisp-type :initial-element initial-element)))

(defun static-vector-element-type-p (element-type)
  "True when a :STATIC buffer of ELEMENT-TYPE is a static-vectors vector here
   (BUFFER-VECTOR aref-able). Else :STATIC is foreign memory: same stable
   address and release, BUFFER-REF and BUFFER-POINTER work, BUFFER-VECTOR is
   NIL. ABCL's static vectors are nio buffers over JNA memory, which exist for
   (unsigned-byte 8 / 16 / 32) only (buffer-protocol#4)."
  (declare (ignorable element-type))
  #+abcl (member element-type '(:u8 :u16 :u32))
  #-abcl t)

(defun %static-buffer (length element-type lisp-type ie alignment read-only)
  "A :STATIC buffer: a static vector, or foreign memory where static-vectors
   cannot make one. ABCL's static vectors sit on a JNA Memory, which refuses
   size 0 (buffer-protocol#9): a 0-length one is an empty Lisp vector with a
   1-byte foreign allocation as its stable, non-null pointer."
  (flet ((foreign (n vector)
           (multiple-value-bind (p raw) (%foreign-storage n element-type ie t alignment)
             (%make-buffer :kind :static :element-type element-type :length length
                           :vector vector :base p
                           :owner (%owner (lambda () (cffi:foreign-free raw)) "static buffer")
                           :read-only-p read-only))))
    (cond ((not (static-vector-element-type-p element-type)) (foreign length nil))
          #+abcl
          ((zerop length) (foreign 0 (make-array 0 :element-type lisp-type)))
          (t (let ((v (%static-vector length lisp-type ie alignment)))
               (%make-buffer :kind :static :element-type element-type :length length :vector v
                             :owner (%owner (lambda () (static-vectors:free-static-vector v))
                                            "static buffer")
                             :read-only-p read-only))))))

(defun %foreign-storage (length element-type ie initialize alignment)
  "→ pointer to the first element, raw pointer to free: LENGTH ELEMENT-TYPE
   elements of foreign memory, set to IE when INITIALIZE."
  (let ((octets (* (max length 1) (element-size element-type))))
    (multiple-value-bind (p raw) (if alignment
                                     (%aligned-alloc octets alignment)
                                     (let ((p (cffi:foreign-alloc :uint8 :count octets)))
                                       (values p p)))
      (when initialize
        (if (and (realp ie) (zerop ie))
            (%memset p 0 octets)
            (let ((ctype (element-cffi-type element-type)))
              (dotimes (i length) (setf (cffi:mem-aref p ctype i) ie)))))
      (values p raw))))

(defun make-buffer (length &key (element-type :u8) (kind :lisp) initial-element read-only
                            (initialize t) alignment)
  "A fresh buffer of LENGTH ELEMENT-TYPE elements. KIND :LISP (GC), :STATIC
   (static-vectors: aref-able with a stable address) or :FOREIGN (foreign-alloc).
   ALIGNMENT (a power of two, e.g. 64 for Arrow) aligns the first element of a
   :FOREIGN buffer, and of a :STATIC one where STATIC-ALIGNMENT-SUPPORTED-P
   (else BUFFER-ALIGNMENT-UNSUPPORTED, restart USE-DEFAULT-ALIGNMENT); a :LISP
   buffer has no stable address and ignores it. :FOREIGN only: INITIALIZE NIL leaves the memory as allocated (for a
   buffer about to be overwritten by a bulk copy)."
  (check-type length (integer 0))
  (check-type alignment (or null (and (integer 1) (satisfies %power-of-two-p))))
  (let ((ie (or initial-element (%zero element-type)))
        (lisp-type (element-lisp-type element-type)))
    (ecase kind
      (:lisp
       (%make-buffer :kind :lisp :element-type element-type :length length
                     :vector (make-array length :element-type lisp-type :initial-element ie)
                     :owner (%owner nil "lisp buffer") :read-only-p read-only))
      (:static
       (%static-buffer length element-type lisp-type ie (%static-alignment alignment) read-only))
      (:foreign
       (multiple-value-bind (p raw) (%foreign-storage length element-type ie initialize alignment)
         (%make-buffer :kind :foreign :element-type element-type :length length :base p
                       :owner (%owner (lambda () (cffi:foreign-free raw)) "foreign buffer")
                       :read-only-p read-only))))))

(defun wrap-vector (vector &key element-type (start 0) end read-only)
  "A :LISP buffer over VECTOR[START, END) without copying. ELEMENT-TYPE defaults to VECTOR's.
   START and END must lie in VECTOR (BUFFER-BOUNDS-ERROR), and ELEMENT-TYPE must
   have the element size of VECTOR's own type (TYPE-ERROR): the pointer paths
   copy BUFFER-BYTE-LENGTH octets from the vector."
  (check-type vector vector)
  (let* ((own (element-type-of-vector vector))
         (type (or element-type own
                   (error 'type-error :datum vector :expected-type 'specialized-vector)))
         (size (length vector))
         (end (or end size)))
    (check-type start integer)
    (check-type end integer)
    (unless (<= 0 start end size)
      (error 'buffer-bounds-error :buffer nil :length size
                                  :index (if (<= 0 start size) end start)))
    (when (and own (/= (element-size type) (element-size own)))
      (error 'type-error :datum vector :expected-type (list 'vector (element-lisp-type type))))
    (%make-buffer :kind :lisp :element-type type :vector vector :offset start
                  :length (- end start) :owner (%owner nil "wrapped vector") :read-only-p read-only)))

(defun wrap-foreign (pointer length &key (element-type :u8) release read-only
                                         (description "foreign memory") owner)
  "A :FOREIGN buffer over LENGTH elements at POINTER, without copying. RELEASE
   (a function of no arguments) runs when the last reference is released:
   e.g. the producer's free, or an Arrow release callback. With OWNER (another
   buffer, not released) the new header shares OWNER's owner instead and
   retains it: many views of different types and addresses (an imported
   Arrow array's buffers) then free their producer's memory once, with the
   last release. RELEASE and OWNER are exclusive."
  (check-type length (integer 0))
  (when (and owner release)
    (error 'buffer-error :buffer owner))
  (let ((shared (when owner (buffer-owner (retain owner)))))
    (%make-buffer :kind :foreign :element-type element-type :base pointer :length length
                  :owner (or shared (%owner release description)) :read-only-p read-only)))

(defun buffer-reference-count (b)
  "References to B's owner still held (0 once its storage was released)."
  (let ((state (owner-state (buffer-owner b))))
    (if (owner-state-released state) 0 (owner-state-count state))))

;;; Lifetime

(defun %check (b)
  (when (buffer-released-p b)
    (error 'buffer-released-error :buffer b))
  b)

(defun buffer-vector (b)
  "The Lisp vector under B (:LISP and most :STATIC buffers), or NIL. Its
elements from BUFFER-OFFSET on are B's. A released B signals
BUFFER-RELEASED-ERROR: the storage may already be freed."
  (buffer-storage (%check b)))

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
                  :vector (buffer-storage b) :base (buffer-base b)
                  :offset (+ (buffer-offset b) start) :length (- end start)
                  :owner (buffer-owner b) :read-only-p (buffer-read-only-p b))))

;;; Access

(declaim (inline %index))
(defun %index (b i)
  (unless (and (integerp i) (< -1 i (buffer-length b)))
    (error 'buffer-bounds-error :buffer b :index i :length (buffer-length b)))
  (+ (buffer-offset b) i))

(defmacro %foreign-case (type pointer index &optional (value nil value-p))
  "MEM-AREF of POINTER at INDEX with the CFFI type of element TYPE known at
   compile time in each branch (an inline load / store, not a type lookup)."
  `(ecase ,type
     ,@(loop for (key nil ctype) in +element-types+
             collect `(,key ,(if value-p
                                 `(setf (cffi:mem-aref ,pointer ,ctype ,index) ,value)
                                 `(cffi:mem-aref ,pointer ,ctype ,index))))))

(defun buffer-ref (b i)
  (%check b)
  (let ((j (%index b i))
        (v (buffer-storage b)))
    (if v
        (aref v j)
        (%foreign-case (buffer-element-type b) (buffer-base b) j))))

(defun (setf buffer-ref) (value b i)
  (%check b)
  (when (buffer-read-only-p b)
    (error 'buffer-read-only-error :buffer b))
  (let ((j (%index b i))
        (v (buffer-storage b)))
    (if v
        (setf (aref v j) value)
        (%foreign-case (buffer-element-type b) (buffer-base b) j value))))

(defun buffer-to-vector (b)
  "A fresh specialized vector with B's elements (one bulk copy)."
  (%check b)
  (if (null (buffer-storage b))
      (foreign-to-vector (cffi:inc-pointer (buffer-base b)
                                           (* (buffer-offset b) (element-size (buffer-element-type b))))
                         (buffer-length b) :element-type (buffer-element-type b))
      (subseq (buffer-storage b) (buffer-offset b) (+ (buffer-offset b) (buffer-length b)))))

(defun buffer-pointer (b)
  "A stable foreign pointer to B's first element (:STATIC and :FOREIGN only;
   a :LISP buffer has one only inside WITH-BUFFER-POINTER)."
  (%check b)
  (let ((off (* (buffer-offset b) (element-size (buffer-element-type b)))))
    (ecase (buffer-kind b)
      (:foreign (cffi:inc-pointer (buffer-base b) off))
      (:static (cffi:inc-pointer (or (buffer-base b)
                                     (static-vectors:static-vector-pointer (buffer-storage b)))
                                 off))
      (:lisp (error 'buffer-error :buffer b)))))

(defmacro with-buffer-pointer ((var b) &body body)
  "Run BODY with VAR a foreign pointer to B's first element. A :LISP buffer is
   pinned for BODY only: keep BODY short and never block in it (CCL pauses the
   GC while a vector is pinned). Use :STATIC storage across blocking calls."
  (let ((buf (gensym "BUF")) (thunk (gensym "BODY")) (ptr (gensym "PTR")))
    `(let ((,buf (%check ,b)))
       (flet ((,thunk (,var) ,@body))
         (if (eq (buffer-kind ,buf) :lisp)
             #-abcl
             (cffi:with-pointer-to-vector-data (,ptr (buffer-storage ,buf))
               (,thunk (cffi:inc-pointer ,ptr (* (buffer-offset ,buf)
                                                 (element-size (buffer-element-type ,buf))))))
             #+abcl (%call-with-copied-data ,buf #',thunk)
             (,thunk (buffer-pointer ,buf)))))))

#+abcl
(defun %call-with-copied-data (b function)
  "ABCL: call FUNCTION with a pointer to a foreign copy of the :LISP buffer
   B's elements, written back after unless B is read-only. Java arrays have
   no address (cffi-abcl copies too, but u16 / u32 back through a signed view,
   and ABCL boxes the other non-byte types)."
  (let* ((type (buffer-element-type b))
         (vector (buffer-storage b))
         (start (buffer-offset b))
         (n (buffer-length b))
         (p (cffi:foreign-alloc :uint8 :count (max 1 (* n (element-size type))))))
    (unwind-protect
         (progn
           (vector-to-foreign vector p :start start :end (+ start n) :element-type type)
           (multiple-value-prog1 (funcall function p)
             (unless (buffer-read-only-p b)
               (let ((ctype (element-cffi-type type)))
                 (dotimes (i n)
                   (setf (aref vector (+ start i)) (cffi:mem-aref p ctype i)))))))
      (cffi:foreign-free p))))

(defun buffer-copy (b &key (kind :lisp))
  "A fresh, writable buffer of KIND holding a copy of B."
  (let ((new (make-buffer (buffer-length b) :element-type (buffer-element-type b) :kind kind)))
    (with-buffer-pointer (dst new)
      (with-buffer-pointer (src b)
        (memcpy dst src (buffer-byte-length b))))
    new))

