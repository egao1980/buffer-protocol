(defsystem "buffer-protocol"
  :version "0.7.0"
  :description "Typed, sliceable, Lisp / static / foreign-backed buffers and bulk copies for cl-stack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("buffer-protocol/octets" "cffi" (:version "static-vectors" "1.9.3.2")
               "trivial-garbage" "bordeaux-threads")
  :serial t
  :pathname "src"
  :components ((:file "element-types")
               (:file "copy")
               (:file "buffer")
               (:file "builder-foreign"))
  :in-order-to ((test-op (test-op "buffer-protocol/tests"))))

(defsystem "buffer-protocol/octets"
  ;; The part in plain Lisp, for systems that are to load without cffi (#22).
  ;; Same package; its names for buffers and foreign copies come with the system above.
  :version "0.7.0"
  :description "Octet builder, read-stream-octets and in-memory octet streams, without cffi"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("trivial-gray-streams")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "builder")
               (:file "octet-streams"))
  :in-order-to ((test-op (test-op "buffer-protocol/tests"))))

(defsystem "buffer-protocol/tests"
  :depends-on ("buffer-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "trivial-gray-streams")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "copy-test")
               (:file "buffer-test")
               (:file "builder-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
