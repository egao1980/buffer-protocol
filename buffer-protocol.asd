(defsystem "buffer-protocol"
  :version "0.2.0"
  :description "Typed, sliceable, Lisp / static / foreign-backed buffers and bulk copies for cl-stack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("cffi" "static-vectors" "trivial-garbage" "bordeaux-threads")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "element-types")
               (:file "copy")
               (:file "buffer")
               (:file "builder"))
  :in-order-to ((test-op (test-op "buffer-protocol/tests"))))

(defsystem "buffer-protocol/tests"
  :depends-on ("buffer-protocol" "rove" "trivial-gray-streams")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "copy-test")
               (:file "buffer-test")
               (:file "builder-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
