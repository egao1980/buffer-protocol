(defsystem "buffer-protocol"
  :version "0.6.1"
  :description "Typed, sliceable, Lisp / static / foreign-backed buffers and bulk copies for cl-stack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("cffi" (:version "static-vectors" "1.9.3.2") "trivial-garbage" "bordeaux-threads" "trivial-gray-streams")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "element-types")
               (:file "copy")
               (:file "buffer")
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
