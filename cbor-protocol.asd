(defsystem "cbor-protocol"
  :version "0.2.2"
  :description "CLOS CBOR encode/decode for cl-stack (RFC 8949); same Lisp mapping as json-protocol; implements serdes-protocol :cbor"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.26.1") "serdes-protocol" (:version "binary-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "codec")
               (:file "protocol")
               (:file "serdes"))
  :in-order-to ((test-op (test-op "cbor-protocol/tests"))))

(defsystem "cbor-protocol/tests"
  :depends-on ("cbor-protocol" "serdes-protocol" (:version "encoding-protocol" "0.12.0") "binary-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "codec-test")
               (:file "hardening-test")
               (:file "serdes-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
