(defsystem "xml-protocol"
  :version "0.8.1"
  :description "CLOS XML Infoset + pull events + writer + XPath 1.0; implements serdes-protocol :xml"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.11.1") "serdes-protocol" (:version "float-features" "1.1.0.1"))
  :properties (:cl-repo (:ci (:with ("xml-backend-native"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "nodes")
               (:file "events")
               (:file "protocol")
               (:file "serdes")
               (:file "sexp")
               (:file "xpath-model")
               (:file "xpath-parser")
               (:file "xpath"))
  :in-order-to ((test-op (test-op "xml-protocol/tests"))))

(defsystem "xml-protocol/tests"
  :depends-on ("xml-protocol" "xml-backend-native" "encoding-protocol" "serdes-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "nodes-test")
               (:file "events-test")
               (:file "writer-test")
               (:file "serdes-test")
               (:file "native-test")
               (:file "xpath-test")
               (:static-file "xpath-parity.sexp")
               (:static-file "encoding-parity.sexp"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
