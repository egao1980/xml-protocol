(defsystem "xml-backend-native"
  :version "0.5.0"
  :description "xml-protocol backend — first-party well-formed XML 1.0 pull + sink"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "xml-protocol" "0.7.0") "serdes-protocol" (:version "encoding-protocol" "0.11.1"))
  :serial t
  :pathname "src/backend-native"
  :components ((:file "package")
               (:file "parser")
               (:file "writer")
               (:file "backend")))
