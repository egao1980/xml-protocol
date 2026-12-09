(defsystem "xml-backend-native"
  :version "0.1.2"
  :description "xml-protocol backend — first-party well-formed XML 1.0 pull + sink"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "xml-protocol" "0.2.0") "serdes-protocol" "babel")
  :serial t
  :pathname "src/backend-native"
  :components ((:file "package")
               (:file "parser")
               (:file "writer")
               (:file "backend")))
