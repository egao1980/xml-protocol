(in-package #:xml-protocol/tests)

(deftest event-writer-roundtrip
  (xml-backend-native:use-native-backend)
  (let ((xml (with-output-to-string (s)
               (with-event-writer (w s :pretty nil :declaration t)
                 (let ((a (make-xml-element "a" nil)))
                   (write-event w :start-document)
                   (write-event w :start-element a)
                   (write-event w :characters "hi")
                   (write-event w :end-element a)
                   (write-event w :end-document))))))
    (ok (search "<a>" xml))
    (ok (search "hi" xml))
    (ok (search "</a>" xml))
    (let ((doc (decode xml)))
      (ok (string= "hi" (xml-element-text (document-root-element doc)))))))

(deftest write-element-subtree
  (xml-backend-native:use-native-backend)
  (let* ((el (make-xml-element "n" '(("k" . "v")) "x"))
         (xml (with-output-to-string (s)
                (with-event-writer (w s :pretty nil)
                  (write-event w el)))))
    (ok (search "k=\"v\"" xml))
    (ok (search "x" xml))))

(deftest xml-escape-text-and-attr
  (ok (string= "a &amp; b &lt;c&gt; \"d\"" (xml-escape "a & b <c> \"d\"")))
  (ok (string= "x=&quot;1&quot; &amp;" (xml-escape "x=\"1\" &" :attr t)))
  (ok (string= "" (xml-escape ""))))

(deftest xml-escape-whitespace-refs
  (let ((cr (string (code-char 13)))
        (tab (string (code-char 9)))
        (lf (string (code-char 10))))
    (ok (string= "a&#xD;b" (xml-escape (concatenate 'string "a" cr "b"))))
    (ok (string= (concatenate 'string "a" tab lf "b")
                 (xml-escape (concatenate 'string "a" tab lf "b")))
        "TAB / LF stay literal in text")
    (ok (string= "&#x9;&#xA;&#xD;" (xml-escape (concatenate 'string tab lf cr) :attr t)))))

(deftest xml-escape-illegal-chars
  (dolist (code '(0 1 8 #xB #xC #x1F #xFFFE #xFFFF))
    (let ((s (format nil "a~Cb" (code-char code))))
      (ok (signals (xml-escape s) 'xml-illegal-character-error)
          (format nil "U+~4,'0X signals" code))
      (ok (string= "ab" (handler-bind ((xml-illegal-character-error #'continue))
                          (xml-escape s)))
          "continue drops it")
      (ok (string= "a&amp;b" (handler-bind ((xml-illegal-character-error
                                              (lambda (c) (use-value "&" c))))
                               (xml-escape s)))
          "use-value writes an escaped replacement")))
  (let ((c (handler-case (xml-escape (format nil "xy~C" (code-char 1)))
             (xml-illegal-character-error (c) c))))
    (ok (typep c 'xml-encode-error))
    (ok (eql (code-char 1) (xml-illegal-character c)))
    (ok (eql 2 (xml-illegal-character-position c)))))

(deftest writer-whitespace-roundtrip
  (xml-backend-native:use-native-backend)
  (let* ((cr (code-char 13)) (tab (code-char 9)) (lf (code-char 10))
         (text (format nil "l1~C~Cl2~Cend" cr lf cr))
         (attr (format nil "a~Cb~Cc~Cd" tab lf cr))
         (xml (encode (make-xml-element "r" `(("v" . ,attr)) text) :pretty nil))
         (root (document-root-element (decode xml))))
    (ok (string= text (xml-element-text root)) "CR survives in text")
    (ok (string= attr (xml-attr root "v")) "TAB / LF / CR survive in an attribute")))

(deftest writer-illegal-char-signals
  (xml-backend-native:use-native-backend)
  (let ((el (make-xml-element "r" nil (format nil "x~Cy" (code-char 2)))))
    (ok (signals (encode el :pretty nil) 'xml-illegal-character-error))
    (let ((xml (handler-bind ((xml-illegal-character-error
                                (lambda (c) (use-value #\? c))))
                 (encode el :pretty nil))))
      (ok (string= "x?y" (xml-element-text (document-root-element (decode xml))))))))

(defun %hostile-node (kind)
  "A node or document whose KIND part holds markup (xml-protocol#31)."
  (ecase kind
    (:element-name (make-instance 'xml-element :local-name "a><evil/"))
    (:attribute-name (make-instance 'xml-element :local-name "a"
                                                 :attributes (list (make-instance 'xml-attribute
                                                                                  :local-name "x=\"1\" y"
                                                                                  :value "v"))))
    (:comment (make-xml-element "a" nil (make-instance 'xml-comment :data "x--><evil/><!--")))
    (:comment-trailing-dash (make-xml-element "a" nil (make-instance 'xml-comment :data "x-")))
    (:pi-data (make-xml-element "a" nil (make-instance 'xml-pi :target "t" :data "x?><evil/><?t ")))
    (:pi-target (make-xml-element "a" nil (make-instance 'xml-pi :target "t?><evil/" :data "")))
    (:pi-target-xml (make-xml-element "a" nil (make-instance 'xml-pi :target "XmL" :data "")))
    (:doctype-name (make-xml-document
                    :children (list (make-instance 'xml-doctype :name "a [<!ENTITY x 'y'>]")
                                    (make-xml-element "a"))))
    (:doctype-system-id (make-xml-document
                         :children (list (make-instance 'xml-doctype :name "a"
                                                                     :system-id "x\"'><evil/>")
                                         (make-xml-element "a"))))
    (:doctype-public-id (make-xml-document
                         :children (list (make-instance 'xml-doctype :name "a"
                                                                     :public-id "p\"><evil/>"
                                                                     :system-id "s")
                                         (make-xml-element "a"))))
    (:version (make-xml-document :version "1.0\"?><evil/><?x "
                                 :children (list (make-xml-element "a"))))
    (:encoding (make-xml-document :encoding "UTF-8\"?><evil/><?x "
                                  :children (list (make-xml-element "a"))))))

(deftest-parametrize writer-refuses-markup-in-unescaped-parts
    ((kind)
     (:element-name) (:attribute-name) (:comment) (:comment-trailing-dash)
     (:pi-data) (:pi-target) (:pi-target-xml) (:doctype-name)
     (:doctype-system-id) (:doctype-public-id) (:version) (:encoding))
  "xml-protocol#31: names, comments, PIs, DOCTYPE ids and the declaration
   never break out of their construct."
  (xml-backend-native:use-native-backend)
  (ok (signals (encode (%hostile-node kind) :pretty nil) 'xml-encode-error)
      (format nil "~A signals" kind)))

(deftest make-xml-element-checks-names
  "xml-protocol#31"
  (ok (signals (make-xml-element "a><evil/") 'xml-encode-error))
  (ok (signals (make-xml-element "a" '(("x=\"1\" y" . "v"))) 'xml-encode-error))
  (ok (signals (make-xml-element "") 'xml-encode-error))
  (ok (xml-element-p (make-xml-element "p:a-b.c" '(("xmlns:p" . "urn:p") ("_x" . "1"))))))

(deftest xml-name-p-production
  (ok (xml-name-p "a"))
  (ok (xml-name-p "_a:b-c.d9"))
  (ok (xml-name-p (format nil "~Cx~C" (code-char #xE9) (code-char #xB7))))
  (ok (not (xml-name-p "")))
  (ok (not (xml-name-p "9a")))
  (ok (not (xml-name-p "-a")))
  (ok (not (xml-name-p "a b")))
  (ok (not (xml-name-p "a>")))
  (ok (not (xml-name-p (format nil "a~C" (code-char #xD7))))))

(deftest event-writer-checks-names
  "xml-protocol#31: the event writer checks names too."
  (xml-backend-native:use-native-backend)
  (ok (signals (with-output-to-string (s)
                 (with-event-writer (w s :pretty nil)
                   (write-event w :start-element
                                (make-instance 'xml-element :local-name "a><evil/"))))
               'xml-encode-error)))

(deftest cdata-terminator-split
  "xml-protocol#31: ]]> in CDATA data is split over two sections."
  (xml-backend-native:use-native-backend)
  (let* ((data "x]]><evil/><![CDATA[")
         (out (encode (make-xml-element "a" nil (make-instance 'xml-cdata :data data))
                      :pretty nil))
         (root (document-root-element (decode out))))
    (ok (string= data (xml-element-text root)))
    (ok (notany #'xml-element-p (xml-element-children root)))))

(deftest doctype-system-id-quotes
  "xml-protocol#31: a system id with a double quote is written in single quotes."
  (xml-backend-native:use-native-backend)
  (let* ((doc (make-xml-document
               :children (list (make-instance 'xml-doctype :name "a" :system-id "x\"y")
                               (make-xml-element "a"))))
         (back (handler-bind ((xml-entity-error #'continue))
                 (decode (encode doc :pretty nil)))))
    (ok (string= "x\"y" (xml-doctype-system-id (first (xml-document-children back)))))
    (ok (string= "a" (xml-local-name (document-root-element back))))))

(deftest make-xml-doctype-writes
  (flet ((text (&rest arguments)
           (encode (make-xml-document :children (list (apply #'make-xml-doctype arguments)
                                                      (make-xml-element "r"))))))
    (ok (search "<!DOCTYPE score-partwise PUBLIC \"-//Recordare//DTD MusicXML 4.0 Partwise//EN\" \"http://www.musicxml.org/dtds/partwise.dtd\">"
                (text "score-partwise" :public-id "-//Recordare//DTD MusicXML 4.0 Partwise//EN"
                                       :system-id "http://www.musicxml.org/dtds/partwise.dtd")))
    (ok (search "<!DOCTYPE r SYSTEM \"r.dtd\">" (text "r" :system-id "r.dtd")))
    (ok (search "<!DOCTYPE html>" (text "html")))))

(deftest-parametrize make-xml-doctype-refuses
    ((name public-id system-id) :rows `(("a [<!ENTITY x 'y'>]" nil nil)
                                        ("" nil nil)
                                        ("a" "p\"><evil/>" "s")
                                        ("a" "p" nil)
                                        ("a" nil "x\"'><evil/>")
                                        ("a" nil ,(format nil "s~C" (code-char 1))))
     :ids '("markup in the name" "empty name" "public id" "public id alone" "both quotes" "control character"))
  (ok (signals (make-xml-doctype name :public-id public-id :system-id system-id) 'xml-encode-error))
  (ok (signals (encode (make-xml-document
                        :children (list (make-instance 'xml-doctype :name name :public-id public-id
                                                                    :system-id system-id)
                                        (make-xml-element "a"))))
               'xml-encode-error)
      "the writer refuses the same of a node from make-instance"))

(deftest-parametrize parser-checks-declaration
    ((xml)
     ("<?xml version='1.0\"?><evil><!-- '?><a/><!-- -->")
     ("<?xml version='2.0'?><a/>")
     ("<?xml version='1.0' encoding='UTF 8'?><a/>")
     ("<?xml version='1.0' standalone='maybe'?><a/>"))
  "xml-protocol#31: the XML declaration's version, encoding and standalone
   are checked."
  (xml-backend-native:use-native-backend)
  (ok (signals (decode xml) 'xml-well-formed-error)))

(deftest-parametrize default-encode-keeps-text
    ((xml text)
     ("<a>x<b/>y</a>" "xy")
     ("<a> <b/> </a>" "  ")
     ("<a>x<![CDATA[<y>]]><b>z</b></a>" "x<y>"))
  "xml-protocol#34: decode / encode with the default arguments keeps the
   text of mixed content, and round trips are stable."
  (xml-backend-native:use-native-backend)
  (let* ((out1 (encode (decode xml)))
         (out2 (encode (decode out1)))
         (out3 (encode (decode out2))))
    (ok (string= text (xml-element-text (document-root-element (decode out1)))))
    (ok (string= out1 out3) "stable over round trips")
    (ok (string= text (xml-element-text
                       (document-root-element
                        (decode (encode (decode xml) :pretty t)))))
        "pretty leaves mixed content alone")
    (ok (string= (encode (decode xml) :pretty t)
                 (encode (decode (encode (decode xml) :pretty t)) :pretty t))
        "pretty is stable over round trips")))

(deftest pretty-indents-element-only-content
  "xml-protocol#34: pretty still indents elements that hold only elements."
  (xml-backend-native:use-native-backend)
  (ok (string= (format nil "<a>~%  <b>~%    <c/>~%  </b>~%  <d>t</d>~%</a>~%")
               (encode (decode "<a><b><c/></b><d>t</d></a>") :pretty t :declaration nil))))

(deftest event-writer-pretty-keeps-text
  "xml-protocol#34: the pretty event writer adds no whitespace around text."
  (xml-backend-native:use-native-backend)
  (let* ((a (make-xml-element "a"))
         (b (make-xml-element "b"))
         (xml (with-output-to-string (s)
                (with-event-writer (w s :pretty t)
                  (write-event w :start-document)
                  (write-event w :start-element a)
                  (write-event w :characters "x")
                  (write-event w :start-element b)
                  (write-event w :end-element b)
                  (write-event w :characters "y")
                  (write-event w :end-element a)
                  (write-event w :end-document)))))
    (ok (string= "xy" (xml-element-text (document-root-element (decode xml)))))))

(defun %latin-1 (string)
  (coerce (map 'vector #'char-code string) '(vector (unsigned-byte 8))))

(deftest encode-to-octets-keeps-text-of-other-encodings
  "xml-protocol#36: a document read from non-UTF-8 octets comes back with
   the same text."
  (xml-backend-native:use-native-backend)
  (let ((latin (decode-octets (%latin-1 "<?xml version='1.0' encoding='ISO-8859-1'?><a>é</a>")))
        (utf-16 (decode-octets
                 (coerce (list* #xFF #xFE
                                (loop for c across "<?xml version='1.0' encoding='UTF-16'?><a>é€</a>"
                                      collect (ldb (byte 8 0) (char-code c))
                                      collect (ldb (byte 8 8) (char-code c))))
                         '(vector (unsigned-byte 8))))))
    (ok (string= "é" (xml-element-text
                      (document-root-element (decode-octets (encode-to-octets latin))))))
    (ok (string= "é€" (xml-element-text
                       (document-root-element (decode-octets (encode-to-octets utf-16))))))
    (ok (string= "ISO-8859-1" (xml-document-encoding latin)) "the document is not changed")))
