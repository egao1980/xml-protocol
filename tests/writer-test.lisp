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
