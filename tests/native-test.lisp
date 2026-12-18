(in-package #:xml-protocol/tests)

(deftest-parametrize roundtrip
    ((xml)
     ("<root/>")
     ("<root><n a=\"1\">hi</n></root>")
     ("<root xmlns=\"urn:x\"><n>z</n></root>")
     ("<p:r xmlns:p=\"urn:p\"><p:n/></p:r>")
     ("<root><!--c--><n/></root>")
     ("<root><?pi data?><n/></root>")
     ("<root><![CDATA[a<b>]]></root>")
     ("<root>&amp;&lt;&gt;</root>"))
  (xml-backend-native:use-native-backend)
  (let* ((doc (decode xml))
         (out (encode doc :pretty nil))
         (doc2 (decode out)))
    (ok (string= (xml-local-name (document-root-element doc))
                 (xml-local-name (document-root-element doc2))))))

(deftest namespaces
  (xml-backend-native:use-native-backend)
  (let* ((doc (decode "<p:r xmlns:p=\"urn:p\" xmlns:q=\"urn:q\" q:a=\"1\"><p:n/></p:r>"))
         (root (document-root-element doc)))
    (ok (string= "r" (xml-local-name root)))
    (ok (string= "urn:p" (xml-element-namespace-uri root)))
    (ok (and (null (xml-attr root "a"))
             (string= "1" (xml-attr root "q:a"))
             (string= "1" (xml-attr-ns root "urn:q" "a"))))
    (ok (string= "urn:q" (xml-attribute-namespace-uri
                          (find "a" (xml-element-attributes root)
                                :key #'xml-attribute-local-name
                                :test #'string=))))))

(deftest comments-and-pi-kept
  (xml-backend-native:use-native-backend)
  (let* ((doc (decode "<!--hi--><?p x?><root/>"))
         (kids (xml-document-children doc)))
    (ok (xml-comment-p (first kids)))
    (ok (string= "hi" (xml-comment-data (first kids))))
    (ok (xml-pi-p (second kids)))
    (ok (xml-element-p (third kids)))))

(deftest xsi-nil-opaque
  (xml-backend-native:use-native-backend)
  (let* ((doc (decode "<n xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\" xsi:nil=\"true\"/>"))
         (el (document-root-element doc)))
    (ok (null (xml-attr el "nil")) "unprefixed name does not match xsi:nil")
    (ok (string= "true" (xml-attr el "xsi:nil")))
    (ok (string= "true" (xml-attr-ns el "http://www.w3.org/2001/XMLSchema-instance" "nil")))))

(deftest mismatched-tags
  (xml-backend-native:use-native-backend)
  (ok (signals (decode "<a></b>") 'xml-well-formed-error)))

(deftest selective-external-subset-handler
  (xml-backend-native:use-native-backend)
  (dolist (input '("<!DOCTYPE r SYSTEM 'r.dtd'><r>&bad;</r>"
                   "<!DOCTYPE r [<!ENTITY foo SYSTEM 'x.txt'>]><r/>"))
    (ok (signals (handler-bind ((xml-external-dtd-refused #'continue))
                   (decode input))
                 'xml-entity-error)
        input)))

(deftest unknown-entity
  (xml-backend-native:use-native-backend)
  (ok (signals (decode "<a>&foo;</a>") 'xml-entity-error)))

(deftest character-references
  "xml-protocol#4: a character reference that is not an XML 1.0 Char
   (past #x10FFFF, a bignum, &#0;, a surrogate, #xFFFE) or has a bad digit
   signals XML-WELL-FORMED-ERROR, as lxml raises XMLSyntaxError; it used to
   be a TYPE-ERROR from CODE-CHAR."
  (xml-backend-native:use-native-backend)
  ;; ABCL (char-code-limit #x10000): #x10FFFF is the surrogate pair.
  (ok (string= (format nil "a~c~a~cb" (code-char #xE9)
                       (if (< #x10FFFF char-code-limit)
                           (string (code-char #x10FFFF))
                           (coerce (list (code-char #xDBFF) (code-char #xDFFF)) 'string))
                       #\Tab)
               (apply #'concatenate 'string
                      (mapcar #'xml-text-data
                              (remove-if-not #'xml-text-p
                                             (xml-element-children
                                              (document-root-element
                                               (decode "<r>a&#xE9;&#x10FFFF;&#9;b</r>")))))))
      "legal references, hex and decimal")
  (ok (string= "A" (xml-attr (document-root-element (decode "<r v=\"&#x0041;\"/>")) "v"))
      "in an attribute, leading zeros")
  (dolist (text '("<r>&#x110000;</r>" "<r>&#99999999999999999999;</r>" "<r>&#0;</r>"
                  "<r>&#xD800;</r>" "<r>&#xFFFE;</r>" "<r>&#1;</r>" "<r>&#;</r>"
                  "<r>&#x;</r>" "<r>&#12a;</r>" "<r>&#-5;</r>" "<r>&#x+1F;</r>"
                  "<r>&#65</r>" "<r v=\"&#x110000;\"/>"))
    (ok (signals (decode text) 'xml-well-formed-error) text)))

(deftest damaged-documents-signal-xml-error
  "Any damage to a well-formed document signals an XML-ERROR or parses:
   never another condition. 3000 documents, each with up to 4 characters
   replaced by XML punctuation, digits or a non-ASCII character (fixed
   seed)."
  (xml-backend-native:use-native-backend)
  (let* ((base (concatenate 'string
                            "<?xml version=\"1.0\"?><!--c--><w:d xmlns:w=\"urn:w\" a='1'>"
                            "<w:p q=\"&amp;&#x41;\"><w:t>x &lt; y &#233;</w:t><![CDATA[<z>]]>"
                            "</w:p><?pi d?><e/></w:d>"))
         (alphabet "<>&#;x0129aAF\"'=/?!-[]: ")
         (seed 42)
         (other '()))
    (flet ((random* (n)
             ;; A fixed LCG, so every Lisp damages the same way.
             (setf seed (mod (+ (* seed 1103515245) 12345) #x80000000))
             (mod (ash seed -8) n)))
      (dotimes (n 3000)
        (let ((text (copy-seq base)))
          (dotimes (k (1+ (random* 4)))
            (setf (char text (random* (length text)))
                  (if (zerop (random* 10))
                      (code-char (+ #x80 (random* #x3000)))
                      (char alphabet (random* (length alphabet))))))
          (handler-case (decode text)
            (xml-error () nil)
            (error (e) (push (list text (type-of e)) other))))))
    (ok (null other) (format nil "~d not XML-ERROR, first: ~s" (length other) (first other)))))

(deftest external-dtd
  (xml-backend-native:use-native-backend)
  (ok (signals (decode "<!DOCTYPE r SYSTEM \"x.dtd\"><r/>") 'xml-entity-error)))

(deftest external-subset-refusal
  (xml-backend-native:use-native-backend)
  (ok (signals (decode "<!DOCTYPE r SYSTEM 'r.dtd'><r/>")
               'xml-external-dtd-refused))
  (let* ((doc (handler-bind ((xml-external-dtd-refused #'continue))
                (decode "<!DOCTYPE r PUBLIC 'pub' 'r.dtd'><r/>")))
         (dtd (find-if #'xml-doctype-p (xml-document-children doc))))
    (ok (document-root-element doc))
    (ok (equal "pub" (xml-doctype-public-id dtd)))
    (ok (equal "r.dtd" (xml-doctype-system-id dtd)))))

(deftest depth-limit
  (xml-backend-native:use-native-backend)
  (let ((parser (serdes-protocol:make-event-parser "<a><b/></a>" :format :xml :max-depth 1)))
    (ok (signals (loop (unless (serdes-protocol:parse-next-event parser) (return)))
                 'xml-limit-error))))

(deftest string-limit
  (xml-backend-native:use-native-backend)
  (let ((parser (serdes-protocol:make-event-parser "<a>abcd</a>" :format :xml
                                                               :max-string-length 2)))
    (ok (signals (loop (unless (serdes-protocol:parse-next-event parser) (return)))
                 'xml-limit-error))))

(defun %big (n &optional (unit "a"))
  (with-output-to-string (s)
    (dotimes (i n) (write-string unit s))))

(defun %seconds (thunk)
  (let ((start (get-internal-real-time)))
    (values (funcall thunk)
            (/ (- (get-internal-real-time) start)
               internal-time-units-per-second))))

(deftest-parametrize long-strings-read-in-linear-time
    ((kind xml data)
     (:text (format nil "<r>~A</r>" (%big 262144)) (%big 262144))
      (:attribute (format nil "<r d=\"~A\"/>" (%big 262144)) (%big 262144))
      (:entities (format nil "<r>~A</r>" (%big 65536 "&amp;")) (%big 65536 "&"))
      (:attribute-entities (format nil "<r d='~A'/>" (%big 65536 "&lt;")) (%big 65536 "<"))
      (:comment (format nil "<r><!--~A--></r>" (%big 262144)) (%big 262144))
      (:cdata (format nil "<r><![CDATA[~A]]></r>" (%big 262144)) (%big 262144))
      (:pi (format nil "<r><?p ~A?></r>" (%big 262144)) (%big 262144))
      (:name (format nil "<~A/>" (%big 262144)) (%big 262144)))
  "xml-protocol#3: a 256 KB string decodes in well under a second; the
quadratic reader took tens of seconds."
  (xml-backend-native:use-native-backend)
  (multiple-value-bind (doc seconds) (%seconds (lambda () (decode xml)))
    (let* ((root (document-root-element doc))
           (kid (first (xml-element-children root))))
      (ok (< seconds 5) (format nil "~A took ~,2F s" kind seconds))
      (ok (string= data
                   (ecase kind
                     ((:text :entities) (xml-text-data kid))
                     ((:attribute :attribute-entities) (xml-attr root "d"))
                     (:comment (xml-comment-data kid))
                     (:cdata (xml-cdata-data kid))
                     (:pi (xml-pi-data kid))
                     (:name (xml-local-name root))))))))

(deftest-parametrize string-limit-boundary
    ((xml limit ok-p)
     ("<a>abcd</a>" 4 t)
      ("<a>abcde</a>" 4 nil)
      ("<a x='abcd'/>" 4 t)
      ("<a x='abcde'/>" 4 nil)
      ("<a>ab&amp;c</a>" 4 t)
      ("<a>ab&amp;cd</a>" 4 nil)
      ("<a x='&lt;bcd'/>" 4 t)
      ("<a x='&lt;bcde'/>" 4 nil)
      ("<a><!--abcd--></a>" 4 t)
      ("<a><!--abcde--></a>" 4 nil)
      ("<abcd/>" 4 t)
      ("<abcde/>" 4 nil))
  (xml-backend-native:use-native-backend)
  (let ((parser (serdes-protocol:make-event-parser xml :format :xml
                                                       :max-string-length limit)))
    (flet ((drain () (loop (unless (serdes-protocol:parse-next-event parser) (return)))))
      (if ok-p
          (ok (null (drain)) xml)
          (ok (signals (drain) 'xml-limit-error) xml)))))

(defun %nested (depth)
  (with-output-to-string (s)
    (dotimes (i depth) (write-string "<g>" s))
    (dotimes (i depth) (write-string "</g>" s))))

(deftest-parametrize default-depth-limit
    ((depth ok-p)
     (512 t)
     (513 nil)
     (200000 nil))
  ;; xml-protocol#5: deep nesting signals xml-limit-error, never a
  ;; storage-condition from control-stack exhaustion.
  (xml-backend-native:use-native-backend)
  (ok (= 512 *default-max-depth*))
  (let ((xml (%nested depth)))
    (if ok-p
        (ok (xml-element-p (document-root-element (decode xml))))
        (ok (signals (decode xml) 'xml-limit-error)))))

(deftest decode-limit-keys
  (xml-backend-native:use-native-backend)
  (ok (signals (decode (%nested 4) :max-depth 3) 'xml-limit-error))
  (ok (decode (%nested 3) :max-depth 3))
  (ok (decode (%nested 600) :max-depth 600))
  (ok (signals (decode "<a>abcde</a>" :max-string-length 4) 'xml-limit-error))
  (ok (signals (decode-octets (encoding-protocol:encode-to-octets (%nested 4)) :max-depth 3)
               'xml-limit-error))
  (let ((*default-max-depth* 3))
    (ok (signals (decode (%nested 4)) 'xml-limit-error))
    (ok (signals (loop with p = (serdes-protocol:make-event-parser (%nested 4) :format :xml)
                       while (serdes-protocol:parse-next-event p))
                 'xml-limit-error)))
  (let ((*default-max-depth* nil))
    (ok (decode (%nested 1000)))))

(defun %octets (&rest parts)
  "Concatenate PARTS (strings as UTF-8, octet lists as is) into an octet vector."
  (coerce (loop for p in parts
                append (if (stringp p)
                           (coerce (encoding-protocol:encode-to-octets p) 'list)
                           p))
          '(vector (unsigned-byte 8))))

(deftest-parametrize invalid-utf-8-is-xml-parse-error
    ((octets offset line)
     ;; xml-protocol#7: bad UTF-8 signals xml-encoding-error (< xml-parse-error)
     ;; with the octet offset, never the decoder's own condition.
     ((%octets "<a>" '(#xFF) "</a>") 3 1)
     ((%octets "<a>" '(#xC0 #xAF) "</a>") 3 1)
     ((%octets "<a>" (list 10) "x" '(#xED #xA0 #x80) "</a>") 5 2)
     ((%octets "<a>é" '(#xE2 #x82)) 5 1)
     ((%octets '(#xEF #xBB #xBF) "<a>" '(#x80) "</a>") 6 1))
  (xml-backend-native:use-native-backend)
  (let ((c (handler-case (progn (decode-octets octets) nil)
             (error (e) e))))
    (ok (typep c 'xml-encoding-error))
    (ok (typep c 'xml-parse-error))
    (ok (eql offset (and c (xml-encoding-error-offset c))))
    (ok (eql line (and c (xml-error-line c))))
    (ok (search "invalid UTF-8" (princ-to-string c)))))

(deftest byte-order-mark-skipped
  ;; xml-protocol#7: one leading BOM (EF BB BF, or U+FEFF in text) is skipped.
  (xml-backend-native:use-native-backend)
  (let ((bom (string (code-char #xFEFF))))
    (ok (string= "a" (xml-local-name
                      (document-root-element
                       (decode-octets (%octets '(#xEF #xBB #xBF)
                                               "<?xml version=\"1.0\"?><a/>"))))))
    (ok (string= "a" (xml-local-name
                      (document-root-element
                       (decode (concatenate 'string bom "<?xml version=\"1.0\"?><a/>"))))))
    (ok (string= "a" (xml-local-name
                      (document-root-element
                       (with-input-from-string (s (concatenate 'string bom "<a/>"))
                         (decode s))))))
    ;; Only one: a second BOM is not markup.
    (ok (signals (decode-octets (%octets '(#xEF #xBB #xBF #xEF #xBB #xBF) "<a/>"))
                 'xml-parse-error))))

(deftest pathname-source-decodes-octets
  (xml-backend-native:use-native-backend)
  (uiop:with-temporary-file (:pathname good :type "xml")
    (with-open-file (out good :direction :output :element-type '(unsigned-byte 8)
                              :if-exists :supersede)
      (write-sequence (%octets '(#xEF #xBB #xBF) "<a>é</a>") out))
    (ok (string= "é" (xml-element-text (document-root-element (decode good))))))
  (uiop:with-temporary-file (:pathname bad :type "xml")
    (with-open-file (out bad :direction :output :element-type '(unsigned-byte 8)
                             :if-exists :supersede)
      (write-sequence (%octets "<a>" '(#xFE) "</a>") out))
    (ok (signals (decode bad) 'xml-encoding-error))))

;;; xml-protocol#2: octet input encodings (BOM, XML declaration, Appendix F).
;;; tests/encoding-parity.sexp is made by tests/gen-encoding-parity.py from
;;; expat, libxml2 and the JDK parser.

(defun read-encoding-fixture ()
  (with-open-file (in (asdf:system-relative-pathname "xml-protocol" "tests/encoding-parity.sexp")
                      :external-format :utf-8)
    (let ((*read-eval* nil)) (read in))))

(defun %root-text-or-error (octets)
  "The root's text for OCTETS, :ERROR for an XML-ENCODING-ERROR, or the
   other condition."
  (handler-case (xml-element-text (document-root-element (decode-octets octets)))
    (xml-encoding-error () :error)
    (error (e) e)))

(deftest encoding-reference-parity
  (xml-backend-native:use-native-backend)
  (let ((cases (read-encoding-fixture))
        (agree (list 0 0 0))
        (run 0))
    (dolist (case cases)
      (destructuring-bind (name octets expected &rest references) case
        ;; char-code-limit #x10000 (ABCL): non-BMP text cannot be compared
        ;; (encoding-protocol#37).
        (unless (and (< char-code-limit #x110000) (search "astral" name))
          (incf run)
          (let ((got (%root-text-or-error (coerce octets '(vector (unsigned-byte 8))))))
            (ok (equal expected got) (format nil "~A: ~S, got ~S" name expected got))
            (loop for ref in references for i from 0
                  when (equal ref got) do (incf (nth i agree)))))))
    (format t "~&;; encoding parity (~D cases): expat ~D, libxml2 ~D, JDK ~D agree~%"
            run (first agree) (second agree) (third agree))))

(defun %utf-16le (string &key (bom t))
  (coerce (append (and bom (list #xFF #xFE))
                  (loop for c across string
                        for code = (char-code c)
                        collect (ldb (byte 8 0) code)
                        collect (ldb (byte 8 8) code)))
          '(vector (unsigned-byte 8))))

(deftest declared-encoding-reported
  (xml-backend-native:use-native-backend)
  (ok (string= "ISO-8859-1"
               (xml-document-encoding
                (decode-octets (%octets "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><a/>")))))
  (ok (string= "UTF-16"
               (xml-document-encoding
                (decode-octets (%utf-16le "<?xml version=\"1.0\" encoding=\"UTF-16\"?><a/>"))))))

(deftest encoding-conflict-restarts
  (xml-backend-native:use-native-backend)
  (let ((octets (%octets '(#xEF #xBB #xBF)
                         "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><a>é</a>")))
    (ok (signals (decode-octets octets) 'xml-encoding-error))
    ;; CONTINUE: trust the byte order mark.
    (ok (string= "é"
                 (xml-element-text
                  (document-root-element
                   (handler-bind ((xml-encoding-error #'continue))
                     (decode-octets octets))))))
    ;; USE-VALUE: decode with the encoding given.
    (ok (string= "Ã©"
                 (xml-element-text
                  (document-root-element
                   (handler-bind ((xml-encoding-error
                                    (lambda (c) (declare (ignore c)) (use-value "ISO-8859-1"))))
                     (decode-octets octets))))))))

(deftest unknown-encoding-restart
  (xml-backend-native:use-native-backend)
  (let ((octets (%octets "<?xml version=\"1.0\" encoding=\"x-no-such\"?><a>é</a>")))
    (let ((c (handler-case (progn (decode-octets octets) nil) (error (e) e))))
      (ok (typep c 'xml-encoding-error))
      (ok (search "x-no-such" (princ-to-string c))))
    (ok (string= "é"
                 (xml-element-text
                  (document-root-element
                   (handler-bind ((xml-encoding-error
                                    (lambda (c) (declare (ignore c)) (use-value :utf-8))))
                     (decode-octets octets))))))))

(deftest pathname-source-utf-16
  (xml-backend-native:use-native-backend)
  (uiop:with-temporary-file (:pathname path :type "xml")
    (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                              :if-exists :supersede)
      (write-sequence (%utf-16le "<?xml version=\"1.0\" encoding=\"UTF-16\"?><a>é€</a>") out))
    (ok (string= "é€" (xml-element-text (document-root-element (decode path)))))))

(deftest-parametrize internal-subset-scanned-by-construct
    ((xml text)
     ("<!DOCTYPE a [<!-- a > b ' c --> ]><a>ok</a>" "ok")
     ("<!DOCTYPE a [<!ENTITY e 'x>y'> <?p '?> <!-- \" --> %pe; ]><a>ok</a>" "ok")
     ("<!DOCTYPE a [<!ATTLIST a b CDATA \"]>\"> ]><a>ok</a>" "ok"))
  "xml-protocol#32: comments, PIs and quoted literals in the internal
   subset are read as units."
  (xml-backend-native:use-native-backend)
  (ok (string= text (xml-element-text (document-root-element (decode xml))))))

(deftest internal-subset-never-shows-another-root
  "xml-protocol#32: a > inside an entity value does not unbalance the quotes."
  (xml-backend-native:use-native-backend)
  (let ((result (handler-case
                    (xml-element-text
                     (document-root-element
                      (decode "<!DOCTYPE a [<!ENTITY e \"x>y\"> ]><a>real</a><!-- \" ]><a>evil</a>")))
                  (xml-error () :error))))
    (ok (member result '("real" :error) :test #'equal) (format nil "got ~S" result)))
  (ok (signals (decode "<!DOCTYPE a [ junk ]><a/>") 'xml-well-formed-error)))

(deftest-parametrize not-well-formed-signals
    ((label xml)
     (:two-roots "<a/><b/>")
     (:empty "")
     (:blank "  ")
     (:comment-only "<!--c-->")
     (:doctype-after-root "<a/><!DOCTYPE a>")
     (:two-doctypes "<!DOCTYPE a><!DOCTYPE a><a/>")
     (:control-in-text (format nil "<a>x~Cy</a>" (code-char 1)))
     (:nul-in-text (format nil "<a>x~Cy</a>" (code-char 0)))
     (:control-in-attribute (format nil "<a b='~C'/>" (code-char 1)))
     (:control-in-comment (format nil "<!--~C--><a/>" (code-char 1)))
     (:lt-in-attribute "<a b='<'/>")
     (:comment-ends-dash "<a><!-- x ---></a>"))
  "xml-protocol#33"
  (xml-backend-native:use-native-backend)
  (ok (signals (decode xml) 'xml-well-formed-error) (format nil "~A signals" label)))

(deftest line-ends-normalised
  "xml-protocol#33: CR LF and lone CR become LF (XML 1.0 2.11); &#xD; stays."
  (xml-backend-native:use-native-backend)
  (let ((root (document-root-element
               (decode (format nil "<a>x~C~Cy~Cz&#xD;</a>" #\Return #\Newline #\Return)))))
    (ok (equal '(120 10 121 10 122 13) (map 'list #'char-code (xml-element-text root))))))

(defun %ns-doc (declarations children)
  (with-output-to-string (s)
    (write-string "<a" s)
    (dotimes (i declarations) (format s " xmlns:p~D='u'" i))
    (write-string ">" s)
    (dotimes (i children) (write-string "<b/>" s))
    (write-string "</a>" s)))

(deftest-parametrize namespace-declarations-linear
    ((declarations children)
     (16000 0)
     (1000 10000))
  "xml-protocol#35: namespace declarations cost linear time. Four times the
   input must take well under 16 times as long (best of 3 runs each). The
   old copy per element was quadratic: 64000 declarations took about 10 s
   on SBCL, 16 times the time of 16000."
  (xml-backend-native:use-native-backend)
  (let ((small (%ns-doc declarations children))
        (large (%ns-doc (* 4 declarations) (* 4 children))))
    (flet ((best (xml)
             (loop repeat 3
                   minimize (nth-value 1 (%seconds (lambda () (decode xml)))))))
      (decode small)                    ; warm up
      (let ((t-small (best small))
            (t-large (best large)))
        (ok (= (* 4 declarations)
               (length (xml-element-namespace-decls
                        (document-root-element (decode large))))))
        (ok (< t-large (* 10 (max t-small 1/50)))
            (format nil "~D declarations, ~D children: ~,3F s; x4: ~,3F s"
                    declarations children t-small t-large))))))

(deftest namespace-scoping-kept
  "xml-protocol#35: inner declarations shadow outer ones and end with their element."
  (xml-backend-native:use-native-backend)
  (let* ((root (document-root-element
                (decode "<p:a xmlns:p='u1' xmlns='d1'><p:b xmlns:p='u2'><c/></p:b><p:d/><e xmlns=''/></p:a>")))
         (b (first (xml-element-children root)))
         (c (first (xml-element-children b)))
         (d (second (xml-element-children root)))
         (e (third (xml-element-children root))))
    (ok (equal "u1" (xml-element-namespace-uri root)))
    (ok (equal "u2" (xml-element-namespace-uri b)))
    (ok (equal "d1" (xml-element-namespace-uri c)))
    (ok (equal "u1" (xml-element-namespace-uri d)))
    (ok (member (xml-element-namespace-uri e) '(nil "") :test #'equal))))
