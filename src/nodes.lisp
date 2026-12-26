(in-package #:xml-protocol)

(defclass xml-node () ())

(defclass xml-document (xml-node)
  ((version :initarg :version :accessor xml-document-version :initform "1.0")
   (encoding :initarg :encoding :accessor xml-document-encoding :initform "UTF-8")
   (standalone :initarg :standalone :accessor xml-document-standalone :initform nil)
   (children :initarg :children :accessor xml-document-children :initform nil)))

(defun xml-document-p (object)
  (typep object 'xml-document))

(defclass xml-element (xml-node)
  ((local-name :initarg :local-name :accessor xml-element-local-name :initform "")
   (prefix :initarg :prefix :accessor xml-element-prefix :initform nil)
   (namespace-uri :initarg :namespace-uri :accessor xml-element-namespace-uri :initform nil)
   (attributes :initarg :attributes :accessor xml-element-attributes :initform nil)
   (namespace-decls :initarg :namespace-decls :accessor xml-element-namespace-decls :initform nil)
   (children :initarg :children :accessor xml-element-children :initform nil)))

(defun xml-element-p (object)
  (typep object 'xml-element))

(defclass xml-attribute ()
  ((local-name :initarg :local-name :accessor xml-attribute-local-name :initform "")
   (prefix :initarg :prefix :accessor xml-attribute-prefix :initform nil)
   (namespace-uri :initarg :namespace-uri :accessor xml-attribute-namespace-uri :initform nil)
   (value :initarg :value :accessor xml-attribute-value :initform "")
   (specified-p :initarg :specified-p :accessor xml-attribute-specified-p :initform t)))

(defun xml-attribute-p (object)
  (typep object 'xml-attribute))

(defclass xml-namespace ()
  ((prefix :initarg :prefix :accessor xml-namespace-prefix :initform nil)
   (uri :initarg :uri :accessor xml-namespace-uri :initform "")))

(defun xml-namespace-p (object)
  (typep object 'xml-namespace))

(defclass xml-text (xml-node)
  ((data :initarg :data :accessor xml-text-data :initform "")))

(defun xml-text-p (object)
  (typep object 'xml-text))

(defclass xml-cdata (xml-node)
  ((data :initarg :data :accessor xml-cdata-data :initform "")))

(defun xml-cdata-p (object)
  (typep object 'xml-cdata))

(defclass xml-comment (xml-node)
  ((data :initarg :data :accessor xml-comment-data :initform "")))

(defun xml-comment-p (object)
  (typep object 'xml-comment))

(defclass xml-pi (xml-node)
  ((target :initarg :target :accessor xml-pi-target :initform "")
   (data :initarg :data :accessor xml-pi-data :initform "")))

(defun xml-pi-p (object)
  (typep object 'xml-pi))

(defclass xml-doctype (xml-node)
  ((name :initarg :name :accessor xml-doctype-name :initform "")
   (public-id :initarg :public-id :accessor xml-doctype-public-id :initform nil)
   (system-id :initarg :system-id :accessor xml-doctype-system-id :initform nil)))

(defun xml-doctype-p (object)
  (typep object 'xml-doctype))

(defun split-qname (name)
  (let ((pos (and (stringp name) (position #\: name))))
    (if pos
        (values (subseq name 0 pos) (subseq name (1+ pos)))
        (values nil (or name "")))))

(defun xml-qname (node)
  (etypecase node
    (xml-element
     (let ((prefix (xml-element-prefix node))
           (local (xml-element-local-name node)))
       (if (and prefix (plusp (length prefix)))
           (concatenate 'string prefix ":" local)
           local)))
    (xml-attribute
     (let ((prefix (xml-attribute-prefix node))
           (local (xml-attribute-local-name node)))
       (if (and prefix (plusp (length prefix)))
           (concatenate 'string prefix ":" local)
           local)))
    (string node)))

(defun xml-local-name (node)
  (etypecase node
    (xml-element (xml-element-local-name node))
    (xml-attribute (xml-attribute-local-name node))
    (string (nth-value 1 (split-qname node)))))

(defun %attr-matches (attr name)
  "Exact, case-sensitive match. NAME with a colon matches the attribute's
qname; NAME without one matches only an unprefixed attribute."
  (let ((prefix (xml-attribute-prefix attr)))
    (if (find #\: name)
        (string= (xml-qname attr) name)
        (and (or (null prefix) (zerop (length prefix)))
             (string= (xml-attribute-local-name attr) name)))))

(defun xml-attr (element name &optional default)
  "Value of ELEMENT's attribute NAME, or DEFAULT. Case-sensitive, exact:
- \"id\" matches only an unprefixed id (never xml:id or ID).
- \"xml:id\" matches by qname, prefix as written in the source.
Use XML-ATTR-NS to match by namespace URI whatever the prefix."
  (check-type element xml-element)
  (check-type name string)
  (let ((found (find-if (lambda (a) (%attr-matches a name))
                        (xml-element-attributes element))))
    (if found (xml-attribute-value found) default)))

(defun %attr-namespace (attr)
  "ATTR's namespace URI. The xml prefix is bound by definition (Namespaces
in XML 1.0, section 3), so an unresolved xml:* still has one."
  (or (xml-attribute-namespace-uri attr)
      (and (equal (xml-attribute-prefix attr) "xml")
           "http://www.w3.org/XML/1998/namespace")))

(defun xml-attr-ns (element namespace-uri local-name &optional default)
  "Value of ELEMENT's attribute {NAMESPACE-URI}LOCAL-NAME, or DEFAULT,
whatever prefix the source used. NAMESPACE-URI NIL (or \"\") means no
namespace: only an unprefixed attribute. Case-sensitive."
  (check-type element xml-element)
  (check-type local-name string)
  (let* ((want (and namespace-uri (plusp (length namespace-uri)) namespace-uri))
         (found (find-if
                 (lambda (a)
                   (and (string= (xml-attribute-local-name a) local-name)
                        (let ((uri (%attr-namespace a))
                              (prefix (xml-attribute-prefix a)))
                          (if want
                              (equal uri want)
                              (and (or (null uri) (zerop (length uri)))
                                   (or (null prefix) (zerop (length prefix))))))))
                 (xml-element-attributes element))))
    (if found (xml-attribute-value found) default)))

(defun xml-named-p (element name)
  (and (xml-element-p element)
       (string= (xml-element-local-name element) name)))

(defun xml-child (element name)
  (find-if (lambda (c) (xml-named-p c name))
           (xml-element-children element)))

(defun xml-children-named (element name)
  (loop for c in (xml-element-children element)
        when (xml-named-p c name)
          collect c))

(defun xml-element-text (element)
  (with-output-to-string (s)
    (dolist (c (xml-element-children element))
      (cond
        ((xml-text-p c) (write-string (xml-text-data c) s))
        ((xml-cdata-p c) (write-string (xml-cdata-data c) s))
        ((stringp c) (write-string c s))))))

(defun document-root-element (document)
  (find-if #'xml-element-p (xml-document-children document)))

(defun %coerce-attr (pair)
  (cond
    ((xml-attribute-p pair) pair)
    ((and (consp pair) (or (stringp (car pair)) (symbolp (car pair))))
     (multiple-value-bind (prefix local)
         (split-qname (if (stringp (car pair))
                          (car pair)
                          (string-downcase (symbol-name (car pair)))))
       (make-instance 'xml-attribute
                      :prefix prefix
                      :local-name local
                      :value (princ-to-string (cdr pair)))))
    (t (error 'xml-encode-error
              :message (format nil "not an attribute: ~S" pair)))))

(defun %ns-from-attrs (attrs)
  (loop for a in attrs
        for qname = (xml-qname a)
        for value = (xml-attribute-value a)
        when (string= qname "xmlns")
          collect (make-instance 'xml-namespace :prefix nil :uri value)
        when (and (> (length qname) 6) (string= qname "xmlns:" :end1 6))
          collect (make-instance 'xml-namespace
                                 :prefix (subseq qname 6)
                                 :uri value)))

(defun %lookup-ns (decls prefix)
  (let ((found (find prefix decls
                     :key #'xml-namespace-prefix
                     :test (lambda (a b)
                             (cond
                               ((null a) (null b))
                               ((null b) nil)
                               (t (string= a b)))))))
    (and found (xml-namespace-uri found))))

(defun xml-name-start-char-p (char)
  "True when CHAR matches NameStartChar of XML 1.0 (production [4])."
  (let ((code (char-code char)))
    (or (<= #x61 code #x7A) (<= #x41 code #x5A) (= code #x5F) (= code #x3A)
        (<= #xC0 code #xD6) (<= #xD8 code #xF6) (<= #xF8 code #x2FF)
        (<= #x370 code #x37D) (<= #x37F code #x1FFF) (<= #x200C code #x200D)
        (<= #x2070 code #x218F) (<= #x2C00 code #x2FEF) (<= #x3001 code #xD7FF)
        (<= #xF900 code #xFDCF) (<= #xFDF0 code #xFFFD) (<= #x10000 code #xEFFFF))))

(defun xml-name-char-p (char)
  "True when CHAR matches NameChar of XML 1.0 (production [4a])."
  (let ((code (char-code char)))
    (or (xml-name-start-char-p char)
        (<= #x30 code #x39) (= code #x2D) (= code #x2E) (= code #xB7)
        (<= #x300 code #x36F) (<= #x203F code #x2040))))

(defun xml-name-p (string)
  "True when STRING matches Name of XML 1.0 (production [5])."
  (and (stringp string)
       (plusp (length string))
       (xml-name-start-char-p (char string 0))
       (every #'xml-name-char-p string)))

(defun %check-name (name what)
  "NAME, or XML-ENCODE-ERROR when it is not an XML Name."
  (unless (xml-name-p name)
    (error 'xml-encode-error
           :message (format nil "~A ~S is not an XML name" what name)))
  name)

(defun make-xml-element (name &optional attrs &rest children)
  "NAME is a qname string. ATTRS is an alist or list of xml-attribute.
   A NAME or attribute name that is not an XML Name signals XML-ENCODE-ERROR."
  (%check-name name "element name")
  (multiple-value-bind (prefix local) (split-qname name)
    (let* ((attr-objs (mapcar #'%coerce-attr (remove nil attrs)))
           (decls (%ns-from-attrs attr-objs))
           (uri (or (%lookup-ns decls prefix)
                    (and (null prefix) (%lookup-ns decls nil))))
           (kids (loop for c in children
                       unless (null c)
                         collect (cond
                                   ((xml-node-p c) c)
                                   ((stringp c) (make-instance 'xml-text :data c))
                                   (t c)))))
      (dolist (a attr-objs)
        (%check-name (xml-qname a) "attribute name"))
      (make-instance 'xml-element
                     :prefix prefix
                     :local-name local
                     :namespace-uri uri
                     :attributes attr-objs
                     :namespace-decls decls
                     :children kids))))

(defun xml-node-p (object)
  (typep object 'xml-node))

(defun make-xml-document (&key (version "1.0") (encoding "UTF-8") standalone children)
  (make-instance 'xml-document
                 :version version
                 :encoding encoding
                 :standalone standalone
                 :children children))

(defun %pubid-char-p (char)
  "True when CHAR matches PubidChar of XML 1.0 (production [13])."
  (or (char<= #\a char #\z) (char<= #\A char #\Z) (char<= #\0 char #\9)
      (find char " -'()+,./:=?;!*#@$_%")
      (member (char-code char) '(#xA #xD))))

(defun make-xml-doctype (name &key public-id system-id)
  "A DOCTYPE node for the root element NAME: PUBLIC with PUBLIC-ID and SYSTEM-ID,
SYSTEM with SYSTEM-ID alone, neither with none. What cannot be written signals
XML-ENCODE-ERROR: a NAME that is no XML Name, a PUBLIC-ID with other characters
than PubidChar or without a SYSTEM-ID, a SYSTEM-ID with both kinds of quotes or
a character XML does not allow."
  (check-type public-id (or null string))
  (check-type system-id (or null string))
  (%check-name name "DOCTYPE name")
  (flet ((fail (control id)
           (error 'xml-encode-error :message (format nil control id))))
    (when public-id
      (unless (every #'%pubid-char-p public-id)
        (fail "public id ~S holds a character outside PubidChar" public-id))
      (unless system-id
        (fail "public id ~S needs a system id" public-id)))
    (when system-id
      (when (and (find #\" system-id) (find #\' system-id))
        (fail "system id ~S holds both quote characters" system-id))
      (unless (every #'xml-char-p system-id)
        (fail "system id ~S holds a character XML does not allow" system-id))))
  (make-instance 'xml-doctype :name name :public-id public-id :system-id system-id))

;;; --- escaping ---------------------------------------------------------------

(defun xml-char-p (char)
  "True when CHAR matches the XML 1.0 Char production (section 2.2)."
  (let ((code (char-code char)))
    (or (= code #x9) (= code #xA) (= code #xD)
        (<= #x20 code #xD7FF)
        (<= #xE000 code #xFFFD)
        (<= #x10000 code #x10FFFF))))

(defun xml-escape (string &key attr)
  "STRING escaped for XML 1.0 character data; with ATTR, for a double-quoted
attribute value. Writers and prompt tags share this one.
- & < > become entity references; with ATTR also \".
- CR becomes &#xD; so a parser does not normalise it to LF.
- With ATTR, TAB and LF become &#x9; / &#xA; so attribute-value
  normalisation keeps them.
- A character outside XML 1.0 Char signals XML-ILLEGAL-CHARACTER-ERROR.
  Restarts: CONTINUE drops it; USE-VALUE writes the given string or
  character (escaped) in its place."
  (check-type string string)
  (with-output-to-string (s)
    (loop for c across string
          for i from 0
          do (case (char-code c)
               (#x26 (write-string "&amp;" s))
               (#x3C (write-string "&lt;" s))
               (#x3E (write-string "&gt;" s))
               (#x22 (if attr (write-string "&quot;" s) (write-char c s)))
               (#xD (write-string "&#xD;" s))
               (#x9 (if attr (write-string "&#x9;" s) (write-char c s)))
               (#xA (if attr (write-string "&#xA;" s) (write-char c s)))
               (t
                (if (xml-char-p c)
                    (write-char c s)
                    (restart-case
                        (error 'xml-illegal-character-error
                               :character c :position i
                               :message (format nil "XML 1.0 forbids U+~4,'0X"
                                                (char-code c)))
                      (continue ()
                        :report "Drop the character."
                        nil)
                      (use-value (replacement)
                        :report "Write a replacement string or character."
                        :interactive (lambda ()
                                       (format *query-io* "~&Replacement: ")
                                       (list (read-line *query-io*)))
                        (write-string (xml-escape (string replacement) :attr attr)
                                      s)))))))))
