(in-package #:xml-backend-native)

(defparameter *xml-ns* "http://www.w3.org/XML/1998/namespace")
(defparameter *xmlns-ns* "http://www.w3.org/2000/xmlns/")

(defclass native-event-parser (serdes-protocol:serdes-event-parser)
  ((in :initarg :in :accessor %in)
   (close :initarg :close :accessor %close :initform (constantly nil))
   (buf :initform nil :accessor %buf)
   (line :initform 1 :accessor %line)
   (column :initform 0 :accessor %column)
   (depth :initform 0 :accessor %depth)
   (max-depth :initarg :max-depth :accessor %max-depth :initform nil)
   (max-string-length :initarg :max-string-length :accessor %max-string-length :initform nil)
   (stack :initform nil :accessor %stack)
   ;; Namespaces: prefix (:default for none) -> URIs in scope, innermost
   ;; first; and per open element the prefixes it bound, to undo them.
   (ns-bindings :initform (make-hash-table :test #'equal) :accessor %ns-bindings)
   (ns-stack :initform nil :accessor %ns-stack)
   (phase :initform :prolog :accessor %phase)
   (root-seen :initform nil :accessor %root-seen)
   (doctype-seen :initform nil :accessor %doctype-seen)
   (pending :initform nil :accessor %pending)
   (emitted-start-doc :initform nil :accessor %emitted-start-doc)))

(defun %init-ns (parser)
  (let ((bindings (%ns-bindings parser)))
    (clrhash bindings)
    (setf (gethash (%ns-key "xml") bindings) (list *xml-ns*)
          (gethash (%ns-key "xmlns") bindings) (list *xmlns-ns*)
          (%ns-stack parser) nil)))

(defun %fail (parser class message)
  (error class :message message :line (%line parser) :column (%column parser)))

(defun %read-in (parser)
  "The next character of the input, or :EOF. CR LF and a lone CR come back
   as LF (XML 1.0 2.11). A character outside Char signals
   XML-WELL-FORMED-ERROR (surrogates pass where strings are UTF-16)."
  (let* ((in (%in parser))
         (c (read-char in nil :eof)))
    (cond
      ((eq c :eof) c)
      ((char= c #\Return)
       (when (eql (peek-char nil in nil nil) #\Newline)
         (read-char in))
       #\Newline)
      ((or (%xml-char-code-p (char-code c))
           (and (<= char-code-limit #x10000) (<= #xD800 (char-code c) #xDFFF)))
       c)
      (t
       (%fail parser 'xml-well-formed-error
              (format nil "U+~4,'0X is not an XML character" (char-code c)))))))

(defun %peek (parser)
  (or (car (%buf parser))
      (let ((c (%read-in parser)))
        (push c (%buf parser))
        c)))

(defun %next (parser)
  (let ((c (if (%buf parser)
               (pop (%buf parser))
               (%read-in parser))))
    (unless (eq c :eof)
      (if (char= c #\Newline)
          (progn (incf (%line parser)) (setf (%column parser) 0))
          (incf (%column parser))))
    c))

(defun %unread-char (parser c)
  (push c (%buf parser)))

(defun %eof-p (parser)
  (eq (%peek parser) :eof))

(defun %whitespace-p (c)
  (and (characterp c)
       (member c '(#\Space #\Tab #\Newline #\Return))))

(defun %skip-ws (parser)
  (loop while (%whitespace-p (%peek parser)) do (%next parser)))

(defun %name-start-p (c)
  (and (characterp c) (xml-name-start-char-p c)))

(defun %name-char-p (c)
  (and (characterp c) (xml-name-char-p c)))

(defun %check-len (parser n)
  (let ((max (%max-string-length parser)))
    (when (and max (> n max))
      (%fail parser 'xml-limit-error
             (format nil "string longer than max-string-length ~A" max)))))

(defun %make-acc ()
  "An empty string accumulator: adjustable, with a fill pointer, so reading
   a string of n characters is O(n) and its length is known at once."
  (make-array 64 :element-type 'character :adjustable t :fill-pointer 0))

(defun %acc-push (parser acc c)
  "Append character C to ACC, after the max-string-length check."
  (%check-len parser (1+ (fill-pointer acc)))
  (vector-push-extend c acc (max 64 (fill-pointer acc))))

(defun %acc-append (parser acc string)
  "Append STRING to ACC, after the max-string-length check."
  (%check-len parser (+ (fill-pointer acc) (length string)))
  (loop for c across string
        do (vector-push-extend c acc (max 64 (fill-pointer acc)))))

(defun %acc-string (acc)
  "ACC's characters as a fresh simple string."
  (subseq acc 0))

(defun %read-name (parser)
  (unless (%name-start-p (%peek parser))
    (%fail parser 'xml-well-formed-error "expected name"))
  (let ((acc (%make-acc)))
    (loop for c = (%peek parser)
          while (%name-char-p c)
          do (%acc-push parser acc (%next parser)))
    (%acc-string acc)))

(defun %read-quoted (parser &key attribute)
  "A quoted literal. With ATTRIBUTE, an attribute value: entity references
   are expanded and < signals (XML 1.0 production [10])."
  (let ((q (%next parser)))
    (unless (or (eql q #\") (eql q #\'))
      (%fail parser 'xml-well-formed-error "expected quoted value"))
    (let ((acc (%make-acc)))
      (loop for c = (%peek parser)
            do (when (eq c :eof)
                 (%fail parser 'xml-well-formed-error "unterminated quoted value"))
               (when (char= c q)
                 (%next parser)
                 (return))
               (cond
                 ((and attribute (char= c #\<))
                  (%fail parser 'xml-well-formed-error "'<' in attribute value"))
                 ((char= c #\&)
                  (%acc-append parser acc (%read-entity parser)))
                 (t (%acc-push parser acc (%next parser)))))
      (%acc-string acc))))

(defun %xml-char-code-p (code)
  "CODE is a Char of XML 1.0 (production [2]): #x9, #xA, #xD, #x20-#xD7FF,
   #xE000-#xFFFD or #x10000-#x10FFFF; never a surrogate, #xFFFE, #xFFFF or
   past #x10FFFF."
  (or (= code #x9) (= code #xA) (= code #xD)
      (<= #x20 code #xD7FF)
      (<= #xE000 code #xFFFD)
      (<= #x10000 code #x10FFFF)))

(defun %code-string (code)
  "String for the XML Char CODE. Where char-code-limit is #x10000 (ABCL:
   UTF-16 strings), a code past #xFFFF becomes its surrogate pair."
  (if (< code char-code-limit)
      (string (code-char code))
      (let ((v (- code #x10000)))
        (coerce (list (code-char (+ #xD800 (ash v -10)))
                      (code-char (+ #xDC00 (logand v #x3FF))))
                'string))))

(defun %read-char-reference (parser)
  "After &#: the code of the character reference [0-9]+; or x[0-9a-fA-F]+;
   (production [66]), consumed. A digit of the wrong radix, no digits, no
   ; or a code that is not an XML Char (the Legal Character constraint:
   &#0;, a surrogate, past #x10FFFF) signals XML-WELL-FORMED-ERROR, as lxml
   rejects them."
  (let* ((hex (when (eql (%peek parser) #\x) (%next parser) t))
         (radix (if hex 16 10))
         (code 0)
         (digits 0))
    (loop for c = (%peek parser)
          until (or (eq c :eof) (char= c #\;))
          do (let ((d (digit-char-p c radix)))
               (unless d
                 (%fail parser 'xml-well-formed-error
                        (format nil "bad character reference: ~s is not a ~:[decimal~;hex~] digit"
                                c hex)))
               (%next parser)
               (incf digits)
               ;; Capped, so a long run of digits never makes a bignum.
               (setf code (min #x110000 (+ (* code radix) d)))))
    (unless (eql (%next parser) #\;)
      (%fail parser 'xml-well-formed-error "unterminated character reference"))
    (when (zerop digits)
      (%fail parser 'xml-well-formed-error "bad character reference: no digits"))
    (unless (%xml-char-code-p code)
      (%fail parser 'xml-well-formed-error
             (if (> code #x10FFFF)
                 "character reference out of range (past #x10FFFF)"
                 (format nil "character reference #x~x is not an XML character" code))))
    code))

(defun %read-entity (parser)
  (unless (eql (%next parser) #\&)
    (%fail parser 'xml-well-formed-error "expected '&'"))
  (if (eql (%peek parser) #\#)
      (progn
        (%next parser)
        (%code-string (%read-char-reference parser)))
      (let ((name-chars '()))
        (loop for c = (%peek parser)
              until (or (eq c :eof) (char= c #\;))
              do (push (%next parser) name-chars))
        (unless (eql (%next parser) #\;)
          (%fail parser 'xml-entity-error "unterminated entity"))
        (let ((name (coerce (nreverse name-chars) 'string)))
          (cond
           ((string= name "amp") "&")
           ((string= name "lt") "<")
           ((string= name "gt") ">")
           ((string= name "quot") "\"")
           ((string= name "apos") "'")
           (t
            (restart-case
                (%fail parser 'xml-entity-error
                       (format nil "unknown entity &~A;" name))
              (continue () :report "Skip the entity" ""))))))))

(defun %read-attrs (parser)
  (let ((acc '()))
    (loop
      (%skip-ws parser)
      (let ((c (%peek parser)))
        (when (or (eq c :eof) (char= c #\/) (char= c #\>) (char= c #\?))
          (return (nreverse acc)))
        (let ((name (%read-name parser)))
          (%skip-ws parser)
          (unless (eql (%next parser) #\=)
            (%fail parser 'xml-well-formed-error "expected '=' in attribute"))
          (%skip-ws parser)
          (push (cons name (%read-quoted parser :attribute t)) acc))))))

(defun %ns-key (prefix)
  "Key of PREFIX (NIL: the default namespace) in the namespace bindings.
   A one-element list, not the string: CCL 1.14's EQUAL hash of a string
   is not mixed, so short keys such as p0 ... p63999 collide and 64000
   bindings took ten times as long as 16000 (fixed on CCL master, not yet
   released). A list key hashes well everywhere."
  (if prefix (list prefix) :default))

(defun %lookup-prefix (parser prefix)
  (first (gethash (%ns-key prefix) (%ns-bindings parser))))

(defun %push-ns (parser attrs)
  "Bind the namespaces ATTRS declare; the frame records them for %POP-NS.
   Cost is linear in the declarations (xml-protocol#35)."
  (let ((bindings (%ns-bindings parser))
        (frame '()))
    (dolist (pair attrs)
      (let* ((name (car pair))
             (key (cond
                    ((string= name "xmlns") :default)
                    ((and (> (length name) 6) (string= name "xmlns:" :end1 6))
                     (%ns-key (subseq name 6))))))
        (when key
          (push (cdr pair) (gethash key bindings))
          (push key frame))))
    (push frame (%ns-stack parser))))

(defun %pop-ns (parser)
  (let ((bindings (%ns-bindings parser)))
    (dolist (key (pop (%ns-stack parser)))
      (pop (gethash key bindings)))))

(defun %resolve-name (parser qname &key attribute)
  (multiple-value-bind (prefix local) (split-qname qname)
    (let ((uri (cond
                 ((and prefix (string= prefix "xmlns")) *xmlns-ns*)
                 (prefix
                  (or (%lookup-prefix parser prefix)
                      (%fail parser 'xml-namespace-error
                             (format nil "unbound prefix ~S" prefix))))
                 (attribute nil)
                 (t (%lookup-prefix parser nil)))))
      (values prefix local uri))))

(defun %unique-attrs (parser attrs)
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (a attrs)
      (let ((key (cons (or (xml-attribute-namespace-uri a) "")
                       (xml-attribute-local-name a))))
        (when (gethash key seen)
          (%fail parser 'xml-well-formed-error
                 (format nil "duplicate attribute ~S" (xml-qname a))))
        (setf (gethash key seen) t)))))

(defun %attrs-from-alist (parser alist)
  (let ((objs '()) (decls '()))
    (dolist (pair alist)
      (let ((name (car pair)) (value (cdr pair)))
        (cond
          ((string= name "xmlns")
           (push (make-instance 'xml-namespace :prefix nil :uri value) decls)
           (push (make-instance 'xml-attribute
                                :local-name "xmlns" :namespace-uri *xmlns-ns*
                                :value value)
                 objs))
          ((and (> (length name) 6) (string= name "xmlns:" :end1 6))
           (let ((p (subseq name 6)))
             (push (make-instance 'xml-namespace :prefix p :uri value) decls)
             (push (make-instance 'xml-attribute
                                 :prefix "xmlns" :local-name p
                                 :namespace-uri *xmlns-ns* :value value)
                   objs)))
          (t
           (multiple-value-bind (prefix local uri)
               (%resolve-name parser name :attribute t)
             (push (make-instance 'xml-attribute
                                  :prefix prefix :local-name local
                                  :namespace-uri uri :value value)
                   objs))))))
    (values (nreverse objs) (nreverse decls))))

(defun %read-until (parser lit)
  (let ((n (length lit))
        (acc (%make-acc)))
    (loop
      (when (%eof-p parser)
        (%fail parser 'xml-well-formed-error (format nil "unterminated ~S" lit)))
      (let ((ok t)
            (taken '()))
        (loop for i from 0 below n
              for c = (%peek parser)
              do (cond
                   ((or (eq c :eof) (char/= c (char lit i)))
                    (setf ok nil)
                    (return))
                   (t (push (%next parser) taken))))
        (if ok
            (return (%acc-string acc))
            (progn
              (dolist (c taken)
                (%unread-char parser c))
              (%acc-push parser acc (%next parser))))))))

(defun %skip-dtd-literal (parser)
  "At a quote in a DTD declaration: skip the literal it starts, as a unit."
  (let ((q (%next parser)))
    (loop for c = (%next parser)
          do (cond
               ((eq c :eof)
                (%fail parser 'xml-well-formed-error "unterminated literal in DTD"))
               ((char= c q) (return))))))

(defun %skip-markup-decl (parser)
  "Inside a markup declaration of the DTD: up to its >, quoted literals
   skipped as units."
  (loop for c = (%peek parser)
        do (cond
             ((eq c :eof)
              (%fail parser 'xml-well-formed-error "unterminated declaration in DTD"))
             ((or (char= c #\") (char= c #\')) (%skip-dtd-literal parser))
             ((char= c #\>) (%next parser) (return))
             (t (%next parser)))))

(defun %scan-internal-dtd (parser)
  "After [: the internal subset up to ], read construct by construct
   (xml-protocol#32): comments to -->, PIs to ?>, declarations to > with
   quoted literals as units, parameter-entity references, white space.
   Quotes mean nothing outside a declaration; anything else signals."
  (loop
    (%skip-ws parser)
    (let ((c (%peek parser)))
      (cond
        ((eq c :eof)
         (%fail parser 'xml-well-formed-error "unterminated DTD"))
        ((char= c #\])
         (%next parser)
         (return))
        ((char= c #\%)
         (%next parser)
         (%read-name parser)
         (unless (eql (%next parser) #\;)
           (%fail parser 'xml-well-formed-error "unterminated parameter-entity reference")))
        ((char= c #\<)
         (%next parser)
         (cond
           ((%match parser "?")
            (%read-pi-body parser))
           ((%match parser "!")
            (cond
              ((%looking-at parser "--")
               (%next parser) (%next parser)
               (%read-comment parser))
              ((%match parser "ENTITY")
               (%skip-ws parser)
               (when (eql (%peek parser) #\%)
                 (%next parser) (%skip-ws parser))
               (when (%name-start-p (%peek parser))
                 (%read-name parser))
               (%skip-ws parser)
               (when (or (%match parser "SYSTEM") (%match parser "PUBLIC"))
                 (restart-case
                     (%fail parser 'xml-entity-error "external entity declaration")
                   (continue () :report "Skip the external entity" nil)))
               (%skip-markup-decl parser))
              (t (%skip-markup-decl parser))))
           (t (%fail parser 'xml-well-formed-error "malformed markup in DTD"))))
        (t
         (%fail parser 'xml-well-formed-error
                (format nil "unexpected ~S in DTD" c)))))))

(defun %read-doctype (parser)
  ;; caller consumed "<!"
  (loop for ch across "DOCTYPE"
        unless (eql (%next parser) ch)
          do (%fail parser 'xml-well-formed-error "expected <!DOCTYPE"))
  (%skip-ws parser)
  (let ((name (%read-name parser))
        (public nil)
        (system nil))
    (%skip-ws parser)
    (flet ((lit (s)
             (loop for ch across s
                   always (eql (%peek parser) ch)
                   do (%next parser))))
      (cond
        ((lit "PUBLIC")
         (%skip-ws parser) (setf public (%read-quoted parser))
         (%skip-ws parser) (setf system (%read-quoted parser)))
        ((lit "SYSTEM")
         (%skip-ws parser) (setf system (%read-quoted parser)))))
    (when system
      (restart-case
          (%fail parser 'xml-external-dtd-refused "external DTD subset is not fetched")
        (continue () :report "Record identifiers and continue" nil)))
    (%skip-ws parser)
    (when (eql (%peek parser) #\[)
      (%next parser)
      (%scan-internal-dtd parser))
    (%skip-ws parser)
    (unless (eql (%next parser) #\>)
      (%fail parser 'xml-well-formed-error "expected '>' after DOCTYPE"))
    (make-instance 'xml-doctype :name name :public-id public :system-id system)))

(defun %read-pi-body (parser)
  ;; caller consumed "<?"
  (let ((target (%read-name parser)))
    (when (string-equal target "xml")
      (%fail parser 'xml-well-formed-error "XML declaration is only allowed at the start"))
    (%skip-ws parser)
    (make-instance 'xml-pi :target target :data (%read-until parser "?>"))))

(defun %version-num-p (version)
  "VersionNum of XML 1.0 (production [26]): 1. and digits."
  (and (stringp version)
       (> (length version) 2)
       (string= "1." version :end2 2)
       (every #'digit-char-p (subseq version 2))))

(defun %enc-name-p (name)
  "EncName of XML 1.0 (production [81])."
  (and (stringp name)
       (plusp (length name))
       (let ((c (char name 0))) (or (char<= #\a c #\z) (char<= #\A c #\Z)))
       (every (lambda (c)
                (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
                    (find c "._-")))
              name)))

(defun %read-xmldecl (parser)
  ;; at "<?xml" already consumed "<?" and name xml? handled in dispatch
  (let ((attrs (%read-attrs parser))
        (version "1.0") (encoding "UTF-8") (standalone nil))
    (%skip-ws parser)
    (unless (and (eql (%next parser) #\?) (eql (%next parser) #\>))
      (%fail parser 'xml-well-formed-error "unterminated XML declaration"))
    (dolist (pair attrs)
      (let ((value (cdr pair)))
        (cond
          ((string= (car pair) "version")
           (unless (%version-num-p value)
             (%fail parser 'xml-well-formed-error
                    (format nil "bad version ~S in XML declaration" value)))
           (setf version value))
          ((string= (car pair) "encoding")
           (unless (%enc-name-p value)
             (%fail parser 'xml-well-formed-error
                    (format nil "bad encoding name ~S in XML declaration" value)))
           (setf encoding value))
          ((string= (car pair) "standalone")
           (unless (member value '("yes" "no") :test #'string=)
             (%fail parser 'xml-well-formed-error
                    (format nil "bad standalone ~S in XML declaration" value)))
           (setf standalone (string= value "yes"))))))
    (values version encoding standalone)))

(defun %read-comment (parser)
  ;; caller consumed "<!--"
  (let ((data (%read-until parser "-->")))
    (when (or (search "--" data)
              (and (plusp (length data)) (char= #\- (char data (1- (length data))))))
      (%fail parser 'xml-well-formed-error "comment must not contain '--' or end with '-'"))
    (make-instance 'xml-comment :data data)))

(defun %read-cdata (parser)
  ;; caller consumed "<![CDATA["
  (make-instance 'xml-cdata :data (%read-until parser "]]>")))

(defun %read-start-tag (parser)
  ;; caller consumed "<" and next is a name start
  (let ((qname (%read-name parser))
        (raw-attrs (%read-attrs parser)))
    (%skip-ws parser)
    (let ((empty (eql (%peek parser) #\/)))
      (when empty (%next parser))
      (unless (eql (%next parser) #\>)
        (%fail parser 'xml-well-formed-error "malformed start tag"))
      (%push-ns parser raw-attrs)
      (multiple-value-bind (prefix local uri) (%resolve-name parser qname)
        (multiple-value-bind (attrs decls) (%attrs-from-alist parser raw-attrs)
          (%unique-attrs parser attrs)
          (let ((max (%max-depth parser))
                (depth (1+ (%depth parser))))
            (when (and max (> depth max))
              (%fail parser 'xml-limit-error
                     (format nil "element depth ~A exceeds max-depth ~A" depth max)))
            (setf (%depth parser) depth)
            (push (list qname local uri empty) (%stack parser))
            (values (make-instance 'xml-element
                                   :prefix prefix :local-name local
                                   :namespace-uri uri
                                   :attributes attrs
                                   :namespace-decls decls)
                    empty)))))))

(defun %read-end-tag (parser)
  ;; caller consumed "</"
  (let ((qname (%read-name parser)))
    (%skip-ws parser)
    (unless (eql (%next parser) #\>)
      (%fail parser 'xml-well-formed-error "expected '>' in end tag"))
    (let ((top (pop (%stack parser))))
      (unless top
        (%fail parser 'xml-well-formed-error
               (format nil "unmatched end tag ~S" qname)))
      (destructuring-bind (start-qname start-local start-uri empty) top
        (declare (ignore empty))
        (multiple-value-bind (prefix local uri) (%resolve-name parser qname)
          (unless (and (string= local start-local) (equal uri start-uri))
            (%fail parser 'xml-well-formed-error
                   (format nil "end tag ~S vs ~S" qname start-qname)))
          (decf (%depth parser))
          (%pop-ns parser)
          (make-instance 'xml-element
                         :prefix prefix :local-name local :namespace-uri uri))))))

(defun %read-text (parser)
  (let ((acc (%make-acc)))
    (loop for c = (%peek parser)
          until (or (eq c :eof) (char= c #\<))
          do (if (char= c #\&)
                 (%acc-append parser acc (%read-entity parser))
                 (%acc-push parser acc (%next parser))))
    (make-instance 'xml-text :data (%acc-string acc))))

(defun %match (parser string)
  (loop for ch across string
        always (eql (%peek parser) ch)
        do (%next parser)))

(defun %ensure-buf (parser n)
  (loop while (< (length (%buf parser)) n)
        do (let ((c (%read-in parser)))
             (setf (%buf parser) (append (%buf parser) (list c)))
             (when (eq c :eof) (return)))))

(defun %looking-at (parser string)
  (%ensure-buf parser (length string))
  (loop for i from 0 below (length string)
        for c in (%buf parser)
        always (eql c (char string i))))

(defun %emit-start-doc (parser &optional version encoding standalone)
  (setf (%emitted-start-doc parser) t
        (%phase parser) :misc)
  (values :start-document
          (make-xml-document :version (or version "1.0")
                             :encoding (or encoding "UTF-8")
                             :standalone standalone)))

(defun %consume-lt (parser)
  (unless (eql (%next parser) #\<)
    (%fail parser 'xml-well-formed-error "expected '<'")))

(defun %parse-markup (parser)
  "Stream is at '<'."
  (%consume-lt parser)
  (let ((c (%peek parser)))
    (cond
      ((eq c :eof)
       (%fail parser 'xml-well-formed-error "truncated markup"))
      ((char= c #\/)
       (%next parser)
       (values :end-element (%read-end-tag parser)))
      ((char= c #\?)
       (%next parser)
       (let ((target (%read-name parser)))
         (cond
           ((and (string-equal target "xml") (not (%emitted-start-doc parser)))
            (multiple-value-bind (v e s) (%read-xmldecl parser)
              (%emit-start-doc parser v e s)))
           ((string-equal target "xml")
            (%fail parser 'xml-well-formed-error
                   "XML declaration is only allowed at the start"))
           (t
            (%skip-ws parser)
            (values :processing-instruction
                    (make-instance 'xml-pi :target target
                                   :data (%read-until parser "?>")))))))
      ((char= c #\!)
       (%next parser)
       (cond
         ((%match parser "--")
          (values :comment (%read-comment parser)))
         ((%match parser "[CDATA[")
          (unless (%stack parser)
            (%fail parser 'xml-well-formed-error "CDATA outside root"))
          (values :characters (%read-cdata parser)))
         ((%match parser "DOCTYPE")
          (progn
            (cond
              ((%stack parser)
               (%fail parser 'xml-well-formed-error "DOCTYPE inside element"))
              ((%root-seen parser)
               (%fail parser 'xml-well-formed-error "DOCTYPE after the root element"))
              ((%doctype-seen parser)
               (%fail parser 'xml-well-formed-error "second DOCTYPE")))
            (setf (%doctype-seen parser) t))
          ;; %read-doctype expects to read DOCTYPE itself — we already consumed it
          (%skip-ws parser)
          (let ((name (%read-name parser))
                (public nil) (system nil))
            (%skip-ws parser)
            (cond
              ((%match parser "PUBLIC")
               (%skip-ws parser) (setf public (%read-quoted parser))
               (%skip-ws parser) (setf system (%read-quoted parser)))
              ((%match parser "SYSTEM")
               (%skip-ws parser) (setf system (%read-quoted parser))))
            (when system
              (restart-case
                  (%fail parser 'xml-external-dtd-refused "external DTD subset is not fetched")
                (continue () :report "Record identifiers and continue" nil)))
            (%skip-ws parser)
            (when (eql (%peek parser) #\[)
              (%next parser)
              (%scan-internal-dtd parser))
            (%skip-ws parser)
            (unless (eql (%next parser) #\>)
              (%fail parser 'xml-well-formed-error "expected '>' after DOCTYPE"))
            (values :dtd (make-instance 'xml-doctype
                                        :name name :public-id public :system-id system))))
         (t (%fail parser 'xml-well-formed-error "malformed '<!' markup"))))
      (t
       (progn
         (when (null (%stack parser))
           (when (%root-seen parser)
             (%fail parser 'xml-well-formed-error "second root element"))
           (setf (%root-seen parser) t))
         (multiple-value-bind (el empty) (%read-start-tag parser)
           (when empty
             (setf (%pending parser)
                   (append (%pending parser)
                           (list (cons :end-element (%read-end-tag-empty parser el))))))
           (values :start-element el)))))))

(defun %read-end-tag-empty (parser el)
  (let ((top (pop (%stack parser))))
    (declare (ignore top))
    (decf (%depth parser))
    (%pop-ns parser)
    (make-instance 'xml-element
                   :prefix (xml-element-prefix el)
                   :local-name (xml-element-local-name el)
                   :namespace-uri (xml-element-namespace-uri el))))

(defun %next-event (parser)
  (when (%pending parser)
    (let ((pair (pop (%pending parser))))
      (return-from %next-event (values (car pair) (cdr pair)))))
  (when (eq (%phase parser) :done)
    (return-from %next-event (values nil nil)))
  (unless (%emitted-start-doc parser)
    (%skip-ws parser)
    (if (and (%looking-at parser "<?xml")
             (progn (%ensure-buf parser 6)
                    (let ((c (nth 5 (%buf parser))))
                      (or (%whitespace-p c) (eql c #\?)))))
        (return-from %next-event (%parse-markup parser))
        (return-from %next-event (%emit-start-doc parser))))
  (when (null (%stack parser))
    (%skip-ws parser))
  (cond
    ((%eof-p parser)
     (cond
       ((%stack parser)
        (%fail parser 'xml-well-formed-error "unclosed element"))
       ((not (%root-seen parser))
        (%fail parser 'xml-well-formed-error "no root element")))
     (setf (%phase parser) :done)
     (values :end-document nil))
    ((eql (%peek parser) #\<)
     (%parse-markup parser))
    ((null (%stack parser))
     (%fail parser 'xml-well-formed-error "text outside root element"))
    (t
     (values :characters (%read-text parser)))))

(defun %utf-8-error-offset (octets)
  "Index of the first octet in OCTETS that does not start a well-formed UTF-8
   sequence, or NIL when all of them do."
  (let ((n (length octets)) (i 0))
    (loop while (< i n)
          do (let ((len (encoding-protocol:utf-8-sequence-length octets i n)))
               (when (zerop len) (return-from %utf-8-error-offset i))
               (incf i len)))
    nil))

(defun %decode-utf-8 (octets)
  "OCTETS as a string (strict UTF-8). Bad UTF-8 signals XML-ENCODING-ERROR
   with the octet offset and the line / column of the text before it."
  (handler-case (encoding-protocol:decode-utf-8-strict octets)
    (encoding-protocol:encoding-decode-error ()
      (let* ((offset (or (%utf-8-error-offset octets) (length octets)))
             (before (encoding-protocol:decode-utf-8-strict octets :end offset))
             (nl (position #\Newline before :from-end t)))
        (error 'xml-encoding-error
               :message "invalid UTF-8"
               :offset offset
               :line (1+ (count #\Newline before))
               :column (if nl (- (length before) nl 1) (length before)))))))

(defun %read-file-octets (pathname)
  (with-open-file (in pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (subseq octets 0 (read-sequence octets in)))))

(defun %skip-byte-order-mark (stream)
  "Consume one leading U+FEFF from STREAM (XML 1.0 §4.3.3, F.1)."
  (when (eql (peek-char nil stream nil nil) (code-char #xFEFF))
    (read-char stream))
  stream)

(defun %octets-start-with (octets prefix)
  (let ((n (length prefix)))
    (and (>= (length octets) n)
         (every #'= prefix (subseq octets 0 n)))))

(defun %sniff-encoding (octets)
  "XML 1.0 Appendix F.1 on the first octets: (values FAMILY BOM-LENGTH).
   FAMILY is :UTF-8 (UTF-8 BOM), :UTF-16LE, :UTF-16BE, :UTF-32LE, :UTF-32BE
   (their BOM, or \"<\" / \"<?\" in that encoding), or :ASCII: an
   ASCII-compatible encoding the XML declaration names (UTF-8 when none)."
  (loop for (prefix family bom) in
        '((#(#xEF #xBB #xBF) :utf-8 3)
          (#(#x00 #x00 #xFE #xFF) :utf-32be 4)
          (#(#xFF #xFE #x00 #x00) :utf-32le 4)
          (#(#xFE #xFF) :utf-16be 2)
          (#(#xFF #xFE) :utf-16le 2)
          (#(#x00 #x00 #x00 #x3C) :utf-32be 0)
          (#(#x3C #x00 #x00 #x00) :utf-32le 0)
          (#(#x00 #x3C #x00 #x3F) :utf-16be 0)
          (#(#x3C #x00 #x3F #x00) :utf-16le 0))
        when (%octets-start-with octets prefix)
          do (return (values family bom))
        finally (return (values :ascii 0))))

(defun %declared-encoding (prefix)
  "The encoding name in the XML declaration that starts string PREFIX, or NIL."
  (when (and (>= (length prefix) 6)
             (string= "<?xml" prefix :end2 5)
             (member (char prefix 5) '(#\Space #\Tab #\Return #\Newline)))
    (let* ((end (or (search "?>" prefix) (length prefix)))
           (key (search "encoding" prefix :end2 end))
           (eq (and key (position #\= prefix :start (+ key 8) :end end)))
           (open (and eq (position-if (lambda (c) (member c '(#\" #\')))
                                      prefix :start eq :end end)))
           (close (and open (position (char prefix open) prefix
                                      :start (1+ open) :end end))))
      (and close (subseq prefix (1+ open) close)))))

(defun %declaration-prefix (octets family bom)
  "The first characters of OCTETS after the BOM, enough to hold an XML
   declaration, decoded by FAMILY (ASCII-compatible: one octet per character)."
  (let* ((unit (case family ((:utf-16le :utf-16be) 2) ((:utf-32le :utf-32be) 4) (t 1)))
         (end (min (length octets) (+ bom (* unit 256))))
         (end (- end (mod (- end bom) unit))))
    (if (= unit 1)
        (map 'string #'code-char (subseq octets bom end))
        (handler-case (encoding-protocol:decode-octets (subseq octets bom end)
                                                       :encoding family)
          (encoding-protocol:encoding-error () "")))))

(defun %encoding-matches-family-p (encoding family)
  "True when declared ENCODING (canonical keyword) may name an entity whose
   octets show FAMILY (XML 1.0 §4.3.3)."
  (let ((wide '(:utf-16 :utf-16le :utf-16be :utf-32 :utf-32le :utf-32be :ucs-2)))
    (case family
      (:utf-8 (eq encoding :utf-8))
      ((:utf-16le :utf-16be) (member encoding (list :utf-16 family)))
      ((:utf-32le :utf-32be) (member encoding (list :utf-32 family)))
      (t (not (member encoding wide))))))

(defun %find-encoding (name)
  "Canonical keyword for encoding NAME (string or keyword), or NIL."
  (handler-case (values (encoding-protocol:find-encoding name))
    (encoding-protocol:encoding-error () nil)))

(defun %choose-encoding (family declared)
  "The encoding to decode with: FAMILY from the BOM / first octets and the
   DECLARED name (or NIL). An unknown name or one that contradicts FAMILY
   signals XML-ENCODING-ERROR. Restarts: USE-VALUE decodes with another
   encoding; CONTINUE (contradiction only) trusts FAMILY."
  (let ((default (if (eq family :ascii) :utf-8 family)))
    (if (null declared)
        default
        (let ((encoding (%find-encoding declared)))
          (cond
            ((null encoding)
             (restart-case
                 (error 'xml-encoding-error
                        :message (format nil "unknown encoding ~S" declared))
               (use-value (value)
                 :report "Decode with another encoding"
                 (%choose-encoding :ascii (string value)))))
            ((%encoding-matches-family-p encoding family)
             (if (member family '(:ascii :utf-8)) encoding family))
            (t
             (restart-case
                 (error 'xml-encoding-error
                        :message (format nil "declared encoding ~S contradicts the ~A ~A"
                                         declared family
                                         (if (eq family :ascii) "octets" "input")))
               (continue ()
                 :report (lambda (s) (format s "Decode as ~A" default))
                 default)
               (use-value (value)
                 :report "Decode with another encoding"
                 (or (%find-encoding value)
                     (%choose-encoding :ascii (string value)))))))))))

(defun %decode-octets (octets)
  "OCTETS as a string: encoding from the BOM and XML declaration (XML 1.0
   §4.3.3, Appendix F). The BOM stays for UTF-8 (the reader skips U+FEFF) so
   error offsets count every octet."
  (multiple-value-bind (family bom) (%sniff-encoding octets)
    (let ((encoding (%choose-encoding
                     family (%declared-encoding (%declaration-prefix octets family bom)))))
      (if (eq encoding :utf-8)
          (%decode-utf-8 octets)
          (handler-case (encoding-protocol:decode-octets
                         (subseq octets bom)
                         :encoding encoding :strict t)
            (encoding-protocol:encoding-error ()
              (error 'xml-encoding-error
                     :message (format nil "invalid ~A input" encoding))))))))

(defun %open-source (source)
  (flet ((from-string (string)
           (let ((s (make-string-input-stream string)))
             (values (%skip-byte-order-mark s) (lambda () (close s))))))
    (etypecase source
      (stream (values (%skip-byte-order-mark source) (constantly nil)))
      (string (from-string source))
      (pathname (from-string (%decode-octets (%read-file-octets source))))
      ((vector (unsigned-byte 8)) (from-string (%decode-octets source))))))

(defun make-native-parser (source &key max-depth max-string-length backend)
  "A pull parser on SOURCE. MAX-DEPTH NIL means *DEFAULT-MAX-DEPTH*."
  (multiple-value-bind (in close) (%open-source source)
    (let ((p (make-instance 'native-event-parser
                            :backend backend
                            :source source
                            :in in
                            :close close
                            :max-depth (or max-depth *default-max-depth*)
                            :max-string-length max-string-length)))
      (%init-ns p)
      p)))

(defun %build-element (parser start)
  (let ((kids '()))
    (loop
      (multiple-value-bind (ev val) (%next-event parser)
        (cond
          ((null ev)
           (%fail parser 'xml-well-formed-error "unclosed element"))
          ((eq ev :end-element)
           (setf (xml-element-children start) (nreverse kids))
           (return start))
          ((eq ev :start-element)
           (push (%build-element parser val) kids))
          ((eq ev :characters)
           (push val kids))
          ((eq ev :comment)
           (push val kids))
          ((eq ev :processing-instruction)
           (push val kids))
          (t
           (%fail parser 'xml-well-formed-error
                  (format nil "unexpected ~S inside element" ev))))))))

(defun parse-document-from (parser)
  (let ((doc nil)
        (kids '()))
    (loop
      (multiple-value-bind (ev val) (%next-event parser)
        (cond
          ((null ev)
           (unless doc
             (%fail parser 'xml-well-formed-error "empty document"))
           (setf (xml-document-children doc) (nreverse kids))
           (return doc))
          ((eq ev :start-document)
           (setf doc val))
          ((eq ev :end-document)
           (unless doc (setf doc (make-xml-document)))
           (setf (xml-document-children doc) (nreverse kids))
           (return doc))
          ((eq ev :start-element)
           (push (%build-element parser val) kids))
          ((or (eq ev :comment) (eq ev :processing-instruction) (eq ev :dtd)
               (eq ev :characters))
           (push val kids))
          (t
           (%fail parser 'xml-well-formed-error
                  (format nil "unexpected ~S at document level" ev))))))))
