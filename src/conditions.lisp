(in-package #:xml-protocol)

(define-condition xml-error (error)
  ((message :initarg :message :reader xml-error-message :initform nil)
   (line :initarg :line :reader xml-error-line :initform nil)
   (column :initarg :column :reader xml-error-column :initform nil))
  (:report (lambda (c s)
             (format s "XML error~@[: ~A~]~@[ at ~A:~A~]"
                     (xml-error-message c)
                     (xml-error-line c)
                     (xml-error-column c)))))

(define-condition xml-parse-error (xml-error) ())
(define-condition xml-encode-error (xml-error) ())

(define-condition xml-illegal-character-error (xml-encode-error)
  ((character :initarg :character :reader xml-illegal-character :initform nil)
   (position :initarg :position :reader xml-illegal-character-position :initform nil))
  (:report (lambda (c s)
             (format s "XML 1.0 forbids U+~4,'0X~@[ at index ~D~] (restarts: continue drops it, use-value writes a replacement)"
                     (and (xml-illegal-character c) (char-code (xml-illegal-character c)))
                     (xml-illegal-character-position c))))
  (:documentation "Signalled when writing a character outside XML 1.0 Char.
Restarts: CONTINUE drops it; USE-VALUE writes a replacement string or character."))
(define-condition xml-well-formed-error (xml-parse-error) ())
(define-condition xml-namespace-error (xml-parse-error) ())
(define-condition xml-entity-error (xml-parse-error) ())

(define-condition xml-external-dtd-refused (xml-entity-error) ())
(define-condition xml-limit-error (xml-parse-error) ())

(define-condition xml-encoding-error (xml-parse-error)
  ((offset :initarg :offset :reader xml-encoding-error-offset :initform nil))
  (:report (lambda (c s)
             (format s "XML error~@[: ~A~]~@[ at octet ~D~]~@[ (line ~A~]~@[, column ~A)~]"
                     (xml-error-message c)
                     (xml-encoding-error-offset c)
                     (xml-error-line c)
                     (xml-error-column c))))
  (:documentation "Input octets cannot be decoded: bad UTF-8 (OFFSET is the index of the
first bad octet; LINE and COLUMN count the text decoded before it), bad octets
for another encoding, an unknown declared encoding, or a declared encoding that
contradicts the byte order mark (XML 1.0 4.3.3). The last two offer USE-VALUE
(an encoding name to decode with); a contradiction also offers CONTINUE (trust
the byte order mark)."))

(defclass xml-backend () ()
  (:documentation "Base class for xml-protocol backends."))

(defvar *xml-backend* nil
  "Current XML backend object. Defined here, before events.lisp reads it.")

(defvar *default-max-depth* 512
  "Element depth limit when a parser gets no :max-depth (or NIL). Deeper
   input signals XML-LIMIT-ERROR. Bind to NIL to lift the limit.")

;;; --- XPath 1.0 ----------------------------------------------------------------

(define-condition xpath-error (xml-error)
  ((expression :initarg :expression :reader xpath-error-expression :initform nil))
  (:report (lambda (c s)
             (format s "XPath error~@[: ~A~]~@[ in ~S~]"
                     (xml-error-message c)
                     (xpath-error-expression c)))))

(define-condition xpath-syntax-error (xpath-error)
  ((position :initarg :position :reader xpath-error-position :initform nil))
  (:report (lambda (c s)
             (format s "XPath syntax error~@[: ~A~]~@[ at ~D~]~@[ in ~S~]"
                     (xml-error-message c)
                     (xpath-error-position c)
                     (xpath-error-expression c)))))

(define-condition xpath-type-error (xpath-error) ())

(define-condition xpath-unbound-variable (xpath-error)
  ((name :initarg :name :reader xpath-error-name :initform nil)))

(define-condition xpath-unbound-prefix (xpath-error)
  ((prefix :initarg :prefix :reader xpath-error-prefix :initform nil)))

(define-condition xpath-unknown-function (xpath-error)
  ((name :initarg :name :reader xpath-error-name :initform nil)))
