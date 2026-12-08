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
(define-condition xml-well-formed-error (xml-parse-error) ())
(define-condition xml-namespace-error (xml-parse-error) ())
(define-condition xml-entity-error (xml-parse-error) ())
(define-condition xml-limit-error (xml-parse-error) ())

(defclass xml-backend () ()
  (:documentation "Base class for xml-protocol backends."))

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
