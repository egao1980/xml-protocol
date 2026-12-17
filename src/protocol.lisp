(in-package #:xml-protocol)

(defgeneric backend-encode (backend value &key stream pretty declaration)
  (:documentation "Encode VALUE (xml-document or xml-element) to a string, or STREAM."))

(defgeneric backend-decode (backend source &key max-depth max-string-length)
  (:documentation "Decode SOURCE (string, octets, stream, pathname) to xml-document.
   MAX-DEPTH (NIL: *DEFAULT-MAX-DEPTH*) and MAX-STRING-LENGTH (NIL: none)
   bound the input; past them the backend signals XML-LIMIT-ERROR."))

(defun encode (value &key stream pretty (declaration t))
  "Encode VALUE via *XML-BACKEND*. Returns a string unless STREAM is given.
   PRETTY indents elements that hold only elements; text is never changed."
  (unless *xml-backend*
    (error 'xml-encode-error :message "*xml-backend* is unbound — load xml-backend-native"))
  (backend-encode *xml-backend* value :stream stream :pretty pretty :declaration declaration))

(defun decode (source &key max-depth max-string-length)
  "Decode SOURCE via *XML-BACKEND* → xml-document. MAX-DEPTH defaults to
   *DEFAULT-MAX-DEPTH*; MAX-STRING-LENGTH to no limit. Past either:
   XML-LIMIT-ERROR."
  (unless *xml-backend*
    (error 'xml-parse-error :message "*xml-backend* is unbound — load xml-backend-native"))
  (backend-decode *xml-backend* source
                  :max-depth max-depth :max-string-length max-string-length))

(defun encode-to-octets (value &key pretty (declaration t))
  "VALUE as UTF-8 octets. The declaration names UTF-8, whatever encoding a
   decoded document was read from; VALUE itself is not changed."
  (encoding-protocol:encode-to-octets
   (encode (if (and (xml-document-p value)
                    (not (equalp (xml-document-encoding value) "UTF-8")))
               (make-xml-document :version (xml-document-version value)
                                  :encoding "UTF-8"
                                  :standalone (xml-document-standalone value)
                                  :children (xml-document-children value))
               value)
           :pretty pretty :declaration declaration)
   :encoding :utf-8))

(defun decode-octets (octets &key max-depth max-string-length)
  (decode octets :max-depth max-depth :max-string-length max-string-length))

(defun install-http-xml-hooks ()
  "If http-protocol is loaded, bind application/xml serdes. No-op when absent."
  (let ((pkg (find-package :http-protocol)))
    (unless pkg
      (return-from install-http-xml-hooks nil))
    (let ((ser (find-symbol "*DATA-SERIALIZERS*" pkg))
          (des (find-symbol "*DATA-DESERIALIZERS*" pkg)))
      (when (and ser (boundp ser))
        (setf (symbol-value ser)
              (acons :xml #'encode
                     (remove :xml (symbol-value ser) :key #'car))))
      (when (and des (boundp des))
        (setf (symbol-value des)
              (acons :xml #'decode
                     (remove :xml (symbol-value des) :key #'car)))))
    t))
