(in-package #:xml-backend-native)

(defun %write-indent (stream n)
  (dotimes (i n)
    (write-string "  " stream)))

(defun %encode-fail (control &rest args)
  (error 'xml-encode-error :message (apply #'format nil control args)))

(defun %checked-name (name what)
  "NAME when it is an XML Name, else XML-ENCODE-ERROR: a name is written
   as it is, so it must not hold markup."
  (unless (xml-name-p name)
    (%encode-fail "~A ~S is not an XML name" what name))
  name)

(defun %checked-comment (data)
  (when (or (search "--" data)
            (and (plusp (length data)) (char= #\- (char data (1- (length data))))))
    (%encode-fail "comment ~S holds -- or ends with -" data))
  data)

(defun %checked-pi-target (target)
  (%checked-name target "PI target")
  (when (string-equal target "xml")
    (%encode-fail "PI target ~S is reserved" target))
  target)

(defun %checked-pi-data (data)
  (when (search "?>" data)
    (%encode-fail "PI data ~S holds ?>" data))
  data)

(defun %write-cdata (data stream)
  "DATA as CDATA sections: each ]]> is split over two sections."
  (write-string "<![CDATA[" stream)
  (loop with start = 0
        for hit = (search "]]>" data :start2 start)
        do (write-string data stream :start start :end (if hit (+ hit 2) (length data)))
           (if hit
               (progn (write-string "]]><![CDATA[" stream)
                 (setf start (+ hit 2)))
               (return)))
  (write-string "]]>" stream))

(defun %pubid-char-p (c)
  "PubidChar of XML 1.0 (production [13])."
  (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
      (find c " -'()+,./:=?;!*#@$_%")
      (member (char-code c) '(#xA #xD))))

(defun %write-system-literal (id stream)
  "ID quoted with \" or, when it holds \", with '; both is XML-ENCODE-ERROR."
  (let ((q (cond ((not (find #\" id)) #\")
                 ((not (find #\' id)) #\')
                 (t (%encode-fail "system id ~S holds both quote characters" id)))))
    (write-char q stream)
    (write-string id stream)
    (write-char q stream)))

(defun %write-doctype (node stream)
  (let ((public (xml-doctype-public-id node))
        (system (xml-doctype-system-id node)))
    (write-string "<!DOCTYPE " stream)
    (write-string (%checked-name (xml-doctype-name node) "DOCTYPE name") stream)
    (cond
      (public
       (unless (every #'%pubid-char-p public)
         (%encode-fail "public id ~S holds a character outside PubidChar" public))
       (unless system
         (%encode-fail "public id ~S needs a system id" public))
       (write-string " PUBLIC \"" stream)
       (write-string public stream)
       (write-string "\" " stream)
       (%write-system-literal system stream))
      (system
       (write-string " SYSTEM " stream)
       (%write-system-literal system stream)))
    (write-string ">" stream)))

(defun %mixed-content-p (kids)
  "True when KIDS hold text or CDATA: then indenting would change the text."
  (some (lambda (k) (or (stringp k) (xml-text-p k) (xml-cdata-p k))) kids))

(defun %write-attrs (stream attrs)
  (dolist (a attrs)
    (write-char #\Space stream)
    (write-string (%checked-name (xml-qname a) "attribute name") stream)
    (write-string "=\"" stream)
    (write-string (xml-escape (xml-attribute-value a) :attr t) stream)
    (write-char #\" stream)))

(defun %write-element (el stream pretty indent)
  "With PRETTY, EL goes on its own line; its children are indented only when
   none of them is text or CDATA, so text is written as it is."
  (let* ((qname (%checked-name (xml-qname el) "element name"))
         (kids (xml-element-children el))
         (inner (and pretty (not (%mixed-content-p kids)))))
    (when pretty (%write-indent stream indent))
    (write-char #\< stream)
    (write-string qname stream)
    (%write-attrs stream (xml-element-attributes el))
    (cond
      ((null kids)
       (write-string "/>" stream))
      (t
       (write-char #\> stream)
       (when inner (write-char #\Newline stream))
       (dolist (k kids)
         (%write-node k stream inner (1+ indent)))
       (when inner (%write-indent stream indent))
       (write-string "</" stream)
       (write-string qname stream)
       (write-char #\> stream)))
    (when pretty (write-char #\Newline stream))))

(defun %write-node (node stream pretty indent)
  (cond
    ((xml-element-p node)
     (%write-element node stream pretty indent))
    ((or (xml-text-p node) (stringp node) (xml-cdata-p node))
     ;; Never indented: %write-element turns PRETTY off around text.
     (cond
       ((xml-text-p node) (write-string (xml-escape (xml-text-data node)) stream))
       ((stringp node) (write-string (xml-escape node) stream))
       (t (%write-cdata (xml-cdata-data node) stream))))
    (t
     (when pretty (%write-indent stream indent))
     (cond
       ((xml-comment-p node)
        (write-string "<!--" stream)
        (write-string (%checked-comment (xml-comment-data node)) stream)
        (write-string "-->" stream))
       ((xml-pi-p node)
        (write-string "<?" stream)
        (write-string (%checked-pi-target (xml-pi-target node)) stream)
        (when (plusp (length (xml-pi-data node)))
          (write-char #\Space stream)
          (write-string (%checked-pi-data (xml-pi-data node)) stream))
        (write-string "?>" stream))
       ((xml-doctype-p node)
        (%write-doctype node stream))
       (t (%encode-fail "cannot encode ~S" (type-of node))))
     (when pretty (write-char #\Newline stream)))))

(defun write-xml (value stream &key pretty (declaration t))
  (let ((doc (cond
               ((xml-document-p value) value)
               ((xml-element-p value)
                (make-xml-document :children (list value)))
               (t (%encode-fail "cannot encode ~S" (type-of value))))))
    (when declaration
      (let ((version (or (xml-document-version doc) "1.0"))
            (encoding (or (xml-document-encoding doc) "UTF-8")))
        (unless (%version-num-p version)
          (%encode-fail "version ~S is not an XML version number" version))
        (unless (%enc-name-p encoding)
          (%encode-fail "encoding ~S is not an encoding name" encoding))
        (format stream "<?xml version=\"~A\" encoding=\"~A\"~@[ standalone=\"yes\"~]?>"
                version encoding (xml-document-standalone doc)))
      (write-char #\Newline stream))
    (dolist (c (xml-document-children doc))
      (%write-node c stream pretty 0))
    (values)))

(defclass native-event-writer (xml-event-writer)
  ((pretty :initarg :pretty :reader %writer-pretty)
   (declaration :initarg :declaration :reader %writer-declaration)
   (started :initform nil :accessor %writer-started)
   ;; Open elements, innermost first: (element mixed-p has-children-p).
   ;; A mixed element (text seen in it or in an outer element) is written
   ;; without indentation, so pretty printing never changes text.
   (stack :initform nil :accessor %writer-stack)
   (wrote :initform nil :accessor %writer-wrote)
   (line-start :initform t :accessor %writer-line-start)))

(defun %ensure-decl (writer)
  (unless (%writer-started writer)
    (setf (%writer-started writer) t)
    (when (%writer-declaration writer)
      (write-string "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                    (event-writer-stream writer))
      (write-char #\Newline (event-writer-stream writer))
      (setf (%writer-wrote writer) t
            (%writer-line-start writer) t))))

(defun %writer-inline-p (writer)
  "True when WRITER writes without indentation here: PRETTY is off or the
   innermost open element is mixed."
  (or (not (%writer-pretty writer))
      (second (first (%writer-stack writer)))))

(defun %writer-child (writer)
  "Before something is written inside the innermost open element."
  (%ensure-decl writer)
  (let ((frame (first (%writer-stack writer))))
    (when frame (setf (third frame) t))))

(defun %writer-break (writer)
  "Before a tag, comment, PI or DOCTYPE: in pretty mode outside mixed
   content, start a line and indent it. A newline is only ever written
   before markup, never after it, so text that follows is not changed."
  (unless (%writer-inline-p writer)
    (let ((stream (event-writer-stream writer)))
      (when (and (%writer-wrote writer) (not (%writer-line-start writer)))
        (write-char #\Newline stream))
      (%write-indent stream (length (%writer-stack writer))))))

(defun %writer-wrote-markup (writer &optional line-start)
  (setf (%writer-wrote writer) t
        (%writer-line-start writer) line-start))

(defmethod write-event ((writer native-event-writer) event &optional value)
  (let ((stream (event-writer-stream writer)))
    (when (xml-element-p event)
      (%writer-child writer)
      (if (%writer-inline-p writer)
          (progn (%write-element event stream nil 0)
            (%writer-wrote-markup writer))
          (progn (when (and (%writer-wrote writer) (not (%writer-line-start writer)))
                   (write-char #\Newline stream))
            (%write-element event stream t (length (%writer-stack writer)))
            (%writer-wrote-markup writer t)))
      (return-from write-event event))
    (ecase event
      (:start-document
       (%ensure-decl writer))
      (:end-document
       (when (and (%writer-pretty writer) (%writer-wrote writer)
                  (not (%writer-line-start writer)))
         (write-char #\Newline stream)
         (setf (%writer-line-start writer) t))
       (values))
      ((:dtd :comment :processing-instruction)
       (%writer-child writer)
       (%writer-break writer)
       (%write-node (cond
                      ((and (eq event :comment) (not (xml-comment-p value)))
                       (make-instance 'xml-comment :data (princ-to-string value)))
                      (t value))
                    stream nil 0)
       (%writer-wrote-markup writer))
      (:start-element
       (%writer-child writer)
       (%writer-break writer)
       (write-char #\< stream)
       (write-string (%checked-name (xml-qname value) "element name") stream)
       (%write-attrs stream (xml-element-attributes value))
       (write-char #\> stream)
       (%writer-wrote-markup writer)
       (push (list value (%writer-inline-p writer) nil) (%writer-stack writer)))
      (:end-element
       (let* ((frame (pop (%writer-stack writer)))
              (el (if frame (first frame) value)))
         (unless el
           (%encode-fail "end-element with empty stack"))
         (when (and frame (third frame) (not (second frame)) (%writer-pretty writer))
           ;; An element that holds only markup closes on its own line.
           (unless (%writer-line-start writer) (write-char #\Newline stream))
           (%write-indent stream (length (%writer-stack writer))))
         (write-string "</" stream)
         (write-string (%checked-name (xml-qname el) "element name") stream)
         (write-char #\> stream)
         (%writer-wrote-markup writer)))
      (:characters
       (%writer-child writer)
       (let ((frame (first (%writer-stack writer))))
         (when frame (setf (second frame) t)))
       (cond
         ((xml-cdata-p value) (%write-cdata (xml-cdata-data value) stream))
         ((xml-text-p value) (write-string (xml-escape (xml-text-data value)) stream))
         (t (write-string (xml-escape (princ-to-string value)) stream)))
       (%writer-wrote-markup writer))))
  value)
