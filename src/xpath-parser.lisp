(in-package #:xml-protocol)

;;; XPath 1.0 lexer + recursive-descent parser → AST.
;;; Lexical disambiguation per XPath 1.0 §3.7.
;;;
;;; AST:
;;;   (:literal s) (:number d) (:var qname) (:call name args)
;;;   (:or a b) (:and a b) (:= a b) (:!= a b) (:< a b) (:<= a b) (:> a b) (:>= a b)
;;;   (:+ a b) (:- a b) (:* a b) (:div a b) (:mod a b) (:neg a) (:union a b)
;;;   (:filter expr preds)
;;;   (:path start steps)   start = :root | :context | expr
;;;   step = (:step axis test preds)
;;;   test = (:any) (:ns-any uri) (:name uri local) (:type kind) (:pi target)

(defvar *xpath-source* nil "Expression text being compiled (for errors).")

(defun %xpath-syntax (pos fmt &rest args)
  (error 'xpath-syntax-error
         :message (apply #'format nil fmt args)
         :position pos
         :expression *xpath-source*))

(declaim (inline %xp-ws-p))
(defun %xp-ws-p (c)
  (member c '(#\Space #\Tab #\Return #\Newline)))

(defun %xp-name-start-p (c)
  (and c (or (alpha-char-p c) (char= c #\_)
             (> (char-code c) 127))))

(defun %xp-name-char-p (c)
  (and c (or (%xp-name-start-p c) (digit-char-p c)
             (member c '(#\- #\.)))))

(defparameter +xpath-axes+
  '(("ancestor" . :ancestor) ("ancestor-or-self" . :ancestor-or-self)
    ("attribute" . :attribute) ("child" . :child)
    ("descendant" . :descendant) ("descendant-or-self" . :descendant-or-self)
    ("following" . :following) ("following-sibling" . :following-sibling)
    ("namespace" . :namespace) ("parent" . :parent)
    ("preceding" . :preceding) ("preceding-sibling" . :preceding-sibling)
    ("self" . :self)))

(defparameter +xpath-node-types+
  '(("node" . :node) ("text" . :text) ("comment" . :comment)
    ("processing-instruction" . :pi)))

(defun %xpath-tokenize (string)
  "List of (type value pos)."
  (let ((i 0) (n (length string)) (toks '()))
    (labels ((peek (&optional (k 0))
               (let ((j (+ i k))) (and (< j n) (char string j))))
             (emit (type value pos) (push (list type value pos) toks))
             (skip-ws () (loop while (and (< i n) (%xp-ws-p (char string i))) do (incf i)))
             (read-ncname ()
               (let ((start i))
                 (loop while (%xp-name-char-p (peek)) do (incf i))
                 (subseq string start i)))
             (operator-context-p ()
               ;; §3.7: a preceding token that is not @ :: ( [ , or an operator
               (let ((prev (first toks)))
                 (and prev
                      (not (member (first prev)
                                   '(:at :colcol :lparen :lbrack :comma
                                     :and :or :mod :div :mul :slash :dslash :pipe
                                     :plus :minus :eq :neq :lt :le :gt :ge))))))
             (next-non-ws ()
               (let ((j i))
                 (loop while (and (< j n) (%xp-ws-p (char string j))) do (incf j))
                 j)))
      (loop
        (skip-ws)
        (when (>= i n) (return))
        (let ((c (peek)) (pos i))
          (cond
            ((char= c #\() (incf i) (emit :lparen nil pos))
            ((char= c #\)) (incf i) (emit :rparen nil pos))
            ((char= c #\[) (incf i) (emit :lbrack nil pos))
            ((char= c #\]) (incf i) (emit :rbrack nil pos))
            ((char= c #\@) (incf i) (emit :at nil pos))
            ((char= c #\,) (incf i) (emit :comma nil pos))
            ((char= c #\|) (incf i) (emit :pipe nil pos))
            ((char= c #\+) (incf i) (emit :plus nil pos))
            ((char= c #\-) (incf i) (emit :minus nil pos))
            ((char= c #\=) (incf i) (emit :eq nil pos))
            ((and (char= c #\!) (eql (peek 1) #\=)) (incf i 2) (emit :neq nil pos))
            ((char= c #\<)
             (if (eql (peek 1) #\=) (progn (incf i 2) (emit :le nil pos))
                 (progn (incf i) (emit :lt nil pos))))
            ((char= c #\>)
             (if (eql (peek 1) #\=) (progn (incf i 2) (emit :ge nil pos))
                 (progn (incf i) (emit :gt nil pos))))
            ((char= c #\/)
             (if (eql (peek 1) #\/) (progn (incf i 2) (emit :dslash nil pos))
                 (progn (incf i) (emit :slash nil pos))))
            ((and (char= c #\:) (eql (peek 1) #\:)) (incf i 2) (emit :colcol nil pos))
            ((or (char= c #\") (char= c #\'))
             (let ((end (position c string :start (1+ i))))
               (unless end (%xpath-syntax pos "unterminated literal"))
               (emit :literal (subseq string (1+ i) end) pos)
               (setf i (1+ end))))
            ((or (digit-char-p c) (and (char= c #\.) (peek 1) (digit-char-p (peek 1))))
             (let ((start i))
               (loop while (and (peek) (digit-char-p (peek))) do (incf i))
               (when (eql (peek) #\.)
                 (incf i)
                 (loop while (and (peek) (digit-char-p (peek))) do (incf i)))
               (emit :number (%xpath-parse-decimal (subseq string start i)) pos)))
            ((char= c #\.)
             (if (eql (peek 1) #\.) (progn (incf i 2) (emit :dotdot nil pos))
                 (progn (incf i) (emit :dot nil pos))))
            ((char= c #\$)
             (incf i)
             (unless (%xp-name-start-p (peek)) (%xpath-syntax pos "bad variable name"))
             (let ((name (read-ncname)))
               (when (and (eql (peek) #\:) (%xp-name-start-p (peek 1)))
                 (incf i)
                 (setf name (concatenate 'string name ":" (read-ncname))))
               (emit :var name pos)))
            ((char= c #\*)
             (incf i)
             (if (operator-context-p)
                 (emit :mul nil pos)
                 (emit :name-test (cons nil "*") pos)))
            ((%xp-name-start-p c)
             (let ((name (read-ncname)))
               (cond
                 ((operator-context-p)
                  (let ((op (cdr (assoc name '(("and" . :and) ("or" . :or)
                                               ("mod" . :mod) ("div" . :div))
                                        :test #'string=))))
                    (unless op (%xpath-syntax pos "expected operator, got ~S" name))
                    (emit op nil pos)))
                 ((and (eql (peek) #\:) (eql (peek 1) #\:))
                  (let ((axis (cdr (assoc name +xpath-axes+ :test #'string=))))
                    (unless axis (%xpath-syntax pos "unknown axis ~S" name))
                    (emit :axis axis pos)))
                 ((and (eql (peek) #\:) (eql (peek 1) #\*))
                  (incf i 2)
                  (emit :name-test (cons name "*") pos))
                 (t
                  (let ((prefix nil) (local name))
                    (when (and (eql (peek) #\:) (%xp-name-start-p (peek 1)))
                      (incf i)
                      (setf prefix name local (read-ncname)))
                    (let ((j (next-non-ws)))
                      (if (and (< j n) (char= (char string j) #\())
                          (let ((type (and (null prefix)
                                           (cdr (assoc local +xpath-node-types+
                                                       :test #'string=)))))
                            (if type
                                (emit :node-type type pos)
                                (emit :function-name
                                      (if prefix (concatenate 'string prefix ":" local) local)
                                      pos)))
                          (emit :name-test (cons prefix local) pos))))))))
            (t (%xpath-syntax pos "unexpected character ~S" c))))))
    (nreverse toks)))

(defun %xpath-parse-decimal (digits)
  "DIGITS matches [0-9]*(.[0-9]*)? → double-float (correctly rounded by the reader)."
  (let* ((dot (position #\. digits))
         (int (if dot (subseq digits 0 dot) digits))
         (frac (if dot (subseq digits (1+ dot)) ""))
         (text (format nil "~A.~Ad0"
                       (if (zerop (length int)) "0" int)
                       (if (zerop (length frac)) "0" frac))))
    (let ((*read-eval* nil)
          (*read-base* 10))
      (coerce (read-from-string text) 'double-float))))

;;; --- parser -----------------------------------------------------------------

(defvar *xp-tokens*)
(defvar *xp-namespaces*)
(defvar *xp-namespace-table* nil "Caller's namespaces argument (store-value target).")

(defun %storable-table-p (table)
  (and (hash-table-p table)
       (member (hash-table-test table) '(equal equalp))))

(defun %supply-binding (table name condition initargs what)
  "Signal CONDITION (INITARGS) for unbound NAME; return the supplied value.
Restarts: use-value (this run only); store-value (also (setf gethash) NAME
in TABLE, offered when TABLE is an EQUAL / EQUALP hash table)."
  (restart-case (apply #'error condition initargs)
    (use-value (value)
      :report (lambda (s) (format s "Supply ~A." what))
      :interactive (lambda () (list (%read-restart-value what)))
      value)
    (store-value (value)
      :test (lambda (c) (declare (ignore c)) (%storable-table-p table))
      :report (lambda (s) (format s "Supply ~A and store it in the caller's table." what))
      :interactive (lambda () (list (%read-restart-value what)))
      (setf (gethash name table) value))))

(defun %read-restart-value (what)
  (format *query-io* "~&Enter ~A (evaluated): " what)
  (finish-output *query-io*)
  (eval (read *query-io*)))

(defun %tok () (first *xp-tokens*))
(defun %tok-type () (first (%tok)))
(defun %tok-pos () (or (third (%tok)) (length *xpath-source*)))
(defun %advance () (pop *xp-tokens*))

(defun %expect (type what)
  (unless (eq (%tok-type) type)
    (%xpath-syntax (%tok-pos) "expected ~A" what))
  (%advance))

(defun %resolve-prefix (prefix)
  (cond
    ((null prefix) nil)
    ((string= prefix "xml") "http://www.w3.org/XML/1998/namespace")
    (t
     (let ((hit (assoc prefix *xp-namespaces* :test #'string=)))
       (if hit
           (cdr hit)
           ;; Signal once per prefix: the supplied URI is bound for the rest
           ;; of the compile.
           (let ((uri (%supply-binding *xp-namespace-table* prefix
                                       'xpath-unbound-prefix
                                       (list :prefix prefix
                                             :message (format nil "unbound namespace prefix ~S" prefix)
                                             :expression *xpath-source*)
                                       "a namespace URI for the prefix")))
             (push (cons prefix uri) *xp-namespaces*)
             uri))))))

(defun %parse-expr () (%parse-binary 0))

(defparameter +xpath-precedence+
  '((:or) (:and) (:eq :neq) (:lt :le :gt :ge) (:plus :minus) (:mul :div :mod)))

(defun %op-node (type)
  (ecase type
    (:or :or) (:and :and) (:eq :=) (:neq :!=) (:lt :<) (:le :<=) (:gt :>) (:ge :>=)
    (:plus :+) (:minus :-) (:mul :*) (:div :div) (:mod :mod)))

(defun %parse-binary (level)
  (if (>= level (length +xpath-precedence+))
      (%parse-unary)
      (let ((ops (nth level +xpath-precedence+))
            (left (%parse-binary (1+ level))))
        (loop while (member (%tok-type) ops)
              do (let ((op (%op-node (first (%advance)))))
                   (setf left (list op left (%parse-binary (1+ level))))))
        left)))

(defun %parse-unary ()
  (if (eq (%tok-type) :minus)
      (progn (%advance) (list :neg (%parse-unary)))
      (%parse-union)))

(defun %parse-union ()
  (let ((left (%parse-path-expr)))
    (loop while (eq (%tok-type) :pipe)
          do (%advance)
             (setf left (list :union left (%parse-path-expr))))
    left))

(defun %step-start-p ()
  (member (%tok-type) '(:dot :dotdot :at :axis :name-test :node-type)))

(defun %parse-path-expr ()
  (case (%tok-type)
    ((:var :lparen :literal :number :function-name)
     (let* ((primary (%parse-primary))
            (preds (%parse-predicates))
            (filter (if preds (list :filter primary preds) primary)))
       (case (%tok-type)
         (:slash (%advance) (list :path filter (%parse-relative)))
         (:dslash (%advance)
          (list :path filter (cons (%dslash-step) (%parse-relative))))
         (t filter))))
    (:slash
     (%advance)
     (list :path :root (if (%step-start-p) (%parse-relative) nil)))
    (:dslash
     (%advance)
     (list :path :root (cons (%dslash-step) (%parse-relative))))
    (t
     (unless (%step-start-p)
       (%xpath-syntax (%tok-pos) (if (%tok) "unexpected token" "unexpected end")))
     (list :path :context (%parse-relative)))))

(defun %dslash-step () (list :step :descendant-or-self '(:type :node) nil))

(defun %parse-relative ()
  (let ((steps (list (%parse-step))))
    (loop
      (case (%tok-type)
        (:slash (%advance) (push (%parse-step) steps))
        (:dslash (%advance) (push (%dslash-step) steps) (push (%parse-step) steps))
        (t (return))))
    (nreverse steps)))

(defun %parse-step ()
  (case (%tok-type)
    (:dot (%advance) (list :step :self '(:type :node) nil))
    (:dotdot (%advance) (list :step :parent '(:type :node) nil))
    (t
     (let ((axis :child))
       (case (%tok-type)
         (:at (%advance) (setf axis :attribute))
         (:axis (setf axis (second (%advance)))
          (%expect :colcol "::")))
       (let ((test (%parse-node-test axis)))
         (list :step axis test (%parse-predicates)))))))

(defun %parse-node-test (axis)
  (declare (ignore axis))
  (case (%tok-type)
    (:name-test
     (destructuring-bind (prefix . local) (second (%advance))
       (cond
         ((and (null prefix) (string= local "*")) '(:any))
         ((string= local "*") (list :ns-any (%resolve-prefix prefix)))
         (t (list :name (%resolve-prefix prefix) local)))))
    (:node-type
     (let ((type (second (%advance))))
       (%expect :lparen "(")
       (if (and (eq type :pi) (eq (%tok-type) :literal))
           (let ((target (second (%advance))))
             (%expect :rparen ")")
             (list :pi target))
           (progn (%expect :rparen ")")
                  (list :type type)))))
    (t (%xpath-syntax (%tok-pos) "expected node test"))))

(defun %parse-predicates ()
  (loop while (eq (%tok-type) :lbrack)
        collect (progn (%advance)
                       (prog1 (%parse-expr)
                         (%expect :rbrack "]")))))

(defun %parse-primary ()
  (let ((tok (%advance)))
    (ecase (first tok)
      (:var (list :var (second tok)))
      (:literal (list :literal (second tok)))
      (:number (list :number (second tok)))
      (:lparen (prog1 (%parse-expr) (%expect :rparen ")")))
      (:function-name
       (%expect :lparen "(")
       (let ((args '()))
         (unless (eq (%tok-type) :rparen)
           (push (%parse-expr) args)
           (loop while (eq (%tok-type) :comma)
                 do (%advance) (push (%parse-expr) args)))
         (%expect :rparen ")")
         (%check-function (second tok) (length args) (third tok))
         (list :call (second tok) (nreverse args)))))))

(defun %xpath-parse (string namespaces)
  (let* ((*xpath-source* string)
         (*xp-namespaces* namespaces)
         (*xp-tokens* (%xpath-tokenize string)))
    (when (null *xp-tokens*)
      (%xpath-syntax 0 "empty expression"))
    (let ((ast (%parse-expr)))
      (when *xp-tokens*
        (%xpath-syntax (%tok-pos) "unexpected trailing token"))
      (values ast *xp-namespaces*))))
