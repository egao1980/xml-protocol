(in-package #:xml-protocol)

;;; XPath 1.0 evaluator, core function library and public API.
;;; Internal values: node-set = list in document order, string, double-float,
;;; boolean = :true / :false (so NIL stays the empty node-set).

(defvar *xp-index*)
(defvar *xp-variables*)
(defvar *xp-ids*)

;;; --- conversions ------------------------------------------------------------

(declaim (inline %bool))
(defun %bool (x) (if x :true :false))

(defun %boolean-value-p (v) (or (eq v :true) (eq v :false)))

(defun %xp-type (v)
  (cond ((stringp v) :string)
        ((floatp v) :number)
        ((%boolean-value-p v) :boolean)
        (t :node-set)))

(defun %number->string (x)
  (cond
    ((%nan-p x) "NaN")
    ((%inf-p x) (if (plusp x) "Infinity" "-Infinity"))
    ((zerop x) "0")
    (t
     (multiple-value-bind (digits point) (%shortest-digits (abs x))
       (let ((n (length digits)))
         (concatenate
          'string
          (if (minusp x) "-" "")
          (cond
            ((<= point 0)
             (concatenate 'string "0." (make-string (- point) :initial-element #\0) digits))
            ((>= point n)
             (concatenate 'string digits (make-string (- point n) :initial-element #\0)))
            (t (concatenate 'string (subseq digits 0 point) "." (subseq digits point))))))))))

(defun %shortest-digits (x)
  "Shortest round-trip digits of positive X: (values digit-string point),
value = 0.DIGITS × 10^POINT."
  (let* ((text (let ((*read-default-float-format* 'double-float))
                 (prin1-to-string x)))
         (epos (position-if (lambda (c) (member c '(#\e #\d #\E #\D))) text))
         (mant (subseq text 0 epos))
         (exp (if epos (parse-integer text :start (1+ epos)) 0))
         (dot (position #\. mant))
         (int (if dot (subseq mant 0 dot) mant))
         (frac (if dot (subseq mant (1+ dot)) ""))
         (digits (concatenate 'string int frac))
         (point (+ (length int) exp))
         (lead (or (position #\0 digits :test-not #'char=) 0)))
    (setf digits (subseq digits lead) point (- point lead))
    (values (string-right-trim "0" digits) point)))

(defun %string->number (s)
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline) s))
         (neg (and (plusp (length s)) (char= (char s 0) #\-)))
         (body (if neg (subseq s 1) s))
         (dot (position #\. body)))
    (if (and (plusp (length body))
             (every (lambda (c) (or (digit-char-p c) (char= c #\.))) body)
             (or (null dot) (= dot (position #\. body :from-end t)))
             (some #'digit-char-p body))
        (let ((v (%xpath-parse-decimal body)))
          (if neg (- v) v))
        +xp-nan+)))

(defun %to-string (v)
  (cond ((stringp v) v)
        ((floatp v) (%number->string v))
        ((eq v :true) "true")
        ((eq v :false) "false")
        ((null v) "")
        (t (%string-value *xp-index* (first v)))))

(defun %to-number (v)
  (cond ((floatp v) v)
        ((stringp v) (%string->number v))
        ((eq v :true) 1d0)
        ((eq v :false) 0d0)
        (t (%string->number (%to-string v)))))

(defun %to-boolean (v)
  (cond ((%boolean-value-p v) v)
        ((floatp v) (%bool (not (or (zerop v) (%nan-p v)))))
        ((stringp v) (%bool (plusp (length v))))
        (t (%bool v))))

(defun %truthy (v) (eq (%to-boolean v) :true))

(defun %node-set (v what)
  (if (listp v)
      v
      (error 'xpath-type-error
             :message (format nil "~A needs a node-set, got ~(~A~)" what (%xp-type v))
             :expression *xpath-source*)))

;;; --- comparisons (XPath 1.0 §3.4) -------------------------------------------

(defun %num-compare (op a b)
  (if (or (%nan-p a) (%nan-p b))
      (eq op :!=)
      (ecase op
        (:= (= a b)) (:!= (/= a b))
        (:< (< a b)) (:<= (<= a b)) (:> (> a b)) (:>= (>= a b)))))

(defun %atomic-compare (op a b)
  (if (member op '(:= :!=))
      (let ((r (cond ((or (%boolean-value-p a) (%boolean-value-p b))
                      (eq (%to-boolean a) (%to-boolean b)))
                     ((or (floatp a) (floatp b))
                      (return-from %atomic-compare
                        (%num-compare op (%to-number a) (%to-number b))))
                     (t (string= (%to-string a) (%to-string b))))))
        (if (eq op :=) r (not r)))
      (%num-compare op (%to-number a) (%to-number b))))

(defun %compare (op a b)
  (let ((ix *xp-index*))
    (flet ((sv (n) (%string-value ix n)))
      (cond
        ((and (listp a) (listp b))
         (let ((bs (mapcar #'sv b)))
           (some (lambda (x) (some (lambda (y) (%atomic-compare op x y)) bs))
                 (mapcar #'sv a))))
        ((listp a)
         (if (%boolean-value-p b)
             (%atomic-compare op (%to-boolean a) b)
             (some (lambda (n)
                     (%atomic-compare op (if (floatp b) (%to-number (sv n)) (sv n)) b))
                   a)))
        ((listp b)
         (if (%boolean-value-p a)
             (%atomic-compare op a (%to-boolean b))
             (some (lambda (n)
                     (%atomic-compare op a (if (floatp a) (%to-number (sv n)) (sv n))))
                   b)))
        (t (%atomic-compare op a b))))))

;;; --- arithmetic ---------------------------------------------------------------

(defun %xp-div (a b)
  (cond ((or (%nan-p a) (%nan-p b)) +xp-nan+)
        ((zerop b)
         (if (zerop a)
             +xp-nan+
             (if (minusp (* (float-sign a) (float-sign b))) +xp-ninf+ +xp-inf+)))
        (t (/ a b))))

(defun %xp-mod (a b)
  (cond ((or (%nan-p a) (%nan-p b) (%inf-p a) (zerop b)) +xp-nan+)
        ((%inf-p b) a)
        ;; Exact remainder (IEEE fmod is exact): ECL's REM on doubles is off by
        ;; an ulp (10 mod 3 -> 1.0000000000000004). Zero keeps A's sign.
        (t (let ((r (rem (rational a) (rational b))))
             (if (zerop r)
                 (float-sign (float a 1d0) 0d0)
                 (float r 1d0))))))

;;; --- evaluation ---------------------------------------------------------------

(defun %eval (ast node pos size)
  (ecase (first ast)
    (:literal (second ast))
    (:number (second ast))
    (:var (%lookup-variable (second ast)))
    (:call (%call-function (second ast) (third ast) node pos size))
    (:or (%bool (or (%truthy (%eval (second ast) node pos size))
                    (%truthy (%eval (third ast) node pos size)))))
    (:and (%bool (and (%truthy (%eval (second ast) node pos size))
                      (%truthy (%eval (third ast) node pos size)))))
    ((:= :!= :< :<= :> :>=)
     (%bool (%compare (first ast)
                      (%eval (second ast) node pos size)
                      (%eval (third ast) node pos size))))
    ((:+ :- :* :div :mod)
     (let ((a (%to-number (%eval (second ast) node pos size)))
           (b (%to-number (%eval (third ast) node pos size))))
       (ecase (first ast)
         (:+ (+ a b)) (:- (- a b)) (:* (* a b))
         (:div (%xp-div a b)) (:mod (%xp-mod a b)))))
    (:neg (- (%to-number (%eval (second ast) node pos size))))
    (:union
     (%sort-nodes *xp-index*
                  (append (%node-set (%eval (second ast) node pos size) "|")
                          (%node-set (%eval (third ast) node pos size) "|"))))
    (:filter
     (%apply-predicates (%node-set (%eval (second ast) node pos size) "a predicate")
                        (third ast)))
    (:path (%eval-path ast node pos size))))

(defun %apply-predicates (nodes preds)
  (dolist (pred preds nodes)
    (let ((size (length nodes)) (i 0))
      (setf nodes
            (remove-if-not
             (lambda (n)
               (let ((v (%eval pred n (incf i) size)))
                 (if (floatp v) (= v i) (%truthy v))))
             nodes)))))

(defun %eval-step (step nodes)
  (destructuring-bind (axis test preds) (rest step)
    (let ((ix *xp-index*)
          (out '()))
      (dolist (n nodes)
        (let ((hits (remove-if-not (lambda (m) (%node-test-p ix test axis m))
                                   (%axis-nodes ix axis n))))
          (dolist (m (%apply-predicates hits preds))
            (push m out))))
      (if (and (null (rest nodes)) (member axis '(:child :attribute :namespace :self)))
          (nreverse out)
          (%sort-nodes ix out)))))

(defun %eval-path (ast node pos size)
  (destructuring-bind (start steps) (rest ast)
    (let ((nodes (case start
                   (:root (list (%ix-root *xp-index*)))
                   (:context (list node))
                   (t (%node-set (%eval start node pos size) "a path")))))
      (dolist (step steps nodes)
        (setf nodes (%eval-step step nodes))))))

(defun %lookup-variable (name)
  (let ((hit (assoc name *xp-variables* :test #'string=)))
    (if hit
        (cdr hit)
        ;; Only reachable with a hand-built AST: %run-xpath binds every
        ;; free variable before evaluation.
        (%supply-variable name nil))))

(defun %supply-variable (name table)
  "Signal xpath-unbound-variable once for NAME; return the imported value."
  (%import-value
   (%supply-binding table name 'xpath-unbound-variable
                    (list :name name
                          :message (format nil "unbound variable $~A" name)
                          :expression *xpath-source*)
                    "a value for the variable")))

(defun %bind-free-variables (names table)
  "Push a binding onto *xp-variables* for each of NAMES not bound yet,
signalling xpath-unbound-variable once per name before evaluation."
  (dolist (name names)
    (unless (assoc name *xp-variables* :test #'string=)
      (push (cons name (%supply-variable name table)) *xp-variables*))))

;;; --- core function library (XPath 1.0 §4) ------------------------------------

(defvar *xpath-functions* (make-hash-table :test 'equal)
  "name → (min-args max-args function). FUNCTION takes (args node pos size).")

(defmacro %define-xpath-function (name (min max) lambda-list &body body)
  `(setf (gethash ,name *xpath-functions*)
         (list ,min ,max (lambda ,lambda-list
                           (declare (ignorable ,@lambda-list))
                           ,@body))))

(defun %check-function (name arity pos)
  (let ((entry (gethash name *xpath-functions*)))
    (cond
      ((null entry)
       (error 'xpath-unknown-function
              :name name
              :message (format nil "unknown function ~A()" name)
              :expression *xpath-source*))
      ((or (< arity (first entry))
           (and (second entry) (> arity (second entry))))
       (%xpath-syntax pos "~A() takes ~D~@[ to ~D~] argument~:P, got ~D"
                      name (first entry)
                      (and (not (eql (first entry) (second entry))) (second entry))
                      arity)))))

(defun %call-function (name arg-asts node pos size)
  (let ((fn (third (gethash name *xpath-functions*))))
    (funcall fn (mapcar (lambda (a) (%eval a node pos size)) arg-asts) node pos size)))

(defun %first-node-arg (args node what)
  (if args
      (first (%node-set (first args) what))
      node))

(defun %string-arg (args node)
  (if args (%to-string (first args)) (%string-value *xp-index* node)))

;; node-set functions
(%define-xpath-function "last" (0 0) (args node pos size) (float size 1d0))
(%define-xpath-function "position" (0 0) (args node pos size) (float pos 1d0))
(%define-xpath-function "count" (1 1) (args node pos size)
  (float (length (%node-set (first args) "count()")) 1d0))

(defun %ids ()
  (or *xp-ids*
      (setf *xp-ids*
            (let ((table (make-hash-table :test 'equal)))
              (dolist (n (%descendants *xp-index* (%ix-root *xp-index*) t) table)
                (when (xml-element-p n)
                  (dolist (a (gethash n (%ix-attrs *xp-index*)))
                    (when (and (string= (xml-attribute-local-name a) "id")
                               (or (%uri= (xml-attribute-namespace-uri a) +xml-ns-uri+)
                                   (equal (xml-attribute-prefix a) "xml")))
                      (let ((key (string-trim '(#\Space #\Tab #\Return #\Newline)
                                              (xml-attribute-value a))))
                        (unless (gethash key table)
                          (setf (gethash key table) n)))))))))))

(defun %split-ws (s)
  (let ((out '()) (start nil))
    (loop for i from 0 to (length s)
          for c = (and (< i (length s)) (char s i))
          do (if (and c (not (%xp-ws-p c)))
                 (unless start (setf start i))
                 (when start (push (subseq s start i) out) (setf start nil))))
    (nreverse out)))

(%define-xpath-function "id" (1 1) (args node pos size)
  (let* ((v (first args))
         (tokens (if (listp v)
                     (mapcan (lambda (n) (%split-ws (%string-value *xp-index* n))) v)
                     (%split-ws (%to-string v))))
         (ids (%ids)))
    (%sort-nodes *xp-index*
                 (loop for tok in tokens
                       for hit = (gethash tok ids)
                       when hit collect hit))))

(%define-xpath-function "local-name" (0 1) (args node pos size)
  (let ((n (%first-node-arg args node "local-name()")))
    (if (and n (member (%node-kind *xp-index* n) '(:element :attribute :namespace :pi)))
        (nth-value 1 (%node-name-parts n))
        "")))

(%define-xpath-function "namespace-uri" (0 1) (args node pos size)
  (let ((n (%first-node-arg args node "namespace-uri()")))
    (if (and n (member (%node-kind *xp-index* n) '(:element :attribute)))
        (or (%node-name-parts n) "")
        "")))

(%define-xpath-function "name" (0 1) (args node pos size)
  (let ((n (%first-node-arg args node "name()")))
    (case (and n (%node-kind *xp-index* n))
      ((:element :attribute) (xml-qname n))
      (:namespace (or (xml-namespace-prefix n) ""))
      (:pi (xml-pi-target n))
      (t ""))))

;; string functions
(%define-xpath-function "string" (0 1) (args node pos size)
  (if args (%to-string (first args)) (%string-value *xp-index* node)))

(%define-xpath-function "concat" (2 nil) (args node pos size)
  (apply #'concatenate 'string (mapcar #'%to-string args)))

(%define-xpath-function "starts-with" (2 2) (args node pos size)
  (let ((s (%to-string (first args))) (p (%to-string (second args))))
    (%bool (and (<= (length p) (length s)) (string= p s :end2 (length p))))))

(%define-xpath-function "contains" (2 2) (args node pos size)
  (%bool (search (%to-string (second args)) (%to-string (first args)))))

(%define-xpath-function "substring-before" (2 2) (args node pos size)
  (let* ((s (%to-string (first args)))
         (hit (search (%to-string (second args)) s)))
    (if hit (subseq s 0 hit) "")))

(%define-xpath-function "substring-after" (2 2) (args node pos size)
  (let* ((s (%to-string (first args)))
         (p (%to-string (second args)))
         (hit (search p s)))
    (if hit (subseq s (+ hit (length p))) "")))

(defun %xp-round (x)
  (cond ((or (%nan-p x) (%inf-p x) (zerop x)) x)
        ((and (minusp x) (>= x -0.5d0)) -0d0)
        (t (ffloor (+ x 0.5d0)))))

(%define-xpath-function "substring" (2 3) (args node pos size)
  (let* ((s (%to-string (first args)))
         (start (%xp-round (%to-number (second args))))
         (end (if (third args)
                  (+ start (%xp-round (%to-number (third args))))
                  +xp-inf+)))
    (if (or (%nan-p start) (%nan-p end))
        ""
        (with-output-to-string (out)
          (loop for c across s
                for i from 1
                when (and (>= i start) (< i end))
                  do (write-char c out))))))

(%define-xpath-function "string-length" (0 1) (args node pos size)
  (float (length (%string-arg args node)) 1d0))

(%define-xpath-function "normalize-space" (0 1) (args node pos size)
  (format nil "~{~A~^ ~}" (%split-ws (%string-arg args node))))

(%define-xpath-function "translate" (3 3) (args node pos size)
  (let ((from (%to-string (second args))) (to (%to-string (third args))))
    (with-output-to-string (out)
      (loop for c across (%to-string (first args))
            for p = (position c from)
            do (cond ((null p) (write-char c out))
                     ((< p (length to)) (write-char (char to p) out)))))))

;; boolean functions
(%define-xpath-function "boolean" (1 1) (args node pos size) (%to-boolean (first args)))
(%define-xpath-function "not" (1 1) (args node pos size)
  (%bool (not (%truthy (first args)))))
(%define-xpath-function "true" (0 0) (args node pos size) :true)
(%define-xpath-function "false" (0 0) (args node pos size) :false)

(%define-xpath-function "lang" (1 1) (args node pos size)
  (let ((want (string-downcase (%to-string (first args))))
        (ix *xp-index*))
    (%bool
     (loop for n in (%ancestors ix node t)
           for a = (and (xml-element-p n)
                        (find-if (lambda (a)
                                   (and (string= (xml-attribute-local-name a) "lang")
                                        (or (%uri= (xml-attribute-namespace-uri a) +xml-ns-uri+)
                                            (equal (xml-attribute-prefix a) "xml"))))
                                 (xml-element-attributes n)))
           when a
             return (let ((have (string-downcase (xml-attribute-value a))))
                      (or (string= have want)
                          (and (> (length have) (length want))
                               (string= want have :end2 (length want))
                               (char= (char have (length want)) #\-))))))))

;; number functions
(%define-xpath-function "number" (0 1) (args node pos size)
  (if args (%to-number (first args)) (%string->number (%string-value *xp-index* node))))

(%define-xpath-function "sum" (1 1) (args node pos size)
  (reduce #'+ (%node-set (first args) "sum()")
          :key (lambda (n) (%string->number (%string-value *xp-index* n)))
          :initial-value 0d0))

(%define-xpath-function "floor" (1 1) (args node pos size)
  (let ((x (%to-number (first args))))
    (if (or (%nan-p x) (%inf-p x)) x (ffloor x))))

(%define-xpath-function "ceiling" (1 1) (args node pos size)
  (let ((x (%to-number (first args))))
    (cond ((or (%nan-p x) (%inf-p x)) x)
          ((and (minusp x) (> x -1d0)) -0d0)
          (t (fceiling x)))))

(%define-xpath-function "round" (1 1) (args node pos size)
  (%xp-round (%to-number (first args))))

;;; --- public API ---------------------------------------------------------------

(defstruct (xpath-expression (:constructor %make-xpath-expression
                                 (source ast namespaces
                                  &aux (variables (%ast-variables ast)))))
  (source "" :type string :read-only t)
  (ast nil :read-only t)
  (namespaces nil :read-only t)
  (variables nil :read-only t))

(defun %ast-variables (ast)
  "Variable names referenced in AST, first-use order, no duplicates."
  (let ((out '()))
    (labels ((walk (x)
               (when (consp x)
                 (if (and (eq (car x) :var) (stringp (second x)))
                     (pushnew (second x) out :test #'string=)
                     (loop for tail on x do (walk (car tail)))))))
      (walk ast))
    (nreverse out)))

(defmethod print-object ((x xpath-expression) stream)
  (print-unreadable-object (x stream :type t)
    (prin1 (xpath-expression-source x) stream)))

(defun %name-string (k)
  (if (symbolp k) (string-downcase (symbol-name k)) (string k)))

(defun %normalize-namespaces (namespaces)
  (cond ((hash-table-p namespaces)
         (loop for k being the hash-keys of namespaces using (hash-value v)
               collect (cons (%name-string k) v)))
        (t (loop for (k . v) in namespaces collect (cons (%name-string k) v)))))

(defun xpath-compile (expression &key namespaces)
  "Compile an XPath 1.0 EXPRESSION string. NAMESPACES is an alist (or hash
table) of prefix → URI for prefixed names. Signals xpath-syntax-error,
xpath-unbound-prefix (once per prefix; restarts use-value, and store-value
when NAMESPACES is an EQUAL hash table) or xpath-unknown-function."
  (check-type expression string)
  (let ((*xp-namespace-table* namespaces))
    (multiple-value-bind (ast ns)
        (%xpath-parse expression (%normalize-namespaces namespaces))
      (%make-xpath-expression expression ast ns))))

(defun %ensure-expression (expression namespaces)
  (if (xpath-expression-p expression)
      expression
      (xpath-compile expression :namespaces namespaces)))

(defun %import-value (value)
  "Lisp value → XPath value."
  (cond ((stringp value) value)
        ((realp value) (coerce value 'double-float))
        ((member value '(t :true)) :true)
        ((member value '(nil :false)) :false)
        ((listp value)
         (dolist (n value) (%x-order *xp-index* n))
         (%sort-nodes *xp-index* value))
        (t (%x-order *xp-index* value)
           (list value))))

(defun %export-value (v)
  (values (cond ((eq v :true) t)
                ((eq v :false) nil)
                (t v))
          (%xp-type v)))

(defun %run-xpath (expression node namespaces variables root &optional as)
  (let* ((x (%ensure-expression expression namespaces))
         (*xpath-source* (xpath-expression-source x))
         (*xp-index* (build-xpath-index (or root node)))
         (*xp-ids* nil))
    (%x-order *xp-index* node)
    (let ((*xp-variables*
            (loop for (k . v) in (if (hash-table-p variables)
                                     (%normalize-namespaces variables)
                                     variables)
                  collect (cons (%name-string k) (%import-value v)))))
      (%bind-free-variables (xpath-expression-variables x) variables)
      (%with-xpath-floats
        (let ((v (%eval (xpath-expression-ast x) node 1 1)))
          (ecase as
            ((nil) v)
            (:string (%to-string v))
            (:number (%to-number v))
            (:boolean (%to-boolean v))
            (:node-set (%node-set v "xpath-value :as :node-set"))))))))

(defun xpath-value (expression node &key namespaces variables root as)
  "Evaluate EXPRESSION (string or xpath-expression) with context NODE.
Returns (values value type): a node list in document order, a string, a
double-float or a boolean (T / NIL), and :node-set / :string / :number /
:boolean. AS (:string :number :boolean) applies the XPath conversion.
ROOT is the top of the tree when NODE is inside it (default NODE itself).
VARIABLES is an alist name → string / real / boolean / node / node list."
  (%export-value (%run-xpath expression node namespaces variables root as)))

(defun xpath-select (expression node &key namespaces variables root)
  "Node list (document order) selected by EXPRESSION from context NODE.
Signals xpath-type-error when the result is not a node-set."
  (let ((v (%run-xpath expression node namespaces variables root)))
    (unless (listp v)
      (error 'xpath-type-error
             :message (format nil "result is a ~(~A~), not a node-set" (%xp-type v))
             :expression (if (xpath-expression-p expression)
                             (xpath-expression-source expression)
                             expression)))
    v))
