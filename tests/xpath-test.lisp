(in-package #:xml-protocol/tests)

;;; XPath 1.0: lxml parity corpus (tests/xpath-parity.sexp, made by
;;; tests/gen-xpath-parity.py) + API, error and restart tests.

(defparameter *parity-ns*
  '(("x" . "urn:x") ("d" . "urn:d") ("a" . "urn:a") ("b" . "urn:b") ("b2" . "urn:b2")))

(defun read-parity-fixture ()
  (with-open-file (in (asdf:system-relative-pathname "xml-protocol" "tests/xpath-parity.sexp")
                      :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package '#:xml-protocol/tests)))
      (read in))))

(defun node-path (ix node)
  (let ((parts '()))
    (loop for n = node then p
          for p = (stack-xml::%x-parent ix n)
          while p
          do (push (1+ (position n (stack-xml::%x-children ix p))) parts))
    (format nil "~{/~D~}" parts)))

(defun describe-node (ix node)
  (ecase (stack-xml::%node-kind ix node)
    (:root "R")
    (:element (format nil "E~A" (node-path ix node)))
    (:text (format nil "T~A" (node-path ix node)))
    (:comment (format nil "C~A" (node-path ix node)))
    (:pi (format nil "P~A" (node-path ix node)))
    (:attribute (format nil "A~A@{~A}~A"
                        (node-path ix (stack-xml::%x-parent ix node))
                        (or (xml-attribute-namespace-uri node) "")
                        (xml-attribute-local-name node)))
    (:namespace (format nil "N:~A=~A"
                        (or (xml-namespace-prefix node) "")
                        (xml-namespace-uri node)))))

(defun parse-number-text (text)
  (cond ((string= text "NaN") :nan)
        ((string= text "Infinity") :inf)
        ((string= text "-Infinity") :-inf)
        (t (let ((*read-default-float-format* 'double-float)
                 (*read-eval* nil))
             (coerce (read-from-string (substitute #\d #\e text)) 'double-float)))))

(defun number-matches-p (want got)
  ;; NaN compares trap on x86-64 unless masked; CCL x86-64 compares NaN
  ;; wrong, so NaN goes through the library's bit test.
  (stack-xml::%with-xpath-floats
    (and (floatp got)
         (let ((nan (stack-xml::%nan-p got)))
           (case want
             (:nan nan)
             (:inf (and (not nan) (> got most-positive-double-float)))
             (:-inf (and (not nan) (< got most-negative-double-float)))
             (t (and (not nan) (= want got))))))))

(defun result-matches-p (expected got type ix)
  (destructuring-bind (kind &optional value) expected
    (case kind
      (:error (eq got :error))
      (:node-set
       (and (eq type :node-set)
            (let ((mine (mapcar (lambda (n) (describe-node ix n)) got)))
              (if (some (lambda (d) (string= "N:" d :end2 (min 2 (length d)))) value)
                  (equal (sort (copy-list mine) #'string<) (sort (copy-list value) #'string<))
                  (equal mine value)))))
      (:string (and (eq type :string) (string= value got)))
      (:number (and (eq type :number) (number-matches-p (parse-number-text value) got)))
      (:boolean (and (eq type :boolean) (eq (and value t) (and got t)))))))

(defun run-parity-case (docs case)
  (destructuring-bind (&key doc expr context variables lxml spec why) case
    (declare (ignore why))
    (let* ((document (decode (second (assoc doc docs :test #'string=))))
           (ix (stack-xml::build-xpath-index document))
           (node (first (xpath-select (or context "/*") document :namespaces *parity-ns*)))
           (vars (loop for (name kind v) in variables
                       collect (cons name (if (eq kind :xpath)
                                              (xpath-select v document)
                                              v)))))
      (multiple-value-bind (got type)
          (handler-case (xpath-value expr node :namespaces *parity-ns*
                                               :variables vars :root document)
            (xpath-error () :error))
        ;; node identity: compare descriptors in the same index layout
        (values (result-matches-p (or spec lxml) got type ix)
                (result-matches-p lxml got type ix)
                got)))))

(deftest xpath-lxml-parity
  (xml-backend-native:use-native-backend)
  (destructuring-bind (&key documents cases) (read-parity-fixture)
    (let ((agree 0) (total 0) (deviations '()))
      (dolist (case cases)
        (incf total)
        (multiple-value-bind (pass lxml-agrees got) (run-parity-case documents case)
          (when lxml-agrees (incf agree))
          (unless lxml-agrees
            (push (getf case :expr) deviations))
          (ok pass (format nil "~A: ~A => ~S" (getf case :doc) (getf case :expr) got))))
      (format t "~&;; xpath parity: ~D of ~D agree with lxml~%" agree total)
      (when deviations
        (format t ";; spec over lxml: ~{~S~^, ~}~%" (reverse deviations))))))

;;; --- API --------------------------------------------------------------------

(defun sample-doc ()
  (xml-backend-native:use-native-backend)
  (decode "<r xmlns:p='urn:p'><a n='1'>x</a><a n='2'>y</a><p:b/></r>"))

(deftest xpath-api
  (let* ((doc (sample-doc))
         (compiled (xpath-compile "//a[@n = $n]" :namespaces nil)))
    (ok (xpath-expression-p compiled))
    (ok (string= "//a[@n = $n]" (xpath-expression-source compiled)))
    (ok (string= "y" (xml-element-text
                      (first (xpath-select compiled doc :variables '(("n" . 2)))))))
    (ok (= 1 (length (xpath-select "//p:b" doc :namespaces '(("p" . "urn:p"))))))
    (ok (= 1 (length (xpath-select "//q:b" doc :namespaces '((:q . "urn:p"))))))
    (multiple-value-bind (v type) (xpath-value "count(//a)" doc)
      (ok (= 2d0 v))
      (ok (eq :number type)))
    (multiple-value-bind (v type) (xpath-value "//a = 'x'" doc)
      (ok (eq t v))
      (ok (eq :boolean type)))
    (ok (string= "xy" (xpath-value "/r" doc :as :string)))
    (ok (= 1d0 (xpath-value "//a[1]/@n" doc :as :number)))
    (ok (eq nil (xpath-value "//zzz" doc :as :boolean)))
    (ok (eq t (xpath-value "$v" doc :variables '(("v" . t)))))
    (ok (eq nil (xpath-value "$v" doc :variables '(("v" . nil)))))
    (let ((a2 (second (xpath-select "//a" doc))))
      (ok (string= "1" (xpath-value "string(../a[1]/@n)" a2 :root doc)))
      (ok (= 1 (length (xpath-select "$e/following-sibling::a" doc
                                     :variables `(("e" . ,(first (xpath-select "//a" doc)))))))))))

(deftest xpath-element-root
  (let* ((el (make-xml-element "top" nil (make-xml-element "k" '(("v" . "1"))) "tail")))
    (ok (= 1 (length (xpath-select "k" el))))
    (ok (string= "1tail" (concatenate 'string
                                      (xpath-value "string(k/@v)" el)
                                      (xpath-value "string(text())" el))))
    (ok (eq el (first (xpath-select "/" el))))))

(deftest xpath-errors
  (let ((doc (sample-doc)))
    (ok (signals (xpath-compile "//a[") 'xpath-syntax-error))
    (ok (signals (xpath-compile "1 +") 'xpath-syntax-error))
    (ok (signals (xpath-compile "'open") 'xpath-syntax-error))
    (ok (signals (xpath-compile "foo::a") 'xpath-syntax-error))
    (ok (signals (xpath-compile "count()") 'xpath-syntax-error))
    (ok (signals (xpath-compile "nosuch(1)") 'xpath-unknown-function))
    (ok (signals (xpath-compile "//z:a") 'xpath-unbound-prefix))
    (ok (signals (xpath-select "count(//a)" doc) 'xpath-type-error))
    (ok (signals (xpath-value "count('a')" doc) 'xpath-type-error))
    (ok (signals (xpath-value "$nope" doc) 'xpath-unbound-variable))
    (ok (typep (handler-case (xpath-compile "//a[")
                 (xpath-syntax-error (e) (xpath-error-position e)))
               'integer))
    (ok (signals (xpath-select "." (make-xml-element "other") :root doc) 'xpath-error))
    (ok (typep (make-condition 'xpath-error) 'xml-error))))

(deftest xpath-restarts
  (let ((doc (sample-doc)))
    (ok (= 1 (length (handler-bind ((xpath-unbound-prefix
                                      (lambda (c)
                                        (ok (string= "z" (xpath-error-prefix c)))
                                        (use-value "urn:p" c))))
                       (xpath-select "//z:b" doc)))))
    (ok (string= "x!"
                 (handler-bind ((xpath-unbound-variable
                                  (lambda (c)
                                    (ok (string= "s" (xpath-error-name c)))
                                    (use-value "x!" c))))
                   (xpath-value "$s" doc))))))

;;; #20: one signal per unbound name per evaluation / compile.

(defun count-supplied (condition-type value thunk &key (restart 'use-value))
  "Call THUNK answering CONDITION-TYPE with RESTART VALUE. → (values result calls)."
  (let ((calls 0))
    (values (handler-bind ((xpath-error
                             (lambda (c)
                               (when (typep c condition-type)
                                 (incf calls)
                                 (funcall restart value c)))))
              (funcall thunk))
            calls)))

(deftest xpath-unbound-variable-once
  (let ((doc (sample-doc)))
    ;; $n is read once per context node (2 a elements + several predicates).
    (dolist (expr '("count(//a[@n = $n])" "//a[@n = $n] | //a[@n > $n]"
                    "string(//a[@n = $n][$n - 1])" "concat($s, $n, $s)"))
      (let ((bound (xpath-value expr doc :variables '(("n" . 2) ("s" . "x")))))
        (let ((names '()))
          (multiple-value-bind (got calls)
              (count-supplied 'xpath-unbound-variable nil
                              (lambda ()
                                (handler-bind ((xpath-unbound-variable
                                                 (lambda (c)
                                                   (push (xpath-error-name c) names)
                                                   (use-value (if (string= "n" (xpath-error-name c)) 2 "x") c))))
                                  (xpath-value expr doc))))
            (declare (ignore calls))
            (ok (equal bound got) expr)
            (ok (= (length names) (length (remove-duplicates names :test #'string=)))
                (format nil "~A: one signal per name ~S" expr names))))))
    ;; Bound variables are never signalled.
    (multiple-value-bind (v calls)
        (count-supplied 'xpath-unbound-variable 0
                        (lambda () (xpath-value "count(//a[@n = $n])" doc :variables '(("n" . 1)))))
      (ok (= 1 v))
      (ok (= 0 calls)))
    ;; Compiled expressions know their free variables.
    (ok (equal '("n" "s") (xpath-expression-variables
                           (xpath-compile "//a[@n = $n][$s or $n]"))))))

(deftest xpath-unbound-variable-store-value
  (let ((doc (sample-doc))
        (table (make-hash-table :test 'equal)))
    (multiple-value-bind (v calls)
        (count-supplied 'xpath-unbound-variable 2
                        (lambda () (xpath-value "count(//a[@n = $n])" doc :variables table))
                        :restart 'store-value)
      (ok (= 1 v))
      (ok (= 1 calls))
      (ok (eql 2 (gethash "n" table))))
    ;; Stored: the next run needs no handler.
    (ok (= 1 (xpath-value "count(//a[@n = $n])" doc :variables table)))
    ;; No store-value without a mutable EQUAL table.
    (ok (handler-case (xpath-value "$n" doc :variables '(("m" . 1)))
          (xpath-unbound-variable (c) (null (find-restart 'store-value c)))))
    (ok (handler-case (xpath-value "$n" doc :variables (make-hash-table))
          (xpath-unbound-variable (c) (null (find-restart 'store-value c)))))))

(deftest xpath-unbound-prefix-once
  (let ((doc (sample-doc)))
    (multiple-value-bind (v calls)
        (count-supplied 'xpath-unbound-prefix "urn:p"
                        (lambda () (xpath-value "count(//z:b | //z:b/self::z:b | //r/z:b)" doc)))
      (ok (= 1 v))
      (ok (= 1 calls)))
    (ok (= 1 (xpath-value "count(//z:b | //z:b/self::z:b | //r/z:b)" doc
                          :namespaces '(("z" . "urn:p")))))
    (let ((table (make-hash-table :test 'equal)))
      (multiple-value-bind (v calls)
          (count-supplied 'xpath-unbound-prefix "urn:p"
                          (lambda () (xpath-value "count(//z:b|//z:b)" doc :namespaces table))
                          :restart 'store-value)
        (ok (= 1 v))
        (ok (= 1 calls))
        (ok (equal "urn:p" (gethash "z" table))))
      (ok (= 1 (xpath-value "count(//z:b)" doc :namespaces table))))))
