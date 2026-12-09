(in-package #:xml-protocol/tests)

(deftest make-element-and-attr
  (let ((el (make-xml-element "xs:schema"
                              `(("xmlns:xs" . "http://www.w3.org/2001/XMLSchema")
                                ("version" . "1.0"))
                              (make-xml-element "xs:element" '(("name" . "n"))))))
    (ok (string= "schema" (xml-local-name el)))
    (ok (string= "xs:schema" (xml-qname el)))
    (ok (string= "1.0" (xml-attr el "version")))
    (ok (xml-named-p (xml-child el "element") "element"))
    (ok (= 1 (length (xml-children-named el "element"))))))

(deftest sexp-roundtrip
  (let* ((sexp '("root" (("a" . "1")) "hi" ("n" nil)))
         (node (node-from-sexp sexp))
         (back (node-to-sexp node)))
    (ok (string= "root" (first back)))
    (ok (equal '("a" . "1") (assoc "a" (second back) :test #'string=)))
    (ok (find "hi" (cddr back) :test #'equal))))

(deftest xml-attr-exact-match
  (let ((el (make-xml-element "r" '(("xml:id" . "x1") ("ID" . "upper")))))
    (ok (null (xml-attr el "id")) "id matches neither xml:id nor ID")
    (ok (string= "upper" (xml-attr el "ID")))
    (ok (string= "x1" (xml-attr el "xml:id")))
    (ok (string= "dflt" (xml-attr el "Xml:id" "dflt")) "qname match is case-sensitive")
    (ok (string= "x1" (xml-attr-ns el "http://www.w3.org/XML/1998/namespace" "id"))
        "xml prefix is bound by definition")
    (ok (null (xml-attr-ns el nil "id"))))
  (let ((el (make-xml-element "r" '(("id" . "plain") ("xml:id" . "x1")))))
    (ok (string= "plain" (xml-attr el "id")))
    (ok (string= "plain" (xml-attr-ns el nil "id")))
    (ok (string= "plain" (xml-attr-ns el "" "id")))
    (ok (string= "x1" (xml-attr-ns el "http://www.w3.org/XML/1998/namespace" "id")))))

(defun %specials-defined-before-use ()
  "Problems (symbol defining-file using-file) where a src file of xml-protocol
references a defvar / defparameter that a later component defines."
  (let* ((sys (asdf:find-system "xml-protocol"))
         (files (remove-if-not (lambda (c) (typep c 'asdf:cl-source-file))
                               (asdf:component-children sys)))
         (per-file
           (loop for c in files
                 collect (with-open-file (in (asdf:component-pathname c))
                           (let ((*package* (find-package '#:xml-protocol))
                                 (*read-eval* nil))
                             (cons (asdf:component-name c)
                                   (loop for f = (read in nil in)
                                         until (eq f in)
                                         collect f))))))
         (problems '()))
    (labels ((symbols-in (tree acc)
               (cond ((symbolp tree) (adjoin tree acc))
                     ((consp tree) (symbols-in (cdr tree) (symbols-in (car tree) acc)))
                     (t acc))))
      (loop for (name . forms) in per-file
            for k from 0
            do (dolist (f forms)
                 (when (and (consp f) (member (first f) '(defvar defparameter)))
                   (let ((var (second f)))
                     (loop for (other . other-forms) in (subseq per-file 0 k)
                           when (member var (reduce (lambda (acc x) (symbols-in x acc))
                                                    other-forms :initial-value '()))
                             do (push (list var name other) problems)))))))
    problems))

(deftest specials-defined-before-use
  (testing "no component reads a special that a later component defines (#11, #18)"
    (ok (null (%specials-defined-before-use)))))
