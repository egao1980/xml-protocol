(in-package #:xml-protocol)

;;; XPath 1.0 data model over xml-protocol nodes.
;;; Nodes carry no parent links, so each evaluation indexes the tree once:
;;; parent, document order, XPath children (adjacent text/CDATA merged into
;;; one text node, led by its first piece), attributes (xmlns excluded) and
;;; in-scope namespace nodes (fresh xml-namespace objects).

(defparameter +xml-ns-uri+ "http://www.w3.org/XML/1998/namespace")
(defparameter +xmlns-ns-uri+ "http://www.w3.org/2000/xmlns/")

(defmacro %with-xpath-floats (&body body)
  "IEEE semantics: Infinity / NaN instead of float traps."
  #+sbcl `(sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
            ,@body)
  ;; ECL: no with-float-traps-masked; save the trap bits, disable all, restore.
  #+ecl (let ((bits (gensym "BITS")))
          `(let ((,bits (ext:trap-fpe 'cl:last t)))
             (unwind-protect (progn (ext:trap-fpe t nil) ,@body)
               (ext:trap-fpe ,bits t))))
  ;; CCL: traps on x86-64 (arm64 has none); save the FPU mode, mask, restore.
  #+ccl (let ((mode (gensym "MODE")))
          `(let ((,mode (ccl:get-fpu-mode)))
             (unwind-protect
                  (progn (ccl:set-fpu-mode :overflow nil :invalid nil
                                           :division-by-zero nil :inexact nil)
                         ,@body)
               (apply #'ccl:set-fpu-mode ,mode))))
  ;; ABCL: JVM doubles never trap.
  #-(or sbcl ecl ccl) `(progn ,@body))

;;; Named infinities: ECL's compiler folds (/ 1d0 0d0) at compile time and the
;;; trap aborts COMPILE-FILE. CCL and ABCL name them too.
(defvar +xp-inf+ #+sbcl sb-ext:double-float-positive-infinity
  #+(or ecl abcl) ext:double-float-positive-infinity
  #+ccl ccl::double-float-positive-infinity
  #-(or sbcl ecl abcl ccl) (%with-xpath-floats (/ 1d0 0d0)))
(defvar +xp-ninf+ #+sbcl sb-ext:double-float-negative-infinity
  #+(or ecl abcl) ext:double-float-negative-infinity
  #+ccl ccl::double-float-negative-infinity
  #-(or sbcl ecl abcl ccl) (%with-xpath-floats (/ -1d0 0d0)))
(defvar +xp-nan+ (%with-xpath-floats (- +xp-inf+ +xp-inf+)))

(declaim (inline %nan-p %inf-p))
;;; CCL x86-64 compares NaN wrong ((= nan nan) => T, (< nan 1) => T): test bits.
(defun %nan-p (x)
  #+ccl (and (floatp x) (ccl::nan-or-infinity-p x)
             (not (eql x +xp-inf+)) (not (eql x +xp-ninf+)))
  #-ccl (/= x x))
(defun %inf-p (x) (and (not (%nan-p x)) (> (abs x) most-positive-double-float)))

(defstruct (xpath-index (:conc-name %ix-))
  (root nil)
  (parent (make-hash-table :test 'eq))
  (order (make-hash-table :test 'eq))
  (children (make-hash-table :test 'eq))
  (text (make-hash-table :test 'eq))
  (attrs (make-hash-table :test 'eq))
  (namespaces (make-hash-table :test 'eq)))

(defun %text-piece-p (c)
  (or (xml-text-p c) (xml-cdata-p c) (stringp c)))

(defun %text-piece-data (c)
  (cond ((xml-text-p c) (xml-text-data c))
        ((xml-cdata-p c) (xml-cdata-data c))
        (t c)))

(defun %xmlns-attr-p (a)
  (or (equal (xml-attribute-namespace-uri a) +xmlns-ns-uri+)
      (equal (xml-attribute-prefix a) "xmlns")
      (and (null (xml-attribute-prefix a))
           (string= (xml-attribute-local-name a) "xmlns"))))

(defun %raw-children (node)
  (cond ((xml-document-p node) (xml-document-children node))
        ((xml-element-p node) (xml-element-children node))
        (t nil)))

(defun %scope-with-decls (scope element)
  (dolist (d (xml-element-namespace-decls element) scope)
    (let ((prefix (or (xml-namespace-prefix d) "")))
      (setf scope (cons (cons prefix (xml-namespace-uri d))
                        (remove prefix scope :key #'car :test #'string=))))))

(defun build-xpath-index (root)
  "Index the tree under ROOT (an xml-document or xml-element)."
  (let ((ix (make-xpath-index :root root))
        (counter 0))
    (labels ((walk (node parent scope)
               (when parent (setf (gethash node (%ix-parent ix)) parent))
               (when (xml-element-p node)
                 (setf scope (%scope-with-decls scope node))
                 (let ((nss (loop for (prefix . uri) in (reverse scope)
                                  unless (string= uri "")
                                    collect (make-instance 'xml-namespace
                                                           :prefix prefix :uri uri))))
                   (setf (gethash node (%ix-namespaces ix)) nss)
                   (dolist (ns nss)
                     (setf (gethash ns (%ix-parent ix)) node)))
                 (let ((attrs (remove-if #'%xmlns-attr-p (xml-element-attributes node))))
                   (setf (gethash node (%ix-attrs ix)) attrs)
                   (dolist (a attrs)
                     (setf (gethash a (%ix-parent ix)) node))))
               (let ((kids '()) (run '()))
                 (flet ((flush ()
                          (when run
                            (let* ((pieces (reverse run))
                                   (data (apply #'concatenate 'string
                                                (mapcar #'%text-piece-data pieces))))
                              (when (plusp (length data))
                                (let ((lead (first pieces)))
                                  (setf (gethash lead (%ix-text ix)) data)
                                  (setf (gethash lead (%ix-parent ix)) node)
                                  (push lead kids))))
                            (setf run '()))))
                   (dolist (c (%raw-children node))
                     (cond
                       ((%text-piece-p c) (push c run))
                       ((or (xml-element-p c) (xml-comment-p c) (xml-pi-p c))
                        (flush)
                        (if (xml-element-p c)
                            (progn (push c kids) (walk c node scope))
                            (progn (setf (gethash c (%ix-parent ix)) node)
                                   (push c kids))))
                       (t nil)))
                   (flush))
                 (setf (gethash node (%ix-children ix)) (nreverse kids)))))
      (walk root nil (list (cons "xml" +xml-ns-uri+))))
    ;; document order: preorder; element, its namespaces, attributes, children
    (labels ((renumber (node)
               (setf (gethash node (%ix-order ix)) (incf counter))
               (when (xml-element-p node)
                 (dolist (ns (gethash node (%ix-namespaces ix)))
                   (setf (gethash ns (%ix-order ix)) (incf counter)))
                 (dolist (a (gethash node (%ix-attrs ix)))
                   (setf (gethash a (%ix-order ix)) (incf counter))))
               (dolist (c (gethash node (%ix-children ix)))
                 (renumber c))))
      (renumber root))
    ix))

(defun %node-kind (ix node)
  (cond ((eq node (%ix-root ix)) (if (xml-element-p node) :element :root))
        ((xml-element-p node) :element)
        ((xml-attribute-p node) :attribute)
        ((xml-namespace-p node) :namespace)
        ((%text-piece-p node) :text)
        ((xml-comment-p node) :comment)
        ((xml-pi-p node) :pi)
        ((xml-document-p node) :root)
        (t nil)))

(defun %x-children (ix node) (gethash node (%ix-children ix)))
(defun %x-parent (ix node) (gethash node (%ix-parent ix)))
(defun %x-order (ix node)
  (or (gethash node (%ix-order ix))
      (error 'xpath-error :message (format nil "node ~S is not in the indexed tree" node))))

(defun %string-value (ix node)
  (case (%node-kind ix node)
    ((:root :element)
     (with-output-to-string (s)
       (labels ((walk (n)
                  (dolist (c (%x-children ix n))
                    (cond ((xml-element-p c) (walk c))
                          ((%text-piece-p c) (write-string (gethash c (%ix-text ix)) s))))))
         (walk node))))
    (:attribute (xml-attribute-value node))
    (:namespace (xml-namespace-uri node))
    (:text (gethash node (%ix-text ix)))
    (:comment (xml-comment-data node))
    (:pi (xml-pi-data node))
    (t "")))

(defun %sort-nodes (ix nodes)
  "NODES in document order, duplicates removed."
  (let ((seen (make-hash-table :test 'eq)) (out '()))
    (dolist (n nodes)
      (unless (gethash n seen)
        (setf (gethash n seen) t)
        (push n out)))
    (sort out #'< :key (lambda (n) (%x-order ix n)))))

;;; --- axes (each returns nodes in axis order) -------------------------------

(defun %descendants (ix node &optional self)
  (let ((out '()))
    (labels ((walk (n)
               (push n out)
               (dolist (c (%x-children ix n)) (walk c))))
      (if self
          (walk node)
          (dolist (c (%x-children ix node)) (walk c))))
    (nreverse out)))

(defun %ancestors (ix node &optional self)
  "Nearest first."
  (let ((out (loop for p = (%x-parent ix node) then (%x-parent ix p)
                   while p collect p)))
    (if self (cons node out) out)))

(defun %attribute-like-p (ix node)
  (member (%node-kind ix node) '(:attribute :namespace)))

(defun %following-siblings (ix node)
  (unless (%attribute-like-p ix node)
    (let ((p (%x-parent ix node)))
      (and p (rest (member node (%x-children ix p)))))))

(defun %preceding-siblings (ix node)
  (unless (%attribute-like-p ix node)
    (let ((p (%x-parent ix node)))
      (and p (reverse (ldiff (%x-children ix p) (member node (%x-children ix p))))))))

(defun %following (ix node)
  (let ((out '()) (start node))
    (when (%attribute-like-p ix node)
      (setf start (%x-parent ix node))
      (setf out (reverse (%descendants ix start))))
    (loop for a = start then (%x-parent ix a)
          while a
          do (dolist (s (%following-siblings ix a))
               (dolist (d (%descendants ix s t)) (push d out))))
    (nreverse out)))

(defun %preceding (ix node)
  "Reverse document order."
  (let ((start (if (%attribute-like-p ix node) (%x-parent ix node) node))
        (out '()))
    (loop for a = start then (%x-parent ix a)
          while a
          do (dolist (s (%preceding-siblings ix a))
               (dolist (d (reverse (%descendants ix s t))) (push d out))))
    (nreverse out)))

(defun %axis-nodes (ix axis node)
  (ecase axis
    (:child (%x-children ix node))
    (:descendant (%descendants ix node))
    (:descendant-or-self (%descendants ix node t))
    (:parent (let ((p (%x-parent ix node))) (and p (list p))))
    (:ancestor (%ancestors ix node))
    (:ancestor-or-self (%ancestors ix node t))
    (:following-sibling (%following-siblings ix node))
    (:preceding-sibling (%preceding-siblings ix node))
    (:following (%following ix node))
    (:preceding (%preceding ix node))
    (:attribute (and (xml-element-p node) (gethash node (%ix-attrs ix))))
    (:namespace (and (xml-element-p node) (gethash node (%ix-namespaces ix))))
    (:self (list node))))

(defun %principal-kind (axis)
  (case axis (:attribute :attribute) (:namespace :namespace) (t :element)))

(defun %node-name-parts (node)
  "(values namespace-uri local-name) of an element, attribute or namespace node."
  (cond ((xml-element-p node)
         (values (xml-element-namespace-uri node) (xml-element-local-name node)))
        ((xml-attribute-p node)
         (values (xml-attribute-namespace-uri node) (xml-attribute-local-name node)))
        ((xml-namespace-p node)
         (values nil (or (xml-namespace-prefix node) "")))
        ((xml-pi-p node) (values nil (xml-pi-target node)))
        (t (values nil ""))))

(defun %uri= (a b)
  (string= (or a "") (or b "")))

(defun %node-test-p (ix test axis node)
  (let ((kind (%node-kind ix node)))
    (ecase (first test)
      (:any (eq kind (%principal-kind axis)))
      (:ns-any (and (eq kind (%principal-kind axis))
                    (%uri= (%node-name-parts node) (second test))))
      (:name (and (eq kind (%principal-kind axis))
                  (multiple-value-bind (uri local) (%node-name-parts node)
                    (and (string= local (third test))
                         (%uri= uri (second test))))))
      (:type (ecase (second test)
               (:node t)
               (:text (eq kind :text))
               (:comment (eq kind :comment))
               (:pi (eq kind :pi))))
      (:pi (and (eq kind :pi) (string= (xml-pi-target node) (second test)))))))
