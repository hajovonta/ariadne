;;;; run-sparql-w3c.lisp — W3C SPARQL query conformance tests
;;;;
;;;; sbcl --load ~/quicklisp/setup.lisp --load run-sparql-w3c.lisp --run-all [--suite S]
;;;;
;;;; S is sparql11 (the default: the SPARQL 1.1 query categories in
;;;; *w3c-categories*), sparql10 (the SPARQL 1.0 query suite), update (the
;;;; SPARQL 1.1 Update evaluation and syntax tests, *w3c-update-categories*)
;;;; or all (the three suites).
;;;; Datasets: qt:data files are loaded into the default graph and
;;;; qt:graphData files as named graphs; files named by FROM / FROM NAMED in
;;;; the query are loaded and passed as named graphs, keyed by the IRI as
;;;; written, and Ariadne builds the dataset from them.
;;;;
;;;; A QueryEvaluationTest passes when the actual results equal the expected
;;;; results:
;;;; - SELECT: the same multiset of solutions. Each solution is compared
;;;;   variable by variable as RDF terms; blank nodes match under one
;;;;   consistent one-to-one mapping for the whole result. With an explicit
;;;;   projection, the projected variables must also match the expected
;;;;   head (for SELECT *, Ariadne does not report never-bound variables, so
;;;;   only the solutions are compared).
;;;; - ASK: the same boolean.
;;;; - CONSTRUCT: isomorphic graphs.
;;;; RDF term equality: IRIs and blank nodes as above. Literals need the
;;;; same datatype and language tag (xsd:string for simple literals), and
;;;; the same lexical form, except that numeric and boolean literals are
;;;; compared by value (Ariadne keeps the value, not the lexical form, so
;;;; "01"^^xsd:integer and "1"^^xsd:integer can't be told apart). A value
;;;; held as a single or double float equals a decimal when it is the float
;;;; nearest to it.
;;;; ORDER BY: the sequence of the sort keys must match the expected
;;;; results row by row (rows that tie on the keys may come in any order).
;;;; Only keys that are projected variables can be checked; a query whose
;;;; keys are all expressions or unprojected variables is not checked for
;;;; order. A result set in Turtle without rs:index has no order either.
;;;; Variable names are compared case-insensitively: a variable that a
;;;; query spells in one way only is bound to its upcased symbol (?w is
;;;; ?W), as Ariadne's result binding keys always were, so the spelling
;;;; the expected results use can't be recovered from the symbol. Two
;;;; spellings that differ only in case are two variables (group03 has ?s
;;;; and ?S and projects ?S); a test projecting both would not be checked
;;;; correctly, and none in these suites does.
;;;; Positive and negative syntax tests check that the query parses or is
;;;; rejected; when the test's file is a .ru file (and for the Update syntax
;;;; test types) it is parsed as an Update request with parse-sparql-update.
;;;;
;;;; An UpdateEvaluationTest loads the graph store of mf:action (ut:data
;;;; files into the default graph, each ut:graphData ut:graph file as the
;;;; named graph whose IRI is its rdfs:label), runs the ut:request with
;;;; sparql-update and compares the store with the one mf:result describes
;;;; in the same way (no ut:data = an empty default graph). It passes when
;;;; the default graph and every expected named graph are isomorphic to the
;;;; actual ones (term comparison as above; a missing graph counts as
;;;; empty) and every other actual named graph is empty. A test whose
;;;; ut:result is not ut:success passes when the request signals an error.

(require :asdf)
(asdf:load-system :ariadne)
(in-package :ariadne)

(defvar *sbase* (merge-pathnames "test-data/rdf-tests/sparql/sparql11/"
                                 (asdf:system-source-directory :ariadne)))

(defparameter *w3c-categories*
  '("bind" "bindings" "cast" "construct" "exists" "functions" "grouping" "negation"
    "project-expression" "property-path" "subquery" "syntax-query" "aggregates"))

(defparameter *w3c-sparql10-categories*
  '("basic" "triple-match" "open-world" "algebra" "bnode-coreference" "optional"
    "optional-filter" "graph" "dataset" "type-promotion" "cast" "boolean-effective-value"
    "bound" "expr-builtin" "expr-ops" "expr-equals" "regex" "i18n" "construct" "ask"
    "distinct" "sort" "solution-seq" "reduced"
    "syntax-sparql1" "syntax-sparql2" "syntax-sparql3" "syntax-sparql4" "syntax-sparql5")
  "The directories included by sparql10/manifest-evaluation.ttl and manifest-syntax.ttl.")

(defparameter *w3c-update-categories*
  '("add" "basic-update" "clear" "copy" "delete" "delete-data" "delete-insert"
    "delete-where" "drop" "move" "syntax-update-1" "syntax-update-2" "update-silent")
  "The SPARQL 1.1 Update directories (manifest-sparql11-update.ttl and the
two Update syntax directories).")

(defparameter *w3c-suites*
  `(("sparql11" "test-data/rdf-tests/sparql/sparql11/" ,*w3c-categories*)
    ("sparql10" "test-data/rdf-tests/sparql/sparql10/" ,*w3c-sparql10-categories*)
    ("update" "test-data/rdf-tests/sparql/sparql11/" ,*w3c-update-categories*))
  "(name directory categories) for each suite --suite can select.")

(defvar *w3c-verbose* t "Print a reason for each failure.")

(defun slurp (path)
  (uiop:read-file-string path))

;;; --------------------------------------------------------------------
;;; RDF terms: (:iri string) (:bnode label) (:literal lexical datatype lang)
;;; (:invalid description) for values that are not RDF terms. NIL = unbound.
;;; --------------------------------------------------------------------

(defparameter +w3c-numeric-types+
  (mapcar (lambda (n) (concatenate 'string "http://www.w3.org/2001/XMLSchema#" n))
          '("integer" "decimal" "float" "double" "nonPositiveInteger" "negativeInteger"
            "long" "int" "short" "byte" "nonNegativeInteger" "unsignedLong" "unsignedInt"
            "unsignedShort" "unsignedByte" "positiveInteger")))

(defun w3c-literal (lexical datatype lang)
  (list :literal lexical
        (cond (lang +rdf-langstring+)
              ((or (null datatype) (string= datatype "")) +xsd-string+)
              (t datatype))
        (when lang (string-downcase lang))))

(defun w3c-lexical (x)
  (cond ((stringp x) x)
        ((eq x t) "true")
        ((null x) "false")
        ((integerp x) (princ-to-string x))
        ((rationalp x) (princ-to-string x))
        ((floatp x) (let ((*read-default-float-format* (type-of x))) (princ-to-string x)))
        (t (princ-to-string x))))

(defun w3c-term-of-value (v &key (nil-is :unbound))
  "Ariadne value -> RDF term. NIL-IS :unbound (solution values) or
:false (triple objects, where NIL can only be the boolean false)."
  (cond ((null v) (if (eq nil-is :false) (w3c-literal "false" +xsd-boolean+ nil) nil))
        ((eq v t) (w3c-literal "true" +xsd-boolean+ nil))
        ((variable-p v) (list :invalid (format nil "unbound variable ~A as a value" v)))
        ((rdf-literal-p v)
         (w3c-literal (literal-lexical-form v) (rdf-literal-datatype v) (rdf-literal-language v)))
        ((stringp v) (if (and (> (length v) 1) (string= "_:" v :end2 2))
                         (list :bnode v)
                         (list :iri v)))
        ((integerp v) (w3c-literal (princ-to-string v) +xsd-integer+ nil))
        ((realp v) (w3c-literal (w3c-lexical v) +xsd-decimal+ nil))
        (t (list :invalid (prin1-to-string v)))))

(defun w3c-parse-number (lexical)
  "Exact rational value of an XSD numeric lexical form, or NIL."
  (let ((s (string-trim " " lexical)))
    (multiple-value-bind (m regs)
        (cl-ppcre:scan-to-strings "^([+-]?)(\\d*)(?:\\.(\\d*))?(?:[eE]([+-]?\\d+))?$" s)
      (when (and m (or (plusp (length (aref regs 1)))
                       (and (aref regs 2) (plusp (length (aref regs 2))))))
        (let* ((int (aref regs 1)) (frac (or (aref regs 2) ""))
               (mant (parse-integer (concatenate 'string "0" int frac)))
               (exp (- (if (aref regs 3) (parse-integer (aref regs 3)) 0) (length frac))))
          (* (if (string= (aref regs 0) "-") -1 1) mant (expt 10 exp)))))))

(defun w3c-literal-value (lexical datatype)
  "Numeric or boolean value of a literal, or :none."
  (cond ((member datatype +w3c-numeric-types+ :test #'string=)
         (or (w3c-parse-number lexical)
             ;; Ariadne's own lexical form of a float, e.g. 1.0e10, 1.5d0
             (let ((x (ignore-errors (let ((*read-eval* nil))
                                       (read-from-string (substitute #\e #\d (string-downcase lexical)))))))
               (if (realp x) (rational x) :none))))
        ((string= datatype +xsd-boolean+)
         (cond ((member lexical '("true" "1") :test #'string=) :true)
               ((member lexical '("false" "0") :test #'string=) :false)
               (t :none)))
        (t :none)))

(defun w3c-number-equal (actual-lex expected-lex)
  "Compare by value; a float equals the decimal it is nearest to."
  (let ((a (w3c-literal-value actual-lex +xsd-decimal+))
        (e (w3c-literal-value expected-lex +xsd-decimal+)))
    (and (rationalp a) (rationalp e)
         (or (= a e)
             (let ((af (ignore-errors (let ((*read-eval* nil))
                                        (read-from-string (substitute #\e #\d (string-downcase actual-lex)))))))
               (and (floatp af) (= af (coerce e (type-of af)))))))))

(defun w3c-literal-equal (a e)
  "A, E: (:literal lexical datatype lang). The actual lexical form is the
one the data was written with when Ariadne kept it (literal-lexical-form).
Numbers and booleans are still compared by value: the expected results
write numbers in forms other than the data's (0.0 for the double 0E1 in
cast/data.ttl, 2.0E-1 for the MIN of 2E-1) and computed values in forms
Ariadne doesn't produce (\"0\"^^xsd:float, 1.0E0), so an exact comparison
would reject correct results."
  (destructuring-bind (al adt alang) (rest a)
    (destructuring-bind (el edt elang) (rest e)
      (and (string= adt edt)
           (equal alang elang)
           (or (string= al el)
               (cond ((member edt +w3c-numeric-types+ :test #'string=) (w3c-number-equal al el))
                     ((string= edt +xsd-boolean+)
                      (let ((av (w3c-literal-value al edt)))
                        (and (not (eq av :none)) (eq av (w3c-literal-value el edt)))))
                     (t nil)))))))

(defun w3c-term-equal (a e bmap)
  "Compare actual term A with expected term E. BMAP: alist expected-bnode
-> actual-bnode. Returns (values matched-p new-bmap)."
  (cond ((and (null a) (null e)) (values t bmap))
        ((or (null a) (null e)) (values nil bmap))
        ((and (eq (first e) :bnode) (eq (first a) :bnode))
         (let ((m (assoc (second e) bmap :test #'string=))
               (r (rassoc (second a) bmap :test #'string=)))
           (cond ((and m (string= (cdr m) (second a))) (values t bmap))
                 ((or m r) (values nil bmap))
                 (t (values t (acons (second e) (second a) bmap))))))
        ((not (eq (first a) (first e))) (values nil bmap))
        ((eq (first e) :iri) (values (string= (second a) (second e)) bmap))
        ((eq (first e) :literal) (values (w3c-literal-equal a e) bmap))
        (t (values nil bmap))))

;;; --------------------------------------------------------------------
;;; Expected results
;;; --------------------------------------------------------------------

(defun w3c-child-elements (el &optional local-name)
  (let ((out nil))
    (stp:do-children (c el)
      (when (and (typep c 'stp:element)
                 (or (null local-name) (string= (stp:local-name c) local-name)))
        (push c out)))
    (nreverse out)))

(defun w3c-srx-term (el)
  (let ((name (stp:local-name el)))
    (cond ((string= name "uri") (list :iri (stp:string-value el)))
          ((string= name "bnode") (list :bnode (concatenate 'string "_:" (stp:string-value el))))
          ((string= name "literal")
           (w3c-literal (stp:string-value el)
                        (stp:attribute-value el "datatype")
                        (stp:attribute-value el "lang" "http://www.w3.org/XML/1998/namespace")))
          (t (list :invalid name)))))

(defun parse-srx (path)
  "Expected SPARQL XML results: (values :boolean value) or
(values :solutions rows head-vars); a row is an alist (name . term)."
  (let* ((root (stp:document-element (cxml:parse (slurp path) (stp:make-builder))))
         (boolean (first (w3c-child-elements root "boolean"))))
    (if boolean
        (values :boolean (string= (string-trim " " (stp:string-value boolean)) "true"))
        (let ((head (mapcar (lambda (v) (stp:attribute-value v "name"))
                            (mapcan (lambda (h) (w3c-child-elements h "variable"))
                                    (w3c-child-elements root "head"))))
              (rows nil))
          (dolist (results (w3c-child-elements root "results"))
            (dolist (r (w3c-child-elements results "result"))
              (push (mapcar (lambda (b)
                              (cons (stp:attribute-value b "name")
                                    (w3c-srx-term (first (w3c-child-elements b)))))
                            (w3c-child-elements r "binding"))
                    rows)))
          (values :solutions (nreverse rows) head)))))

(defun parse-srj (path)
  "Expected SPARQL JSON results, same values as PARSE-SRX."
  (let ((json (com.inuoe.jzon:parse (slurp path))))
    (multiple-value-bind (bool present) (gethash "boolean" json)
      (if present
          (values :boolean (eq bool t))
          (values :solutions
                  (map 'list
                       (lambda (b)
                         (let ((alist nil))
                           (maphash (lambda (k v)
                                      (let ((type (gethash "type" v)) (value (gethash "value" v)))
                                        (push (cons k (cond ((equal type "uri") (list :iri value))
                                                            ((equal type "bnode") (list :bnode (concatenate 'string "_:" value)))
                                                            (t (w3c-literal value (gethash "datatype" v)
                                                                            (gethash "xml:lang" v)))))
                                              alist)))
                                    b)
                           alist))
                       (gethash "bindings" (gethash "results" json)))
                  (coerce (gethash "vars" (gethash "head" json)) 'list))))))

(defparameter +rs+ "http://www.w3.org/2001/sw/DataAccess/tests/result-set#")

(defvar *w3c-expected-ordered* t
  "Set by the expected-result parsers: is the expected sequence ordered?")

(defvar *w3c-order-checked* 0
  "How many passing results were also checked for ORDER BY order.")

(defun w3c-indexed-solutions (g rs)
  "rs:solution triples of RS, by rs:index when every solution has one."
  (let* ((sols (get-triples g :subject rs :predicate (concatenate 'string +rs+ "solution")))
         (idx (mapcar (lambda (tr)
                        (let ((i (first (get-triples g :subject (triple-object tr)
                                                       :predicate (concatenate 'string +rs+ "index")))))
                          (and i (lit-val (triple-object i)))))
                      sols)))
    (if (and sols (every #'integerp idx))
        (progn (setf *w3c-expected-ordered* t)
               (mapcar #'cdr (sort (mapcar #'cons idx sols) #'< :key #'car)))
        (progn (setf *w3c-expected-ordered* nil) sols))))

(defun w3c-import-rdf-xml (g data base-uri)
  "IMPORT-RDF-XML with plain literals as xsd:string literals (by default
the importer keeps them as Lisp strings, which look like IRIs)."
  (import-rdf-xml g data :base-uri base-uri :string-literals t))

(defun parse-expected-graph (path &key rdf-xml)
  "Expected results in Turtle (or RDF/XML with RDF-XML): a result set
encoded in RDF (values :solutions rows head) or :boolean, else a graph
(values :graph graph)."
  (let ((g (make-graph)))
    (if rdf-xml
        (w3c-import-rdf-xml g (slurp path) (file-namestring path))
        (import-turtle g (slurp path)))
    (let ((rs (triple-subject (or (first (get-triples g :predicate "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
                                                        :object (concatenate 'string +rs+ "ResultSet")))
                                  (return-from parse-expected-graph (values :graph g))))))
      (flet ((obj (s p) (triple-object (first (get-triples g :subject s :predicate (concatenate 'string +rs+ p))))))
        (let ((bool (get-triples g :subject rs :predicate (concatenate 'string +rs+ "boolean"))))
          (if bool
              (values :boolean (eq (lit-val (triple-object (first bool))) t))
              (values :solutions
                      (mapcar (lambda (sol)
                                (mapcar (lambda (b)
                                          (cons (lit-val (obj b "variable"))
                                                (w3c-term-of-value (obj b "value") :nil-is :false)))
                                        (mapcar #'triple-object
                                                (get-triples g :subject (triple-object sol)
                                                               :predicate (concatenate 'string +rs+ "binding")))))
                              (w3c-indexed-solutions g rs))
                      (mapcar (lambda (tr) (lit-val (triple-object tr)))
                              (get-triples g :subject rs :predicate (concatenate 'string +rs+ "resultVariable"))))))))))

(defun parse-expected (dir rf)
  "Parse expected result file in any supported format."
  (let ((path (merge-pathnames rf dir))
        (rf-str (lit-val rf)))
    (cond
      ((cl-ppcre:scan "\\.srx$" rf-str) (parse-srx path))
      ((cl-ppcre:scan "\\.srj$" rf-str) (parse-srj path))
      ((cl-ppcre:scan "\\.ttl$" rf-str) (parse-expected-graph path))
      ((cl-ppcre:scan "\\.rdf$" rf-str) (parse-expected-graph path :rdf-xml t))
      (t :unknown))))

;;; --------------------------------------------------------------------
;;; Comparison
;;; --------------------------------------------------------------------

(defun w3c-row-match (actual expected names bmap)
  "Match ACTUAL row against EXPECTED row on NAMES. Returns (values ok bmap)."
  (dolist (n names (values t bmap))
    (multiple-value-bind (ok new)
        (w3c-term-equal (cdr (assoc n actual :test #'string-equal))
                        (cdr (assoc n expected :test #'string-equal))
                        bmap)
      (unless ok (return (values nil bmap)))
      (setf bmap new))))

(defun w3c-match-rows (actual expected names)
  "Is there a one-to-one matching of ACTUAL and EXPECTED rows under one
consistent blank-node mapping? Backtracking search, bounded."
  (let ((budget 200000))
    (labels ((rec (as es bmap)
               (when (minusp (decf budget)) (return-from w3c-match-rows :too-hard))
               (if (null as)
                   (null es)
                   (loop for e in es
                         thereis (multiple-value-bind (ok new) (w3c-row-match (first as) e names bmap)
                                   (and ok (rec (rest as) (remove e es :count 1 :test #'eq) new)))))))
      (and (= (length actual) (length expected))
           (rec actual expected nil)))))

(defun w3c-distinct-rows (rows names)
  "ROWS without duplicates (blank nodes compared by label)."
  (remove-duplicates rows :test (lambda (a b) (w3c-row-match a b names nil))))

(defun w3c-graph-isomorphic-p (actual expected)
  "ACTUAL, EXPECTED: lists of (s p o) term triples."
  (let ((budget 200000))
    (labels ((triple-match (a e bmap)
               (let ((ok t))
                 (loop for x in a for y in e while ok
                       do (multiple-value-setq (ok bmap) (w3c-term-equal x y bmap)))
                 (values ok bmap)))
             (rec (as es bmap)
               (when (minusp (decf budget)) (return-from w3c-graph-isomorphic-p :too-hard))
               (if (null as)
                   (null es)
                   (loop for e in es
                         thereis (multiple-value-bind (ok new) (triple-match (first as) e bmap)
                                   (and ok (rec (rest as) (remove e es :count 1 :test #'eq) new)))))))
      (let ((actual (remove-duplicates actual :test #'equal))
            (expected (remove-duplicates expected :test #'equal)))
        (and (= (length actual) (length expected))
             (rec actual expected nil))))))

(defun w3c-graph-terms (g)
  (mapcar (lambda (tr) (list (w3c-term-of-value (triple-subject tr))
                             (w3c-term-of-value (triple-predicate tr))
                             (w3c-term-of-value (triple-object tr) :nil-is :false)))
          (get-triples g)))

(defun w3c-internal-var-p (v)
  "Variables Ariadne introduces itself (blank nodes in patterns, HAVING
aggregates, collections), which SELECT * must not return."
  (let ((n (symbol-name v))) (and (> (length n) 1) (char= (char n 1) #\_))))

(defun w3c-order-key-names (query)
  "Names of the top-level ORDER BY keys of QUERY that are variables (also
under ASC / DESC), or NIL if it has no ORDER BY. :none if no key is a
variable."
  (let* ((*package* (find-package :ariadne))
         (parsed (parse-sparql query))
         (clause (find-if (lambda (c) (and (consp c) (symbolp (car c)) (sym-name-equal (car c) "ORDER-BY")))
                          (cddr parsed))))
    (when clause
      (let ((names (loop for c in (second clause)
                         for v = (if (and (consp c) (symbolp (car c))
                                          (member (symbol-name (car c)) '("ASC" "DESC") :test #'string-equal))
                                     (second c) c)
                         while (variable-p v)  ; keys after an expression can't be checked
                         collect (string-left-trim "?" (symbol-name v)))))
        (or names :none)))))

(defun w3c-order-matches-p (rows expected keys)
  "Do ROWS and EXPECTED have the same sequence of values for KEYS?"
  (every (lambda (a e)
           (every (lambda (k) (w3c-term-equal (cdr (assoc k a :test #'string-equal))
                                              (cdr (assoc k e :test #'string-equal))
                                              nil))
                  keys))
         rows expected))

(defun w3c-actual-select (g query named)
  "(values rows names explicit-projection-p) for a SELECT query."
  (multiple-value-bind (mus form vars) (sparql-solutions g query named)
    (declare (ignore form))
    (let* ((star (or (eq vars '*) (equal vars '("*"))))
           (vs (if star
                   (remove-if #'w3c-internal-var-p
                              (remove-duplicates (loop for mu in mus append (mapcar #'car mu))))
                   (mapcar (lambda (v) (if (consp v) (second v) v)) vars))))
      (values (mapcar (lambda (mu)
                        (mapcar (lambda (v)
                                  (cons (string-left-trim "?" (symbol-name v))
                                        (w3c-term-of-value (cdr (assoc v mu)))))
                                vs))
                      mus)
              (mapcar (lambda (v) (string-left-trim "?" (symbol-name v))) vs)
              (not star)))))

(defvar *w3c-load-count* 0)

(defun w3c-load-graph (g file dir)
  "Load FILE into G. Blank nodes get labels unique to this load: Ariadne's
importers keep document labels (and number [] from 1 each time), but
blank nodes of different documents are different nodes."
  (let ((path (merge-pathnames file dir))
        (tmp (make-graph))
        (tag (incf *w3c-load-count*)))
    (when (probe-file path)
      (if (cl-ppcre:scan "\\.rdf$" file)
          (w3c-import-rdf-xml tmp (slurp path) file)
          (import-turtle tmp (slurp path) :base-uri file))
      (flet ((term (x) (if (blank-node-p x) (format nil "_:f~D_~A" tag (subseq x 2)) x)))
        (dolist (tr (get-triples tmp))
          (add-triple g (term (triple-subject tr)) (triple-predicate tr) (term (triple-object tr))))))))

(defun w3c-query-dataset-files (query)
  "IRIs written in the FROM and FROM NAMED clauses of QUERY."
  (let ((files nil))
    (cl-ppcre:do-register-groups (iri)
        ("(?i)\\bFROM\\s+(?:NAMED\\s+)?<([^>]*)>" query)
      (pushnew iri files :test #'equal))
    (nreverse files)))

(defvar *w3c-lax-cardinality* nil
  "True for a test with mf:resultCardinality mf:LaxCardinality (REDUCED):
solutions are compared as sets, duplicates ignored.")

(defun run-one-eval-test (dir qf df rf &optional graph-data-files)
  "Run one evaluation test with a 5 s timeout. DF is a data file or a list
of them. Returns :pass, :skip, or (values :fail reason)."
  (handler-case
      (#+sbcl sb-ext:with-timeout #+sbcl 5
       #-sbcl progn
        (multiple-value-bind (kind expected head)
            (progn (setf *w3c-expected-ordered* t) (parse-expected dir rf))
          (when (eq kind :unknown) (return-from run-one-eval-test :skip))
          (let ((g (make-graph))
                (named nil)
                (query (slurp (merge-pathnames qf dir))))
            (dolist (f (if (listp df) df (list df)))
              (w3c-load-graph g f dir))
            (dolist (gf graph-data-files)
              (let ((ng (make-graph)))
                (w3c-load-graph ng gf dir)
                (push (cons gf ng) named)))
            (dolist (iri (w3c-query-dataset-files query))
              (unless (assoc iri named :test #'equal)
                (let ((ng (make-graph)))
                  (w3c-load-graph ng iri dir)
                  (push (cons iri ng) named))))
            (ecase kind
              (:boolean
               (let ((actual (not (null (sparql-via-algebra g query named)))))
                 (if (eq actual expected) :pass
                     (values :fail (format nil "ASK returned ~A" actual)))))
              (:graph
               (let* ((actual (mapcar (lambda (tr) (list (w3c-term-of-value (first tr))
                                                         (w3c-term-of-value (second tr))
                                                         (w3c-term-of-value (third tr) :nil-is :false)))
                                      (sparql-via-algebra g query named)))
                      (r (w3c-graph-isomorphic-p actual (w3c-graph-terms expected))))
                 (case r
                   ((t) :pass)
                   (:too-hard (values :fail "graph comparison exceeded its search budget"))
                   (t (values :fail (format nil "graph not isomorphic: ~D triples, expected ~D"
                                            (length actual) (graph-count expected)))))))
              (:solutions
               (multiple-value-bind (rows names explicit) (w3c-actual-select g query named)
                 (let* ((all (remove-duplicates
                              (append names head (loop for r in expected append (mapcar #'car r)))
                              :test #'string-equal))
                        (r (if *w3c-lax-cardinality*
                               (w3c-match-rows (w3c-distinct-rows rows all) (w3c-distinct-rows expected all) all)
                               (w3c-match-rows rows expected all))))
                   (cond
                     ((and explicit head
                           (set-exclusive-or names head :test #'string-equal))
                      (values :fail (format nil "projected ~S, expected ~S" names head)))
                     ((eq r t)
                      (let* ((order (w3c-order-key-names query))
                             (keys (and (consp order)
                                        (remove-if-not (lambda (k) (member k names :test #'string-equal)) order))))
                        (cond ((or (null keys) (not *w3c-expected-ordered*)) :pass)
                              ((w3c-order-matches-p rows expected keys)
                               (incf *w3c-order-checked*) :pass)
                              (t (values :fail (format nil "solutions not in ORDER BY order (keys ~S)" keys))))))
                     ((eq r :too-hard) (values :fail "result comparison exceeded its search budget"))
                     ((/= (length rows) (length expected))
                      (values :fail (format nil "~D solutions, expected ~D" (length rows) (length expected))))
                     (t
                      (let ((missing (find-if-not (lambda (e) (some (lambda (a) (w3c-row-match a e all nil)) rows))
                                                  expected)))
                        (values :fail (format nil "same count, different solutions; e.g. no match for ~S"
                                              missing))))))))))))
    (error (e)
      (values :fail (let ((msg (handler-case (princ-to-string e) (error () ""))))
                      (format nil "error: ~A: ~A" (type-of e)
                              (subseq msg 0 (min 160 (length msg)))))))
    #+sbcl (sb-ext:timeout () (values :fail "timeout"))))

;;; --------------------------------------------------------------------
;;; Manifest
;;; --------------------------------------------------------------------

(defparameter +mf+ "http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#")
(defparameter +qt+ "http://www.w3.org/2001/sw/DataAccess/tests/test-query#")

(defun w3c-report-failure (name reason)
  (format t "  FAIL  ~A~@[~%        ~A~]~%" name (when *w3c-verbose* reason)))

(defun w3c-manifest-entries (mg)
  "rdf:type triples of the tests listed in the manifest's mf:entries, in
list order (tests defined in the file but left out of mf:entries, e.g.
withdrawn ones, are not run). All typed tests if there is no list."
  (let* ((rdf "http://www.w3.org/1999/02/22-rdf-syntax-ns#")
         (head (let ((tr (first (get-triples mg :predicate (concatenate 'string +mf+ "entries")))))
                 (and tr (triple-object tr))))
         (types (get-triples mg :predicate (concatenate 'string rdf "type"))))
    (if (null head)
        types
        (loop for node = head
                then (triple-object (first (get-triples mg :subject node :predicate (concatenate 'string rdf "rest"))))
              until (or (null node) (equal node (concatenate 'string rdf "nil")))
              for item = (triple-object (first (get-triples mg :subject node :predicate (concatenate 'string rdf "first"))))
              append (remove-if-not (lambda (tr) (equal (triple-subject tr) item)) types)))))

(defparameter +ut+ "http://www.w3.org/2009/sparql/tests/test-update#")

(defun w3c-obj (mg s p)
  "The object of the first (S P ?) triple of the manifest graph MG, or NIL."
  (let ((tr (first (get-triples mg :subject s :predicate p))))
    (when tr (triple-object tr))))

(defun w3c-update-store (mg node dir)
  "The graph store the mf:action or mf:result NODE of a manifest describes:
(values default-graph named-alist). ut:data files go into the default
graph, each ut:graphData's ut:graph file into the named graph whose IRI
is its rdfs:label."
  (let ((g (make-graph)) (named nil))
    (when node
      (dolist (tr (get-triples mg :subject node :predicate (concatenate 'string +ut+ "data")))
        (w3c-load-graph g (triple-object tr) dir))
      (dolist (tr (get-triples mg :subject node :predicate (concatenate 'string +ut+ "graphData")))
        (let* ((gd (triple-object tr))
               (file (w3c-obj mg gd (concatenate 'string +ut+ "graph")))
               (iri (lit-val (w3c-obj mg gd "http://www.w3.org/2000/01/rdf-schema#label")))
               (ng (or (cdr (assoc iri named :test #'equal))
                       (let ((new (make-graph :name iri)))
                         (push (cons iri new) named)
                         new))))
          (when file (w3c-load-graph ng file dir)))))
    (values g (nreverse named))))

(defun w3c-compare-stores (g named eg enamed)
  "NIL if the actual store (G . NAMED) matches the expected (EG . ENAMED),
else a description of the first difference."
  (flet ((cmp (what actual expected)
           (let ((r (w3c-graph-isomorphic-p (w3c-graph-terms actual) (w3c-graph-terms expected))))
             (case r
               ((t) nil)
               (:too-hard (format nil "~A: graph comparison exceeded its search budget" what))
               (t (format nil "~A not isomorphic: ~D triples, expected ~D"
                          what (graph-count actual) (graph-count expected)))))))
    (or (cmp "default graph" g eg)
        (loop for (iri . expected) in enamed
              for actual = (cdr (assoc iri named :test #'equal))
              thereis (if actual
                          (cmp (format nil "graph <~A>" iri) actual expected)
                          (and (plusp (graph-count expected))
                               (format nil "graph <~A> missing, expected ~D triples"
                                       iri (graph-count expected)))))
        (loop for (iri . actual) in named
              thereis (and (not (assoc iri enamed :test #'equal))
                           (plusp (graph-count actual))
                           (format nil "graph <~A> has ~D triples, expected none"
                                   iri (graph-count actual)))))))

(defun run-one-update-test (mg dir test)
  "Run the UpdateEvaluationTest TEST of manifest graph MG with a 5 s
timeout. Returns :pass, :skip, or (values :fail reason)."
  (handler-case
      (#+sbcl sb-ext:with-timeout #+sbcl 5
       #-sbcl progn
        (let* ((act (w3c-obj mg test (concatenate 'string +mf+ "action")))
               (res (w3c-obj mg test (concatenate 'string +mf+ "result")))
               (req (and act (w3c-obj mg act (concatenate 'string +ut+ "request"))))
               (outcome (and res (w3c-obj mg res (concatenate 'string +ut+ "result"))))
               (must-fail (and outcome (not (equal outcome (concatenate 'string +ut+ "success"))))))
          (if (null req)
              :skip
              (multiple-value-bind (g named) (w3c-update-store mg act dir)
                (let ((request (slurp (merge-pathnames req dir))))
                  (if must-fail
                      (if (handler-case (progn (sparql-update g request named) t)
                            (error () nil))
                          (values :fail "the request succeeded, expected an error")
                          :pass)
                      (multiple-value-bind (count new-named) (sparql-update g request named)
                        (declare (ignore count))
                        (multiple-value-bind (eg enamed) (w3c-update-store mg res dir)
                          (let ((diff (w3c-compare-stores g new-named eg enamed)))
                            (if diff (values :fail diff) :pass))))))))))
    (error (e)
      (values :fail (let ((msg (handler-case (princ-to-string e) (error () ""))))
                      (format nil "error: ~A: ~A" (type-of e)
                              (subseq msg 0 (min 160 (length msg)))))))
    #+sbcl (sb-ext:timeout () (values :fail "timeout"))))

(defun w3c-parse-syntax-test-file (path)
  "Parse the action file of a syntax test: an Update request for .ru
files, else a query."
  (let ((text (slurp path)))
    (if (cl-ppcre:scan "\\.ru$" (namestring path))
        (parse-sparql-update text)
        (parse-sparql text))))

(defun run-category (cat)
  "Run one category. Returns (values pass fail skip)."
  (let* ((dir (merge-pathnames (format nil "~A/" cat) *sbase*))
         (mf (merge-pathnames "manifest.ttl" dir))
         (pass 0) (fail 0) (skip 0))
    (unless (probe-file mf) (return-from run-category (values 0 0 0)))
    (let ((mg (make-graph)))
      (handler-case (import-turtle mg (slurp mf)) (error () (return-from run-category (values 0 0 1))))
      (flet ((obj (s p) (let ((tr (first (get-triples mg :subject s :predicate p)))) (when tr (triple-object tr)))))
        (dolist (tr (w3c-manifest-entries mg))
          (let* ((subj (triple-subject tr))
                 (typ (triple-object tr))
                 (name (or (lit-val (obj subj (concatenate 'string +mf+ "name")))
                           (subseq subj (1+ (or (position #\# subj :from-end t) -1))))))
            (cond
              ((search "Manifest" typ) nil)
              ((equal typ (concatenate 'string +mf+ "QueryEvaluationTest"))
               (let* ((act (obj subj (concatenate 'string +mf+ "action")))
                      (qf (when act (obj act (concatenate 'string +qt+ "query"))))
                      (df (when act (mapcar #'triple-object
                                            (get-triples mg :subject act :predicate (concatenate 'string +qt+ "data")))))
                      (gfs (when act (mapcar #'triple-object
                                             (get-triples mg :subject act :predicate (concatenate 'string +qt+ "graphData")))))
                      (rf (obj subj (concatenate 'string +mf+ "result"))))
                 (if (not (and qf rf))
                     (progn (incf skip) (format t "  SKIP  ~A (no query or result)~%" name))
                     (multiple-value-bind (r reason)
                         (let ((*w3c-lax-cardinality*
                                 (equal (obj subj (concatenate 'string +mf+ "resultCardinality"))
                                        (concatenate 'string +mf+ "LaxCardinality"))))
                           (run-one-eval-test dir qf df rf gfs))
                       (case r
                         (:pass (incf pass))
                         (:skip (incf skip) (format t "  SKIP  ~A (result format)~%" name))
                         (t (incf fail) (w3c-report-failure name reason)))))))
              ((equal typ (concatenate 'string +mf+ "UpdateEvaluationTest"))
               (multiple-value-bind (r reason) (run-one-update-test mg dir subj)
                 (case r
                   (:pass (incf pass))
                   (:skip (incf skip) (format t "  SKIP  ~A (no ut:request)~%" name))
                   (t (incf fail) (w3c-report-failure name reason)))))
              ((member typ (list (concatenate 'string +mf+ "PositiveSyntaxTest11")
                                 (concatenate 'string +mf+ "PositiveSyntaxTest")
                                 (concatenate 'string +mf+ "PositiveUpdateSyntaxTest11"))
                       :test #'equal)
               (let ((qf (obj subj (concatenate 'string +mf+ "action"))))
                 (when qf
                   (handler-case
                       (#+sbcl sb-ext:with-timeout #+sbcl 5 #-sbcl progn
                        (w3c-parse-syntax-test-file (merge-pathnames qf dir)) (incf pass))
                     (error (e) (incf fail)
                       (w3c-report-failure name (format nil "rejected a valid query: ~A" e)))
                     #+sbcl (sb-ext:timeout () (incf fail) (w3c-report-failure name "timeout"))))))
              ((member typ (list (concatenate 'string +mf+ "NegativeSyntaxTest11")
                                 (concatenate 'string +mf+ "NegativeSyntaxTest")
                                 (concatenate 'string +mf+ "NegativeUpdateSyntaxTest11"))
                       :test #'equal)
               (let ((qf (obj subj (concatenate 'string +mf+ "action"))))
                 (when qf
                   (handler-case
                       (#+sbcl sb-ext:with-timeout #+sbcl 5 #-sbcl progn
                        (progn (w3c-parse-syntax-test-file (merge-pathnames qf dir))
                               (incf fail) (w3c-report-failure name "accepted an invalid query")))
                     (error () (incf pass))
                     #+sbcl (sb-ext:timeout () (incf fail) (w3c-report-failure name "timeout"))))))
              (t nil))))))
    (values pass fail skip)))

(defun run-suite (name)
  "Run every category of suite NAME (see *w3c-suites*). Returns (values
pass fail skip)."
  (destructuring-bind (dir cats) (rest (assoc name *w3c-suites* :test #'string-equal))
    (let ((*sbase* (merge-pathnames dir (asdf:system-source-directory :ariadne)))
          (*w3c-order-checked* 0)
          (tp 0) (tf 0) (ts 0))
      (dolist (cat cats)
        (format t "~%=== ~A ===~%" cat)
        (handler-case
            (multiple-value-bind (p f s) (run-category cat)
              (format t "  ~A pass, ~A fail, ~A skip~%" p f s)
              (incf tp p) (incf tf f) (incf ts s))
          (serious-condition (e) (format t "  CRASHED: ~A~%" (type-of e)))))
      (format t "~%=== TOTAL ~A: ~A/~A pass (~A skipped) ===~%" name tp (+ tp tf) ts)
      (format t "~A of the passing results were also checked for ORDER BY order.~%"
              *w3c-order-checked*)
      (values tp tf ts))))

;; Run when loaded directly
(when (member "--run-all" (uiop:raw-command-line-arguments) :test #'equal)
  (let* ((args (uiop:raw-command-line-arguments))
         (suite (or (second (member "--suite" args :test #'equal)) "sparql11")))
    (cond ((string-equal suite "all")
           (dolist (s *w3c-suites*) (run-suite (first s))))
          ((assoc suite *w3c-suites* :test #'string-equal) (run-suite suite))
          (t (format t "Unknown suite ~A; known: ~{~A~^, ~}, all~%" suite (mapcar #'first *w3c-suites*))))))
