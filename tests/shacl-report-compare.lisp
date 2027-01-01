;;;; tests/shacl-report-compare.lisp
;;;; Full compliance for the W3C SHACL test suite: compare a validation
;;;; report graph with the expected report of a test.
;;;;
;;;; The rules are those of the suite (data-shapes-test-suite/index.html,
;;;; "Validate RDF data"). EXPECTED is the mf:result node R of the
;;;; sht:Validate entry with its triples, the triples of each sh:result
;;;; value of R, and the blank-node structures of their sh:resultPath.
;;;; ACTUAL is the report graph built by SHACL-REPORT-GRAPH. On both sides
;;;; only these triples are compared: rdf:type sh:ValidationReport,
;;;; sh:conforms and sh:result on the report; rdf:type sh:ValidationResult,
;;;; sh:focusNode, sh:resultPath (with its blank-node structure),
;;;; sh:resultSeverity, sh:sourceConstraint, sh:sourceConstraintComponent,
;;;; sh:sourceShape and sh:value on each result. An actual sh:resultMessage
;;;; is kept only when the expected report has a sh:resultMessage with the
;;;; same object. Nested results (sh:detail) are not compared. The test
;;;; passes when the two are isomorphic.
;;;;
;;;; Design (a deliberate trade-off): a report is a tree (report -> results
;;;; -> path structures), so instead of a general graph isomorphism check
;;;; each result is turned into a canonical form, the sorted set of
;;;; (predicate . object) pairs in which a sh:resultPath blank node is
;;;; replaced by the canonical form of its structure, recursively. Two
;;;; reports match when sh:conforms and rdf:type agree and the multisets of
;;;; canonical results are equal. Report, result and path nodes are
;;;; therefore matched up to renaming. Any other blank node (a blank focus
;;;; node, value or source shape, for example _:b9751 in
;;;; core/node/class-002.ttl) comes from the same loaded test graph as the
;;;; expected report, because Turtle import keeps document labels, so it is
;;;; compared by label. That is stricter than isomorphism and can't give a
;;;; false pass, unless two files of one test use the same label for
;;;; different blank nodes.
;;;;
;;;; Literals are compared as RDF terms: same datatype and language tag
;;;; (xsd:string for simple literals) and the same value; a literal
;;;; written in a non-canonical lexical form (01, "1"^^xsd:boolean) keeps
;;;; that form, which must be equal too, so "01"^^xsd:integer does not
;;;; match 1. This mirrors w3c-term-of-value and
;;;; w3c-literal-equal in run-sparql-w3c.lisp, which is a standalone script
;;;; and can't be loaded here; the key function below is a simplified copy
;;;; that works on values (both sides come from the same Turtle parser).

(in-package #:ariadne/tests)

(defparameter +src-sh+ "http://www.w3.org/ns/shacl#")
(defparameter +src-rdf-type+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
(defparameter +src-xsd-boolean+ "http://www.w3.org/2001/XMLSchema#boolean")
(defparameter +src-xsd-integer+ "http://www.w3.org/2001/XMLSchema#integer")
(defparameter +src-xsd-decimal+ "http://www.w3.org/2001/XMLSchema#decimal")
(defparameter +src-mf-result+ "http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#result")
(defparameter +src-sht-validate+ "http://www.w3.org/ns/shacl-test#Validate")

(defun src-sh (name) (concatenate 'string +src-sh+ name))

(defparameter +src-result-predicates+
  (mapcar #'src-sh '("focusNode" "resultPath" "resultSeverity" "sourceConstraint"
                     "sourceConstraintComponent" "sourceShape" "value" "resultMessage"))
  "Predicates of a result that take part in the comparison, besides rdf:type.")

(defun src-term-key (v)
  "Canonical, EQUAL-comparable form of an Ariadne value as an RDF term.
Simplified copy of w3c-term-of-value / w3c-literal-equal in
run-sparql-w3c.lisp: NIL and T are the booleans, numbers are compared as
exact rationals, language tags are case-insensitive. A literal written in
a non-canonical form (\"01\"^^xsd:integer, \"1\"^^xsd:boolean) keeps that
form (rdf-literal-lexical), which is part of the key, so it is a different
term than the canonical one with the same value."
  (cond ((null v) (list :literal +src-xsd-boolean+ nil :false))
        ((eq v t) (list :literal +src-xsd-boolean+ nil :true))
        ((ariadne::rdf-literal-p v)
         (let ((val (ariadne::rdf-literal-value v))
               (lang (ariadne::rdf-literal-language v))
               (lex (ariadne::rdf-literal-lexical v)))
           (list* :literal
                  (if lang "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
                      (or (ariadne::rdf-literal-datatype v)
                          "http://www.w3.org/2001/XMLSchema#string"))
                  (when lang (string-downcase lang))
                  (cond ((eq val t) :true)
                        ((null val) :false)
                        ((realp val) (rational val))
                        ((stringp val) val)
                        (t (princ-to-string val)))
                  (when lex (list lex)))))
        ((stringp v) (if (ariadne::blank-node-p v) (list :bnode v) (list :iri v)))
        ((integerp v) (list :literal +src-xsd-integer+ nil v))
        ((realp v) (list :literal +src-xsd-decimal+ nil (rational v)))
        (t (list :other (prin1-to-string v)))))

(defun src-sort-entries (entries)
  (sort (remove-duplicates entries :test #'equal) #'string<
        :key (lambda (e) (let ((*print-pretty* nil)) (prin1-to-string e)))))

(defun src-path-key (g node &optional ancestors)
  "Canonical form of the property path NODE in G: the term key of an IRI,
or (:path . sorted entries) for a blank-node structure."
  (cond ((not (ariadne::blank-node-p node)) (src-term-key node))
        ((member node ancestors :test #'equal) (list :cycle))
        (t (cons :path
                 (src-sort-entries
                  (mapcar (lambda (tr)
                            (cons (triple-predicate tr)
                                  (src-path-key g (triple-object tr) (cons node ancestors))))
                          (get-triples g :subject node)))))))

(defun src-result-key (g node message-keys)
  "Canonical form of the result NODE in G: sorted (predicate . key) pairs.
sh:resultMessage pairs are kept when their key is in MESSAGE-KEYS, or all
of them when MESSAGE-KEYS is :all (the expected side)."
  (let ((entries nil))
    (dolist (tr (get-triples g :subject node))
      (let ((p (triple-predicate tr)) (o (triple-object tr)))
        (cond ((equal p +src-rdf-type+)
               (when (equal o (src-sh "ValidationResult"))
                 (push (cons p (src-term-key o)) entries)))
              ((equal p (src-sh "resultPath"))
               (push (cons p (src-path-key g o)) entries))
              ((equal p (src-sh "resultMessage"))
               (let ((k (src-term-key o)))
                 (when (or (eq message-keys :all) (member k message-keys :test #'equal))
                   (push (cons p k) entries))))
              ((member p +src-result-predicates+ :test #'equal)
               (push (cons p (src-term-key o)) entries)))))
    (src-sort-entries entries)))

(defun src-report-key (g node message-keys)
  "Canonical form of the report NODE in G: (typed-p conforms-keys results),
RESULTS being the sorted list of canonical results (a multiset)."
  (list (has-triple-p g node +src-rdf-type+ (src-sh "ValidationReport"))
        (src-sort-entries (mapcar (lambda (tr) (src-term-key (triple-object tr)))
                                  (get-triples g :subject node :predicate (src-sh "conforms"))))
        (sort (mapcar (lambda (tr) (src-result-key g (triple-object tr) message-keys))
                      (get-triples g :subject node :predicate (src-sh "result")))
              #'string< :key (lambda (e) (let ((*print-pretty* nil)) (prin1-to-string e))))))

(defun expected-shacl-report-node (g)
  "The mf:result node of the sht:Validate entry in the test graph G, or NIL."
  (dolist (tr (get-triples g :predicate +src-rdf-type+ :object +src-sht-validate+))
    (let ((r (first (get-triples g :subject (triple-subject tr) :predicate +src-mf-result+))))
      (when r (return (triple-object r))))))

(defun shacl-report-root (report-graph)
  "The sh:ValidationReport node of a report graph made by SHACL-REPORT-GRAPH."
  (triple-subject (first (get-triples report-graph :predicate +src-rdf-type+
                                                   :object (src-sh "ValidationReport")))))

(defun src-expected-message-keys (g node)
  "Keys of the sh:resultMessage objects in the expected report NODE of G."
  (let ((keys nil))
    (dolist (n (cons node (mapcar #'triple-object
                                  (get-triples g :subject node :predicate (src-sh "result")))))
      (dolist (tr (get-triples g :subject n :predicate (src-sh "resultMessage")))
        (pushnew (src-term-key (triple-object tr)) keys :test #'equal)))
    keys))

;;; Mismatch descriptions

(defun src-short-iri (s)
  (cond ((eql 0 (search +src-sh+ s)) (concatenate 'string "sh:" (subseq s (length +src-sh+))))
        ((eql 0 (search "http://www.w3.org/1999/02/22-rdf-syntax-ns#" s))
         (concatenate 'string "rdf:" (subseq s 43)))
        (t (let ((i (position-if (lambda (c) (member c '(#\# #\/))) s :from-end t)))
             (if (and i (< (1+ i) (length s))) (subseq s (1+ i)) s)))))

(defun src-key-string (k)
  (case (first k)
    (:iri (src-short-iri (second k)))
    (:bnode (second k))
    (:literal (destructuring-bind (dt lang val &optional lex) (rest k)
                (format nil "~S~:[^^~A~;@~*~A~]"
                        (cond (lex lex)
                              ((rationalp val)
                               (if (integerp val) val (format nil "~F" (float val 1d0))))
                              ((keywordp val) (string-downcase (symbol-name val)))
                              (t val))
                        lang (src-short-iri dt) lang)))
    (:path (format nil "[~{~A~^ ~}]"
                   (mapcar (lambda (e) (format nil "~A ~A" (src-short-iri (car e))
                                               (src-key-string (cdr e))))
                           (rest k))))
    (t (format nil "~A" k))))

(defun src-entries-string (entries)
  (format nil "{~{~A~^, ~}}"
          (mapcar (lambda (e) (format nil "~A ~A" (src-short-iri (car e)) (src-key-string (cdr e))))
                  (remove +src-rdf-type+ entries :key #'car :test #'equal))))

(defun src-multiset-difference (a b)
  "Elements of A not matched one-to-one by EQUAL elements of B."
  (let ((b (copy-list b)) (out nil))
    (dolist (x a (nreverse out))
      (if (member x b :test #'equal)
          (setf b (remove x b :test #'equal :count 1))
          (push x out)))))

(defun src-describe-mismatch (expected actual)
  "Short text saying how the canonical reports EXPECTED and ACTUAL differ.
Each missing result is paired with the extra result that shares the most
pairs with it, preferring one with the same focus node, and the differing
pairs are listed (- expected, + actual)."
  (let ((parts nil))
    (unless (eq (first expected) (first actual))
      (push (format nil "report rdf:type sh:ValidationReport ~:[missing~;unexpected~]" (first actual))
            parts))
    (unless (equal (second expected) (second actual))
      (push (format nil "sh:conforms expected ~{~A~} got ~{~A~}"
                    (mapcar #'src-key-string (second expected))
                    (mapcar #'src-key-string (second actual)))
            parts))
    (let ((missing (src-multiset-difference (third expected) (third actual)))
          (extra (src-multiset-difference (third actual) (third expected))))
      (dolist (m missing)
        (let ((best nil) (best-score 0))
          (dolist (x extra)
            (let ((score (+ (length (intersection m x :test #'equal))
                            (let ((f (assoc (src-sh "focusNode") m :test #'equal)))
                              (if (and f (member f x :test #'equal)) 1000 0)))))
              (when (> score best-score) (setf best x best-score score))))
          (if best
              (progn
                (setf extra (remove best extra :test #'eq :count 1))
                (push (format nil "result ~A: ~{~A~^, ~}"
                              (let ((f (assoc (src-sh "focusNode") m :test #'equal)))
                                (if f (src-key-string (cdr f)) "?"))
                              (append
                               (mapcar (lambda (e) (format nil "-~A ~A" (src-short-iri (car e))
                                                           (src-key-string (cdr e))))
                                       (set-difference m best :test #'equal))
                               (mapcar (lambda (e) (format nil "+~A ~A" (src-short-iri (car e))
                                                           (src-key-string (cdr e))))
                                       (set-difference best m :test #'equal))))
                      parts))
              (push (format nil "missing result ~A" (src-entries-string m)) parts))))
      (dolist (x extra)
        (push (format nil "extra result ~A" (src-entries-string x)) parts)))
    (format nil "~{~A~^; ~}" (nreverse parts))))

(defun compare-shacl-reports (actual-graph actual-node expected-graph expected-node)
  "Do the report at ACTUAL-NODE in ACTUAL-GRAPH and the expected report at
EXPECTED-NODE in EXPECTED-GRAPH match under the suite's full-compliance
rules (see the file header)? Returns (values match-p reason), REASON
describing the difference when they don't match."
  (let* ((message-keys (src-expected-message-keys expected-graph expected-node))
         (expected (src-report-key expected-graph expected-node :all))
         (actual (src-report-key actual-graph actual-node message-keys)))
    (if (equal expected actual)
        (values t nil)
        (values nil (src-describe-mismatch expected actual)))))

;;; ==========================================================================
;;; Tests for the comparator
;;; ==========================================================================

(in-suite :shacl-w3c)

(defparameter +src-test-prefixes+
  "@prefix ex: <http://example.org/> .
@prefix sh: <http://www.w3.org/ns/shacl#> .
@prefix mf: <http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#> .
@prefix sht: <http://www.w3.org/ns/shacl-test#> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
")

(defparameter +src-expected-ttl+
  "ex:t a sht:Validate ; mf:result [
  a sh:ValidationReport ; sh:conforms false ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:a ;
    sh:resultPath [ sh:inversePath ex:p ] ; sh:resultSeverity sh:Violation ;
    sh:sourceShape ex:S ; sh:value 1 ] ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:b ;
    sh:resultPath ex:q ; sh:resultSeverity sh:Violation ;
    sh:sourceShape ex:S ; sh:resultMessage \"expected text\" ]
] .
")

(defun src-graph (body)
  (let ((g (make-graph :name "src-test")))
    (import-turtle g (concatenate 'string +src-test-prefixes+ body))
    g))

(defun src-compare-with-expected (actual-ttl)
  "Compare the report in ACTUAL-TTL (its root is the sh:ValidationReport
node) with +src-expected-ttl+."
  (let ((e (src-graph +src-expected-ttl+))
        (a (src-graph actual-ttl)))
    (compare-shacl-reports a (shacl-report-root a) e (expected-shacl-report-node e))))

(defun src-actual-ttl (&key (value "1") (path "[ sh:inversePath ex:p ]")
                            (second-result t) (extra-result nil) (message nil))
  (format nil "_:r0 a sh:ValidationReport ; sh:conforms false ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:a ;
    sh:resultPath ~A ; sh:resultSeverity sh:Violation ;
    sh:sourceShape ex:S ; sh:value ~A ; sh:resultMessage \"other text\" ]~:[~*~; ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:b ;
    sh:resultPath ex:q ; sh:resultSeverity sh:Violation ;
    sh:sourceShape ex:S ; sh:resultMessage \"expected text\"~@[ ; sh:resultMessage ~S~] ]~]~:[~; ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:c ;
    sh:resultPath ex:q ; sh:resultSeverity sh:Violation ; sh:sourceShape ex:S ]~] ."
          path value second-result message extra-result))

(test shacl-report-compare-equal
  "A report equal up to renaming of report, result and path nodes matches,
and an actual sh:resultMessage the expected report lacks is ignored"
  (is-true (src-compare-with-expected (src-actual-ttl)))
  (is-true (src-compare-with-expected (src-actual-ttl :message "another text"))))

(test shacl-report-compare-missing-result
  "A missing result is a mismatch"
  (multiple-value-bind (ok reason) (src-compare-with-expected (src-actual-ttl :second-result nil))
    (is-false ok)
    (is (search "missing result" reason))))

(test shacl-report-compare-extra-result
  "An extra result is a mismatch"
  (multiple-value-bind (ok reason) (src-compare-with-expected (src-actual-ttl :extra-result t))
    (is-false ok)
    (is (search "extra result" reason))))

(test shacl-report-compare-duplicate-result
  "Results are a multiset: the same result twice does not match it once"
  (let ((e (src-graph "ex:t a sht:Validate ; mf:result [ a sh:ValidationReport ; sh:conforms false ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:c ; sh:resultSeverity sh:Violation ] ] ."))
        (a (src-graph "_:r0 a sh:ValidationReport ; sh:conforms false ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:c ; sh:resultSeverity sh:Violation ] ,
            [ a sh:ValidationResult ; sh:focusNode ex:c ; sh:resultSeverity sh:Violation ] .")))
    (is-false (compare-shacl-reports a (shacl-report-root a) e (expected-shacl-report-node e)))))

(test shacl-report-compare-wrong-value
  "A wrong sh:value is a mismatch; a number written in another lexical
form (01 for 1) is another RDF term, so it is a mismatch too"
  (is-false (src-compare-with-expected (src-actual-ttl :value "2")))
  (is-false (src-compare-with-expected (src-actual-ttl :value "\"1\"")))
  (is-true (src-compare-with-expected
            (src-actual-ttl :value "\"1\"^^<http://www.w3.org/2001/XMLSchema#integer>")))
  (is-false (src-compare-with-expected
             (src-actual-ttl :value "\"01\"^^<http://www.w3.org/2001/XMLSchema#integer>"))))

(test shacl-report-compare-wrong-path
  "A wrong sh:resultPath structure is a mismatch"
  (is-false (src-compare-with-expected (src-actual-ttl :path "ex:p")))
  (is-false (src-compare-with-expected (src-actual-ttl :path "[ sh:inversePath ex:other ]")))
  (is-false (src-compare-with-expected (src-actual-ttl :path "[ sh:zeroOrMorePath ex:p ]")))
  (is-false (src-compare-with-expected
             (src-actual-ttl :path "[ sh:inversePath ex:p ; sh:zeroOrMorePath ex:p ]"))))

(test shacl-report-compare-message
  "An expected sh:resultMessage must be present in the actual report"
  (let ((e (src-graph "ex:t a sht:Validate ; mf:result [ a sh:ValidationReport ; sh:conforms false ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:c ; sh:resultMessage \"m\" ] ] ."))
        (a (src-graph "_:r0 a sh:ValidationReport ; sh:conforms false ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:c ; sh:resultMessage \"n\" ] .")))
    (is-false (compare-shacl-reports a (shacl-report-root a) e (expected-shacl-report-node e)))))

(test shacl-report-compare-conforms
  "sh:conforms must agree"
  (let ((e (src-graph "ex:t a sht:Validate ; mf:result [ a sh:ValidationReport ; sh:conforms true ] ."))
        (a (src-graph "_:r0 a sh:ValidationReport ; sh:conforms false .")))
    (multiple-value-bind (ok reason)
        (compare-shacl-reports a (shacl-report-root a) e (expected-shacl-report-node e))
      (is-false ok)
      (is (search "sh:conforms" reason)))))

(test shacl-report-compare-report-graph
  "A report built by shacl-report-graph from a hand-made result list matches
the expected report it describes (independent of what shacl-validate emits)"
  (let* ((g (src-graph "ex:P sh:path [ sh:inversePath ex:p ] .
ex:t a sht:Validate ; mf:result [ a sh:ValidationReport ; sh:conforms false ;
  sh:result [ a sh:ValidationResult ; sh:focusNode ex:a ;
    sh:resultPath [ sh:inversePath ex:p ] ; sh:resultSeverity sh:Violation ;
    sh:sourceShape ex:P ; sh:value 1 ;
    sh:sourceConstraintComponent sh:MinCountConstraintComponent ] ] ."))
         (path (triple-object (first (get-triples g :subject "http://example.org/P"
                                                    :predicate (src-sh "path")))))
         (result (list :focus-node "http://example.org/a" :result-path path
                       :source-shape "http://example.org/P" :result-message "ignored"
                       :value (ariadne::intern-literal 1 +src-xsd-integer+)
                       :result-severity (src-sh "Violation")
                       :source-constraint-component (src-sh "MinCountConstraintComponent")))
         (rg (shacl-report-graph g (list :conforms nil :results (list result)))))
    (is-true (compare-shacl-reports rg (shacl-report-root rg) g (expected-shacl-report-node g)))
    (let ((rg2 (shacl-report-graph g (list :conforms nil :results (list result result)))))
      (is-false (compare-shacl-reports rg2 (shacl-report-root rg2) g (expected-shacl-report-node g))))))
