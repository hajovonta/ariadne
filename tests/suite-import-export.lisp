;;;; tests/suite-import-export.lisp
;;;; N-Triples, Turtle, and N-Quads import/export

(in-package #:ariadne/tests)
(in-suite :import-export)

;; =============================================================================
;; N-Triples Import
;; =============================================================================

(test import-ntriples-basic
  "Import basic N-Triples format"
  (let ((g (make-graph))
        (data "<http://example.org/alice> <http://xmlns.com/foaf/0.1/knows> <http://example.org/bob> .
<http://example.org/alice> <http://xmlns.com/foaf/0.1/name> \"Alice\" ."))
    (import-ntriples g data)
    (is (= 2 (triple-count g)))))

(test import-ntriples-literal-types
  "Import N-Triples with typed literals"
  (let ((g (make-graph))
        (data "<http://example.org/alice> <http://example.org/age> \"30\"^^<http://www.w3.org/2001/XMLSchema#integer> ."))
    (import-ntriples g data)
    (is (= 1 (triple-count g)))
    ;; The object should be parsed as integer 30
    (let ((triples (get-triples g :subject "http://example.org/alice")))
      (is (numberp (rdf-literal-value (triple-object (first triples))))))))

(test import-ntriples-language-tags
  "Import N-Triples with language-tagged strings"
  (let ((g (make-graph))
        (data "<http://example.org/alice> <http://example.org/name> \"Alice\"@en .
<http://example.org/alice> <http://example.org/name> \"Alicia\"@es ."))
    (import-ntriples g data)
    (is (= 2 (triple-count g)))))

(test import-ntriples-blank-nodes
  "Import N-Triples with blank nodes"
  (let ((g (make-graph))
        (data "_:b1 <http://example.org/name> \"Anonymous\" .
<http://example.org/alice> <http://example.org/knows> _:b1 ."))
    (import-ntriples g data)
    (is (= 2 (triple-count g)))))

(test import-ntriples-from-file
  "Import N-Triples from a file"
  (let ((g (make-graph))
        (path (merge-pathnames "test-data/sample.nt"
                               (asdf:system-source-directory :ariadne-tests))))
    (is-true (probe-file path))
    (import-ntriples-file g path)
    (is (> (triple-count g) 0))))

;; =============================================================================
;; N-Triples Export
;; =============================================================================

(test export-ntriples-basic
  "Export graph as N-Triples"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/alice"
                  "http://xmlns.com/foaf/0.1/knows"
                  "http://example.org/bob")
    (let ((output (export-ntriples g)))
      (is (stringp output))
      (is (search "alice" output))
      (is (search "knows" output))
      (is (search "bob" output))
      ;; Should end with " .\n"
      (is (search " ." output)))))

(test export-ntriples-roundtrip
  "Export then import should preserve all triples"
  (let ((g1 (make-graph))
        (g2 (make-graph)))
    (add-triple g1 "http://example.org/alice"
                   "http://xmlns.com/foaf/0.1/knows"
                   "http://example.org/bob")
    (add-triple g1 "http://example.org/alice"
                   "http://xmlns.com/foaf/0.1/name"
                   (intern-literal "Alice" +xsd-string+))
    (let ((nt (export-ntriples g1)))
      (import-ntriples g2 nt))
    (is (= (triple-count g1) (triple-count g2)))
    (is-true (has-triple-p g2 "http://example.org/alice"
                              "http://xmlns.com/foaf/0.1/knows"
                              "http://example.org/bob"))
    (is-true (has-triple-p g2 "http://example.org/alice"
                              "http://xmlns.com/foaf/0.1/name"
                              (intern-literal "Alice" +xsd-string+)))))

;; =============================================================================
;; Turtle Import
;; =============================================================================

(test import-turtle-basic
  "Import basic Turtle format"
  (let ((g (make-graph))
        (data "@prefix foaf: <http://xmlns.com/foaf/0.1/> .
@prefix ex: <http://example.org/> .

ex:alice foaf:knows ex:bob .
ex:alice foaf:name \"Alice\" ."))
    (import-turtle g data)
    (is (= 2 (triple-count g)))))

(test import-turtle-prefix-expansion
  "Turtle prefixes are expanded to full URIs"
  (let ((g (make-graph))
        (data "@prefix ex: <http://example.org/> .
ex:alice ex:knows ex:bob ."))
    (import-turtle g data)
    (is-true (has-triple-p g "http://example.org/alice"
                             "http://example.org/knows"
                             "http://example.org/bob"))))

(test import-turtle-semicolon
  "Turtle semicolon shorthand (same subject)"
  (let ((g (make-graph))
        (data "@prefix ex: <http://example.org/> .
ex:alice ex:name \"Alice\" ;
         ex:age 30 ;
         ex:knows ex:bob ."))
    (import-turtle g data)
    (is (= 3 (triple-count g)))))

(test import-turtle-comma
  "Turtle comma shorthand (same subject and predicate)"
  (let ((g (make-graph))
        (data "@prefix ex: <http://example.org/> .
ex:alice ex:knows ex:bob , ex:charlie , ex:dave ."))
    (import-turtle g data)
    (is (= 3 (triple-count g)))))

;; =============================================================================
;; Turtle Export
;; =============================================================================

(test export-turtle-basic
  "Export graph as Turtle"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/alice"
                  "http://example.org/knows"
                  "http://example.org/bob")
    (let ((output (export-turtle g)))
      (is (stringp output)))))

;; =============================================================================
;; N-Quads (Named Graphs)
;; =============================================================================

(test import-nquads
  "Import N-Quads format (triples with graph name)"
  (let ((g (make-graph))
        (data "<http://example.org/alice> <http://example.org/knows> <http://example.org/bob> <http://example.org/graph1> ."))
    (import-nquads g data)
    (is (= 1 (triple-count g)))))

(test import-nquads-multiline
  "Import multiple N-Quads lines"
  (let ((g (make-graph))
        (data "<http://example.org/alice> <http://example.org/knows> <http://example.org/bob> <http://example.org/g1> .
<http://example.org/bob> <http://example.org/knows> <http://example.org/charlie> <http://example.org/g2> ."))
    (import-nquads g data)
    (is (= 2 (triple-count g)))))

;; =============================================================================
;; Typed Literal Conversions
;; =============================================================================

(test import-ntriples-boolean-literal
  "Import N-Triples with boolean typed literal"
  (let ((g (make-graph))
        (data "<http://example.org/alice> <http://example.org/active> \"true\"^^<http://www.w3.org/2001/XMLSchema#boolean> ."))
    (import-ntriples g data)
    (let* ((triples (get-triples g :subject "http://example.org/alice"))
           (obj (triple-object (first triples))))
      (is (rdf-literal-p obj))
      (is (eq t (rdf-literal-value obj))))))

(test import-ntriples-decimal-literal
  "Import N-Triples with decimal typed literal"
  (let ((g (make-graph))
        (data "<http://example.org/alice> <http://example.org/score> \"3.14\"^^<http://www.w3.org/2001/XMLSchema#decimal> ."))
    (import-ntriples g data)
    (let* ((triples (get-triples g :subject "http://example.org/alice"))
           (obj (triple-object (first triples))))
      (is (rdf-literal-p obj))
      (is (numberp (rdf-literal-value obj))))))

;; =============================================================================
;; Malformed Input
;; =============================================================================

(test import-ntriples-empty-string
  "Import empty string is a no-op"
  (let ((g (make-graph)))
    (import-ntriples g "")
    (is (= 0 (triple-count g)))))

(test import-ntriples-comments-only
  "Import N-Triples with only comments"
  (let ((g (make-graph)))
    (import-ntriples g "# this is a comment
# another comment")
    (is (= 0 (triple-count g)))))

(test import-ntriples-blank-lines
  "Import N-Triples with blank lines interspersed"
  (let ((g (make-graph))
        (data "
<http://example.org/a> <http://example.org/b> <http://example.org/c> .

<http://example.org/d> <http://example.org/e> <http://example.org/f> .
"))
    (import-ntriples g data)
    (is (= 2 (triple-count g)))))

(test import-turtle-empty
  "Import empty Turtle is a no-op"
  (let ((g (make-graph)))
    (import-turtle g "")
    (is (= 0 (triple-count g)))))

;; =============================================================================
;; Lexical forms of literals
;; =============================================================================

(defparameter *lexical-ttl*
  "@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
<http://example.org/a> <http://example.org/p> \"01\"^^xsd:integer , \"1\"^^xsd:integer , 1 , 01 ,
  1.0e0 , 1.0 , \"1\"^^xsd:boolean , true , \"none\"^^xsd:boolean , \"1/2\"^^xsd:decimal .")

(defun lexical-objects (g)
  (mapcar #'triple-object (get-triples g :subject "http://example.org/a")))

(test import-turtle-non-canonical-literals-are-distinct
  "\"01\"^^xsd:integer and \"1\"^^xsd:integer are two triples with value 1,
lexical forms 01 and 1; 1 in Turtle is the same literal as \"1\"^^xsd:integer"
  (let ((g (make-graph)))
    (import-turtle g *lexical-ttl*)
    (is (= 8 (triple-count g)))
    (let ((ints (remove-if-not (lambda (o) (and (rdf-literal-p o)
                                                (equal (rdf-literal-datatype o) +xsd-integer+)))
                               (lexical-objects g))))
      (is (= 2 (length ints)))
      (is (every (lambda (o) (eql 1 (rdf-literal-value o))) ints))
      (is (equal '("01" "1") (sort (mapcar #'literal-lexical-form ints) #'string<))))))

(test canonical-literals-stay-eq
  "A literal written in its canonical form is EQ to the one INTERN-LITERAL
gives without a lexical form, and has no kept lexical form"
  (let ((g (make-graph)))
    (import-turtle g "<http://example.org/a> <http://example.org/p> 1 , \"x\" .")
    (is (member (intern-literal 1 +xsd-integer+) (lexical-objects g) :test #'eq))
    (is (eq (intern-literal 1 +xsd-integer+) (intern-literal 1 +xsd-integer+ nil "1")))
    (is (null (rdf-literal-lexical (intern-literal 1 +xsd-integer+ nil "1"))))
    (is (equal "01" (rdf-literal-lexical (intern-literal 1 +xsd-integer+ nil "01"))))
    (is (not (eq (intern-literal 1 +xsd-integer+) (intern-literal 1 +xsd-integer+ nil "01"))))))

(test import-typed-boolean-lexical-forms
  "\"1\"^^xsd:boolean has the value T but is a different term than true;
an ill-formed boolean keeps its lexical string as value"
  (let ((one (ariadne::convert-typed-literal "1" +xsd-boolean+))
        (zero (ariadne::convert-typed-literal "0" +xsd-boolean+))
        (none (ariadne::convert-typed-literal "none" +xsd-boolean+)))
    (is (eq t (rdf-literal-value one)))
    (is (equal "1" (literal-lexical-form one)))
    (is (not (eq one (intern-literal t +xsd-boolean+))))
    (is (eq (intern-literal t +xsd-boolean+) (ariadne::convert-typed-literal "true" +xsd-boolean+)))
    (is (null (rdf-literal-value zero)))
    (is (equal "0" (literal-lexical-form zero)))
    (is (equal "none" (rdf-literal-value none)))))

(test import-typed-number-lexical-space
  "Numbers outside the XSD lexical space are ill-typed (their lexical
string), not read as Lisp ratios or radix numbers"
  (is (equal "1/2" (rdf-literal-value (ariadne::convert-typed-literal "1/2" +xsd-decimal+))))
  (is (equal "#x10" (rdf-literal-value (ariadne::convert-typed-literal "#x10" +xsd-integer+))))
  (is (equal "1.5d0" (rdf-literal-value (ariadne::convert-typed-literal "1.5d0" +xsd-double+))))
  (is (eql 1.5 (rdf-literal-value (ariadne::convert-typed-literal "1.5" +xsd-decimal+))))
  (is (eql 1500.0 (rdf-literal-value (ariadne::convert-typed-literal "1.5e3" +xsd-double+))))
  (is (equal "1.5e3" (literal-lexical-form (ariadne::convert-typed-literal "1.5e3" +xsd-double+))))
  (is (eql 7 (rdf-literal-value (ariadne::convert-typed-literal " 7 " +xsd-integer+))))
  (is (equal "#.(+ 40 2)" (rdf-literal-value (ariadne::convert-typed-literal "#.(+ 40 2)" +xsd-decimal+)))
      "the lexical form is not evaluated by the Lisp reader"))

(test export-ntriples-keeps-lexical-forms
  "N-Triples export writes the lexical form a literal was written with,
and the Turtle keywords true / false as xsd:boolean literals"
  (let ((g (make-graph)))
    (import-turtle g *lexical-ttl*)
    (let ((nt (export-ntriples g)))
      (is (search "\"01\"^^<http://www.w3.org/2001/XMLSchema#integer>" nt))
      (is (search "\"1\"^^<http://www.w3.org/2001/XMLSchema#integer>" nt))
      (is (search "\"1.0e0\"^^<http://www.w3.org/2001/XMLSchema#double>" nt))
      (is (search "\"1\"^^<http://www.w3.org/2001/XMLSchema#boolean>" nt))
      (is (search "\"true\"^^<http://www.w3.org/2001/XMLSchema#boolean>" nt))
      (is (search "\"none\"^^<http://www.w3.org/2001/XMLSchema#boolean>" nt))
      (let ((g2 (make-graph)))
        (import-ntriples g2 nt)
        (is (= (triple-count g) (triple-count g2)))))))

(test export-turtle-writes-literals
  "Turtle export writes rdf-literals as literals (with their lexical
form), so they import again as the same terms"
  (let ((g (make-graph)) (g2 (make-graph)))
    (import-turtle g *lexical-ttl*)
    (import-turtle g "<http://example.org/a> <http://example.org/name> \"Alice\"@en , \"Bob\" .")
    (import-turtle g2 (export-turtle g))
    (is (= (triple-count g) (triple-count g2)))
    (is (null (set-difference (mapcar #'triple-object (get-triples g))
                              (mapcar #'triple-object (get-triples g2)))))))
