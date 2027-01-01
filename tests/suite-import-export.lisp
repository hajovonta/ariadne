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

(test import-turtle-decimal-leading-dot
  "A Turtle DECIMAL or DOUBLE that starts with a dot (.1, -.5, .5e1) is a
number literal with its lexical form, not a bare string"
  (let ((g (make-graph)))
    (import-turtle g "<http://example.org/a> <http://example.org/p> .1 , -.5 , .5e1 .")
    (let ((objs (lexical-objects g)))
      (is (= 3 (length objs)))
      (is (every #'rdf-literal-p objs))
      (is (equal '("-.5" ".1" ".5e1") (sort (mapcar #'literal-lexical-form objs) #'string<)))
      (is (equal (list +xsd-decimal+ +xsd-decimal+ +xsd-double+)
                 (mapcar (lambda (lex) (rdf-literal-datatype
                                        (find lex objs :key #'literal-lexical-form :test #'string=)))
                         '("-.5" ".1" ".5e1")))))))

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

;;; Turtle / N-Triples import bugs found by the W3C Turtle evaluation tests

(defun import-turtle-subjects (data &rest args)
  (let ((g (make-graph)))
    (apply #'import-turtle g data args)
    (sort (mapcar #'triple-subject (get-triples g)) #'string<)))

(test import-turtle-relative-iri-resolution
  "Relative IRIs resolve against the base IRI as RFC 3986 says: dot
segments, absolute paths, fragments, the empty IRI; @base, BASE and
prefix IRIs are resolved against the base in scope"
  (let ((base "http://example.org/a/b/c"))
    (flet ((resolve (iri)
             (first (import-turtle-subjects (format nil "<~A> <http://example.org/p> 1 ." iri)
                                            :base-uri base))))
      (is (equal "http://example.org/a/b/d" (resolve "d")))
      (is (equal "http://example.org/a/d" (resolve "../d")))
      (is (equal "http://example.org/x" (resolve "/x")))
      (is (equal "http://example.org/a/b/c#f" (resolve "#f")))
      (is (equal "http://example.org/a/b/c" (resolve "")))
      (is (equal "http://other.example/y" (resolve "//other.example/y")))
      (is (equal "urn:x:y" (resolve "urn:x:y")))))
  (is (equal "http://example.org/x"
             (first (import-turtle-subjects "<x> <http://example.org/p> 1 ."
                                            :base-uri "http://example.org/data#")))
      "a base IRI's fragment is not part of the resolved IRI")
  (is (equal '("http://example.org/ns/foo/a" "http://example.org/ns/foo/bar#b"
               "http://example.org/ns/foo/sub/c")
             (import-turtle-subjects
              "@base <http://example.org/ns/> . @base <foo/> . <a> <p> 1 .
               @prefix : <bar#> . :b :p 2 .
               BASE <sub/>
               <c> <p> 3 .")))
  (is (equal '("a") (import-turtle-subjects "<a> <p> 1 ."))
      "without a base IRI a relative IRI stays as it is written"))

(test import-turtle-iri-escapes
  "\\u and \\U escapes in IRIs are replaced by their characters"
  (is (equal '("http://example.org/é")
             (import-turtle-subjects "<http://example.org/\\u00E9> <http://example.org/p> 1 .")))
  (is (equal (list (format nil "http://example.org/~C" (code-char #x1F600)))
             (import-turtle-subjects "<http://example.org/\\U0001F600> <http://example.org/p> 1 ."))))

(test import-turtle-local-name-escapes
  "Reserved character escapes in prefixed names stand for the character;
%-escapes stay as written"
  (is (equal '("http://example.org/a~b.c" "http://example.org/d%20e")
             (import-turtle-subjects "@prefix ex: <http://example.org/> .
ex:a\\~b\\.c ex:p 1 .
ex:d%20e ex:p 2 ."))))

(test import-turtle-comment-after-prefixed-name
  "A # right after a prefixed name or blank node label starts a comment"
  (let ((g (make-graph)))
    (import-turtle g "@prefix ex: <http://example.org/> .
ex:s ex:p ex:o#comment
.
ex:s ex:q _:b#comment
.")
    (is (equal '("_:b" "http://example.org/o")
               (sort (mapcar #'triple-object (get-triples g)) #'string<)))))

;;; Blank nodes of [ ] and ( ): generated labels never clash

(defun graph-blank-nodes (g)
  "The distinct blank nodes that are subjects or objects in G, sorted."
  (sort (remove-duplicates
         (loop for tr in (get-triples g)
               append (remove-if-not #'ariadne::blank-node-p
                                     (list (triple-subject tr) (triple-object tr))))
         :test #'equal)
        #'string<))

(defun objects-of (g subject predicate)
  (mapcar #'triple-object (get-triples g :subject subject :predicate predicate)))

(test import-turtle-generated-bnode-avoids-document-labels
  "A [ ] or ( ) node is not merged with a blank node label the document
writes, also when the label looks like a generated one or comes later"
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> _:anon1 . _:anon1 <http://e/q> 1 .
<http://e/b> <http://e/p> [ <http://e/r> 2 ] .")
    (is (= 2 (length (graph-blank-nodes g))))
    (is (equal '("_:anon1") (objects-of g "http://e/a" "http://e/p")))
    (is (not (equal "_:anon1" (first (objects-of g "http://e/b" "http://e/p")))))
    (is (= 1 (length (get-triples g :subject "_:anon1")))))
  (let ((g (make-graph)))
    (import-turtle g "<http://e/b> <http://e/p> [ <http://e/r> 2 ] .
<http://e/a> <http://e/p> _:anon1 . _:anon1 <http://e/q> 1 .")
    (is (= 2 (length (graph-blank-nodes g))))
    (is (= 1 (length (get-triples g :subject "_:anon1")))))
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> _:list1 . _:list1 <http://e/q> 1 .
<http://e/b> <http://e/p> ( 2 ) .")
    (is (= 2 (length (graph-blank-nodes g))))
    (is (not (equal "_:list1" (first (objects-of g "http://e/b" "http://e/p")))))
    (is (= 1 (length (get-triples g :subject "_:list1"))))))

(test import-turtle-generated-bnode-avoids-graph-nodes
  "Two imports into one graph that both use [ ] or ( ) give distinct blank
nodes: generated labels skip blank nodes already in the graph"
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> [ <http://e/q> 1 ] .")
    (import-turtle g "<http://e/b> <http://e/p> [ <http://e/q> 2 ] .")
    (is (= 4 (triple-count g)))
    (is (= 2 (length (graph-blank-nodes g))))
    (is (= 1 (length (get-triples g :subject (first (objects-of g "http://e/b" "http://e/p")))))))
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> ( 1 ) .")
    (import-turtle g "<http://e/b> <http://e/p> ( 1 ) .")
    (is (= 6 (triple-count g)))
    (is (= 2 (length (graph-blank-nodes g)))))
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> [ <http://e/q> [ <http://e/r> 1 ] ] .")
    (import-turtle g "<http://e/b> <http://e/p> [ <http://e/q> [ <http://e/r> 2 ] ] , ( 3 ) .")
    (is (= 9 (triple-count g)))
    (is (= 5 (length (graph-blank-nodes g))))))

(test import-turtle-generated-bnode-labels-unchanged
  "Without a clash [ ] and ( ) nodes are named _:anonN and _:listN as
before, N counting from :bnode-counter-start (default 0) plus one"
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> [ <http://e/q> ( 1 2 ) ] , [ ] .")
    (is (equal '("_:anon1" "_:anon4" "_:list2" "_:list3") (graph-blank-nodes g))))
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> [ <http://e/q> 1 ] ." :bnode-counter-start 10)
    (is (equal '("_:anon11") (graph-blank-nodes g)))))

(test import-turtle-written-label-per-document
  "A blank node label written in the document names one node in that
document and is kept as written when the graph does not have it yet; the
same label in a second import into the graph names another node, unless
:reuse-bnode-labels is true"
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> _:x . _:x <http://e/q> 1 .")
    (is (equal '("_:x") (graph-blank-nodes g)) "a new label is kept as written")
    (import-turtle g "<http://e/b> <http://e/p> _:x . _:x <http://e/q> 2 .")
    (is (= 4 (triple-count g)))
    (is (= 2 (length (graph-blank-nodes g))))
    (is (equal '(1) (mapcar #'rdf-literal-value (objects-of g "_:x" "http://e/q")))
        "the first document's node keeps its triples")
    (let ((b (first (objects-of g "http://e/b" "http://e/p"))))
      (is (not (equal "_:x" b)))
      (is (equal '(2) (mapcar #'rdf-literal-value (objects-of g b "http://e/q")))
          "the renamed label names one node throughout the second document")))
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> [ <http://e/q> 1 ] .")
    (import-turtle g "<http://e/b> <http://e/p> _:anon1 . _:anon1 <http://e/q> 2 .")
    (is (= 2 (length (graph-blank-nodes g)))
        "a written label equal to a label an earlier import generated"))
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> _:x . _:x <http://e/q> 1 .")
    (import-turtle g "<http://e/b> <http://e/p> _:x . _:x <http://e/q> 2 ." :reuse-bnode-labels t)
    (is (= 4 (triple-count g)))
    (is (equal '("_:x") (graph-blank-nodes g)) ":reuse-bnode-labels keeps the shared node")))

(test import-turtle-graph-name-nested-triples
  "With :graph-name every triple goes into the named graph, also those of
[ ] after a comma, nested [ ] and collections"
  (let ((g (make-graph)))
    (import-turtle g "<http://e/a> <http://e/p> <http://e/o> , [ <http://e/q> 1 ] .
<http://e/b> <http://e/p> ( 1 ( 2 ) [ <http://e/r> 3 ] ) .
<http://e/c> <http://e/p> [ <http://e/q> [ <http://e/r> 2 ] , [ <http://e/s> 4 ] ; <http://e/t> ( 5 ) ] ."
                   :graph-name "http://e/g")
    (is (= 21 (triple-count g)))
    (is (= 21 (length (get-quads g :graph "http://e/g"))))))

(test import-turtle-repeated-imports-do-not-probe-earlier-labels
  "Generated labels continue after the last one generated for the graph,
so an import into a graph that earlier imports filled with [ ] nodes does
not probe past all their labels"
  #-sbcl (fiveam:skip "counts calls with SBCL's sb-int:encapsulate")
  #+sbcl
  (let ((g (make-graph))
        (doc "<http://e/s> <http://e/p> [ <http://e/q> 1 ], [ <http://e/q> 2 ], [ <http://e/q> 3 ] .")
        (calls 0))
    (dotimes (i 200) (import-turtle g doc))
    (sb-int:encapsulate 'ariadne::graph-has-term-p 'count-calls
                        (lambda (f &rest args) (incf calls) (apply f args)))
    (unwind-protect (import-turtle g doc)
      (sb-int:unencapsulate 'ariadne::graph-has-term-p 'count-calls))
    (is (= 603 (length (graph-blank-nodes g))))
    (is (<= calls 3) "~D label probes for 3 generated labels" calls)
    (is (member "_:anon603" (graph-blank-nodes g) :test #'equal))))

(defun concurrent-import-shared-trials (import doc &key (threads 4) (trials 80))
  "The number of TRIALS in which THREADS threads that each call IMPORT on
one new graph with DOC, a document about the single blank node it writes
as _:x, left fewer than THREADS distinct subjects, i.e. two documents
shared a node, or an import signalled an error."
  (loop repeat trials
        count (let* ((g (make-graph))
                     (ths (loop repeat threads
                                collect (bt:make-thread
                                         (lambda ()
                                           (handler-case (progn (funcall import g doc) :ok)
                                             (error () :error)))))))
                (or (member :error (mapcar #'bt:join-thread ths))
                    (< (length (remove-duplicates (mapcar #'triple-subject (get-triples g))
                                                  :test #'equal))
                       threads)))))

(test import-concurrent-documents-keep-blank-nodes-apart
  "Documents imported into one graph by concurrent threads keep their
blank nodes apart: every importer holds the graph's import lock for the
whole import"
  (let ((ttl (format nil "~{_:x <http://e/p~D> 1 .~%~}" (loop for i below 50 collect i)))
        (nt (format nil "~{_:x <http://e/p~D> \"1\" .~%~}" (loop for i below 50 collect i)))
        (nq (format nil "~{_:x <http://e/p~D> \"1\" <http://e/g> .~%~}"
                    (loop for i below 50 collect i)))
        (json-ld (format nil "[{\"@id\":\"_:x\"~{,\"http://e/p~D\":\"1\"~}}]"
                         (loop for i below 50 collect i)))
        ;; A character string: cxml:parse reads a base string as octets
        (rdf-xml (coerce (format nil "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" ~
xmlns:e=\"http://e/\"><rdf:Description rdf:nodeID=\"x\">~{<e:p~D>1</e:p~:*~D>~}~
</rdf:Description></rdf:RDF>" (loop for i below 50 collect i))
                         '(simple-array character (*)))))
    (loop for (name import doc) in (list (list "import-turtle" #'import-turtle ttl)
                                         (list "import-ntriples" #'import-ntriples nt)
                                         (list "import-nquads" #'import-nquads nq)
                                         (list "import-rdf-xml" #'import-rdf-xml rdf-xml)
                                         (list "import-json-ld" #'import-json-ld json-ld))
          do (let ((shared (concurrent-import-shared-trials import doc)))
               (is (= 0 shared) "~A: documents shared a node in ~D of 80 trials"
                   name shared)))))

(test import-turtle-labels-restart-after-clear-graph
  "clear-graph forgets the numbers generated for the graph, so the first
import after it gets the labels of the first import into a new graph"
  (let ((g (make-graph))
        (doc "<http://e/s> <http://e/p> [ <http://e/q> 1 ] , ( 2 ) ."))
    (import-turtle g doc)
    (let ((first-labels (graph-blank-nodes g)))
      (is (equal '("_:anon1" "_:list2") first-labels))
      (clear-graph g)
      (import-turtle g doc)
      (is (equal first-labels (graph-blank-nodes g))))))

(test import-generated-labels-grow-across-clear-graph
  "A clear-graph that runs during an import does not make the import hand
out a generated label twice: each importer keeps numbering after the last
number it used"
  ;; N-Triples, N-Quads, JSON-LD: the written-label mapper
  (let* ((g (make-graph))
         (term (progn (add-triple g "_:a" "http://e/p" "http://e/o")
                      (add-triple g "_:b" "http://e/p" "http://e/o")
                      (ariadne::make-written-bnode-mapper g nil)))
         (a (funcall term "_:a")))
    (add-triple g a "http://e/q" "http://e/o")
    (clear-graph g)
    ;; Another writer adds _:b again after the clear
    (add-triple g "_:b" "http://e/p" "http://e/o")
    (is (equal "_:anon1" a))
    (is (not (equal a (funcall term "_:b"))) "two written labels got one node"))
  ;; RDF/XML and Turtle: the graph is cleared after the import's first
  ;; triple, so the node of the outer element is no longer in the graph
  ;; when the import makes the node of the inner one
  (flet ((import-clearing-once (import doc)
           (let ((g (make-graph)) (cleared nil))
             (on-graph-event g "clear-once" :event :add
                             :callback (lambda (evt)
                                         (declare (ignore evt))
                                         (unless cleared
                                           (setf cleared t)
                                           (clear-graph g))))
             (funcall import g doc)
             g)))
    (loop for (name import doc)
            in (list (list "import-rdf-xml" #'import-rdf-xml
                           (coerce "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" xmlns:e=\"http://e/\">
<rdf:Description><e:p>1</e:p><e:p2 rdf:parseType=\"Resource\"><e:q>2</e:q></e:p2>
</rdf:Description></rdf:RDF>"
                                   '(simple-array character (*))))
                     (list "import-turtle" #'import-turtle
                           "[ <http://e/p> 1 ; <http://e/p2> [ <http://e/q> 2 ] ] ."))
          do (let* ((g (import-clearing-once import doc))
                    (p2 (first (get-triples g :predicate "http://e/p2"))))
               (is (= 2 (triple-count g)) "~A: ~D triples after the clear" name (triple-count g))
               (is (and p2 (not (equal (triple-subject p2) (triple-object p2))))
                   "~A: two blank nodes of the document got one label ~S"
                   name (and p2 (triple-subject p2))))))
  ;; Turtle written labels: the graph has _:x and _:y, so the import gives
  ;; them fresh labels; after its first triple the graph is cleared and
  ;; another writer adds _:y again
  (flet ((import-turtle-clearing-once (doc readd &rest present)
           (let ((g (make-graph)) (cleared nil))
             (dolist (b present) (add-triple g b "http://e/z" "http://e/o"))
             (on-graph-event g "clear-once" :event :add
                             :callback (lambda (evt)
                                         (declare (ignore evt))
                                         (unless cleared
                                           (setf cleared t)
                                           (clear-graph g)
                                           ;; ADD-TRIPLE would wait for the
                                           ;; GRAPH-LOCK the event runs under
                                           (when readd
                                             (ariadne::add-triple-fast g readd "http://e/z"
                                                                       "http://e/o")))))
             (import-turtle g doc)
             g))
         (subject-of (g p value)
           (loop for tr in (get-triples g :predicate p)
                 for o = (triple-object tr)
                 when (eql value (if (rdf-literal-p o) (rdf-literal-value o) o))
                   return (triple-subject tr))))
    (let ((g (import-turtle-clearing-once
              "_:x <http://e/p> 2 . _:y <http://e/p> 3 . _:x <http://e/r> 4 ." "_:y" "_:x" "_:y")))
      (let ((x (subject-of g "http://e/r" 4)) (y (subject-of g "http://e/p" 3)))
        (is (and x y) "the import's triples are missing")
        (is (not (equal x y)) "_:x and _:y got one label ~S" x)
        (is (not (equal "_:y" y)) "_:y merged with the other writer's _:y")))
    (let ((g (import-turtle-clearing-once
              "_:x <http://e/p> 2 . [ <http://e/q> 3 ] <http://e/p> 4 . _:x <http://e/r> 5 ." nil "_:x")))
      (let ((x (subject-of g "http://e/r" 5)) (anon (subject-of g "http://e/q" 3)))
        (is (and x anon) "the import's triples are missing")
        (is (not (equal x anon)) "_:x and a [ ] got one label ~S" x)))))

(test import-reads-graph-with-graph-lock
  "The importers look up blank node labels in the target graph with its
GRAPH-LOCK held, so SPARQL CLEAR, which empties the indexes with that
lock held, cannot empty them during a lookup"
  (let* ((g (make-graph))
         (lock (ariadne::graph-lock g))
         (locked (bt:make-semaphore))
         (release (bt:make-semaphore))
         (done nil))
    (add-triple g "_:x" "http://e/p" "http://e/o")
    (let* ((holder (bt:make-thread (lambda ()
                                     (bt:with-lock-held (lock)
                                       (bt:signal-semaphore locked)
                                       (bt:wait-on-semaphore release)))))
           (reader (progn (bt:wait-on-semaphore locked)
                          (bt:make-thread (lambda ()
                                            (prog1 (ariadne::graph-has-term-p g "_:x")
                                              (setf done t)))))))
      (sleep 0.3)
      (is (not done) "the lookup ran while another thread held the graph lock")
      (bt:signal-semaphore release)
      (bt:join-thread holder)
      (is (bt:join-thread reader))
      (is (eq t done)))))

(test clear-graph-after-method-is-for-graphs
  "The clear-graph :after method that restarts generated label numbers is
specialized on graph, so it applies to no other object"
  (is (null (compute-applicable-methods #'clear-graph (list (make-partitioned-graph)))))
  (is (null (compute-applicable-methods #'clear-graph (list 42)))))

(test import-ntriples-written-label-per-document
  "A blank node label an N-Triples document writes names one node in that
document and is kept as written when the graph does not have it yet; the
same label in a second import into the graph names another node, unless
:reuse-bnode-labels is true"
  (let ((g (make-graph)))
    (import-ntriples g "<http://e/a> <http://e/p> _:b0 .
_:b0 <http://e/q> \"1\" .")
    (is (equal '("_:b0") (graph-blank-nodes g)) "a new label is kept as written")
    (import-ntriples g "<http://e/b> <http://e/p> _:b0 .
_:b0 <http://e/q> \"2\" .")
    (is (= 4 (triple-count g)))
    (is (= 2 (length (graph-blank-nodes g))))
    (is (equal '("1") (mapcar #'rdf-literal-value (objects-of g "_:b0" "http://e/q")))
        "the first document's node keeps its triples")
    (let ((b (first (objects-of g "http://e/b" "http://e/p"))))
      (is (equal "_:anon1" b))
      (is (equal '("2") (mapcar #'rdf-literal-value (objects-of g b "http://e/q")))
          "the renamed label names one node throughout the second document"))
    (import-ntriples g "<http://e/c> <http://e/p> _:b0 ." :reuse-bnode-labels t)
    (is (equal '("_:b0") (objects-of g "http://e/c" "http://e/p"))
        ":reuse-bnode-labels keeps the shared node"))
  (let ((g (make-graph)))
    (import-ntriples g "_:x <http://e/p> \"0\" .")
    ;; _:x is renamed to _:anon1, which this document also writes, in the
    ;; same line and in a later one
    (import-ntriples g "_:x <http://e/p> _:anon1 .
_:anon1 <http://e/q> \"2\" .
_:x <http://e/r> \"3\" .")
    (is (= 4 (triple-count g)))
    (is (= 3 (length (graph-blank-nodes g))))
    (let* ((x (first (remove "_:x" (mapcar #'triple-subject
                                          (get-triples g :predicate "http://e/p"))
                             :test #'equal)))
           (anon1 (first (objects-of g x "http://e/p"))))
      (is (not (equal x anon1)) "a renamed label and a written one stay apart")
      (is (equal '("3") (mapcar #'rdf-literal-value (objects-of g x "http://e/r"))))
      (is (equal '("2") (mapcar #'rdf-literal-value (objects-of g anon1 "http://e/q")))))))

(test import-ntriples-file-and-stream-label-per-file
  "import-ntriples-file and stream-import-ntriples keep one label mapping
for the whole file and give a label the graph already has a new node"
  (let ((path (merge-pathnames "test-data/test-bnode-per-file.nt"
                               (asdf:system-source-directory :ariadne-tests))))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "_:b0 <http://e/p> \"1\" .~%_:b0 <http://e/q> \"2\" .~%"))
    (unwind-protect
         (dolist (import (list #'import-ntriples-file #'stream-import-ntriples
                               #'stream-import-nquads))
           (let ((g (make-graph)))
             (funcall import g path)
             (is (equal '("_:b0") (graph-blank-nodes g)))
             (funcall import g path)
             (is (= 4 (triple-count g)))
             (is (= 2 (length (graph-blank-nodes g))))
             (let ((b (remove "_:b0" (graph-blank-nodes g) :test #'equal)))
               (is (= 2 (length (get-triples g :subject (first b))))
                   "one node for the label throughout the second file"))
             (funcall import g path :reuse-bnode-labels t)
             (is (= 4 (triple-count g)) ":reuse-bnode-labels adds to _:b0")))
      (delete-file path))))

(test import-nquads-written-label-per-document
  "import-nquads gives blank node labels, also those of graph names, a node
per document"
  (let ((g (make-graph))
        (doc "_:x <http://e/p> \"1\" _:g .
<http://e/s> <http://e/p> _:x _:g ."))
    (import-nquads g doc)
    (is (equal '("_:x") (graph-blank-nodes g)))
    (is (= 2 (length (get-quads g :graph "_:g"))))
    (import-nquads g doc)
    (is (= 4 (triple-count g)))
    (is (= 2 (length (graph-blank-nodes g))))
    (is (= 2 (length (get-quads g :graph "_:g"))) "the second document's graph is another")
    (is (= 2 (length (get-quads g :graph "_:anon2"))))
    (import-nquads g doc :reuse-bnode-labels t)
    (is (= 4 (triple-count g)))))

(defun quad-set (g)
  "The triples of G as (subject predicate object graph-name) lists."
  (sort (mapcar (lambda (tr)
                  (list (triple-subject tr) (triple-predicate tr)
                        (ariadne::literal-lexical-form (triple-object tr))
                        (triple-graph tr)))
                (get-triples g))
        #'string< :key #'prin1-to-string))

(test stream-import-nquads-keeps-graph-names
  "stream-import-nquads puts a statement with a fourth element into that
named graph, an IRI or a blank node, as import-nquads does"
  (let ((path (merge-pathnames "test-data/test-stream-graph-names.nq"
                               (asdf:system-source-directory :ariadne-tests)))
        (doc "<http://e/a> <http://e/p> <http://e/b> <http://e/g1> .
_:x <http://e/p> \"1\" _:g .
<http://e/s> <http://e/p> _:x _:g .
<http://e/a> <http://e/q> \"d\" .
"))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string doc s))
    (unwind-protect
         (let ((g (make-graph)) (h (make-graph)))
           (is (= 4 (stream-import-nquads g path)))
           (import-nquads h doc)
           (is (equal (quad-set h) (quad-set g)))
           (is (equal '("http://e/b")
                      (mapcar #'triple-object (get-quads g :graph "http://e/g1"))))
           (is (= 2 (length (get-quads g :graph "_:g"))) "a blank node graph name")
           (is (equal '(nil) (mapcar #'triple-graph
                                     (get-triples g :predicate "http://e/q"))))
           ;; A second file import gives the file's blank nodes, the graph
           ;; name too, new nodes
           (is (= 4 (stream-import-nquads g path)))
           (is (= 6 (triple-count g)))
           (is (= 2 (length (get-quads g :graph "_:g"))))
           (is (= 2 (length (get-quads g :graph "_:anon2")))))
      (delete-file path))))

(test importers-return-statement-counts
  "import-ntriples, import-nquads, stream-import-ntriples and
stream-import-nquads return the number of statements the document
writes, a triple the graph already has included; comments and blank
lines are not statements"
  (let ((path (merge-pathnames "test-data/test-import-counts.nq"
                               (asdf:system-source-directory :ariadne-tests)))
        (doc "# comment
<http://e/a> <http://e/p> <http://e/b> .

<http://e/a> <http://e/p> \"1\" .
<http://e/a> <http://e/p> <http://e/b> .
"))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string doc s))
    (unwind-protect
         (progn
           (let ((g (make-graph)))
             (is (eql 3 (import-ntriples g doc)))
             (is (= 2 (triple-count g))))
           (let ((g (make-graph)))
             (is (eql 3 (import-nquads g doc)))
             (is (eql 1 (import-nquads g "<http://e/a> <http://e/p> \"2\" <http://e/g> .")))
             (is (= 3 (triple-count g))))
           (let ((g (make-graph)))
             (is (eql 3 (stream-import-ntriples g path)))
             (is (= 2 (triple-count g))))
           (let ((g (make-graph)))
             (is (eql 3 (stream-import-nquads g path)))
             (is (= 2 (triple-count g))))
           (is (eql 0 (import-nquads (make-graph) ""))))
      (delete-file path))))

(test import-ntriples-escapes
  "N-Triples literals and IRIs replace all escapes of the grammar,
including \\u, \\U, \\b, \\f and \\'"
  (let ((g (make-graph)))
    (import-ntriples g (format nil "<http://example.org/\\u00E9> <http://example.org/p> ~
\"\\u00E9\\U0001F600\\b\\f\\'\\\"\\\\\\n\" ."))
    (let ((tr (first (get-triples g))))
      (is (equal "http://example.org/é" (triple-subject tr)))
      (is (equal (format nil "é~C~C~C'\"\\~%" (code-char #x1F600) #\Backspace #\Page)
                 (rdf-literal-value (triple-object tr)))))))

(test import-turtle-large-double
  "A double too large for a single float is read as a double float, not
stored as an IRI named after the token"
  (let ((g (make-graph)))
    (import-turtle g "<http://example.org/a> <http://example.org/p> 1e40 , 1e400 .")
    (let ((objs (sort (mapcar #'triple-object (get-triples g)) #'string<
                      :key #'literal-lexical-form)))
      (is (every #'rdf-literal-p objs))
      (is (equal '("1e40" "1e400") (mapcar #'literal-lexical-form objs)))
      (is (every (lambda (o) (equal +xsd-double+ (rdf-literal-datatype o))) objs))
      (is (eql 1.0d40 (rdf-literal-value (first objs))))
      (is (eql 1.0d40 (rdf-literal-value (ariadne::convert-typed-literal "1e40" +xsd-double+)))))))
