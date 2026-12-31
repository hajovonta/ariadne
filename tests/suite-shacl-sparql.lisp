;;;; tests/suite-shacl-sparql.lisp
;;;; SHACL-SPARQL: sh:sparql constraints and SPARQL-based constraint components.
;;;; The W3C SHACL-SPARQL tests run separately (run-shacl-sparql.lisp); these
;;;; cover pre-binding and query checks that the W3C tests do not exercise.

(in-package #:ariadne/tests)

(in-suite :shacl-sparql)

(defparameter *shacl-sparql-prefixes*
  "@prefix sh: <http://www.w3.org/ns/shacl#> .
@prefix ex: <http://example.org/> .
")

(defun shacl-sparql-shapes (g turtle)
  "Import TURTLE (with sh: and ex: prefixes predeclared) into G."
  (import-turtle g (concatenate 'string *shacl-sparql-prefixes* turtle)))

(defun shacl-sparql-results (g)
  "Validate G; return its results as sorted (focus . value) pairs, with
literal values unwrapped."
  (sort (mapcar (lambda (r)
                  (cons (ariadne::lit-val (getf r :focus-node)) (ariadne::lit-val (getf r :value))))
                (getf (shacl-validate g) :results))
        #'string<
        :key (lambda (c) (format nil "~A ~A" (car c) (cdr c)))))

(defun shacl-sparql-member-shape (g select)
  "Add a node shape targeting objects of ex:inPackage, with one sh:sparql
constraint whose sh:select is SELECT."
  (shacl-sparql-shapes g (format nil "
ex:shape a sh:NodeShape ;
  sh:targetObjectsOf ex:inPackage ;
  sh:sparql [ sh:message \"member\" ; sh:select \"\"\"~A\"\"\" ] ." select)))

(defparameter *member-select*
  "SELECT $this ?path ?value WHERE { ?value <http://example.org/inPackage> $this }")

;;; ==========================================================================
;;; $this pre-binding: IRI vs. literal is decided by node type, not spelling
;;; ==========================================================================

(test shacl-sparql-this-http-iri
  "$this binds an http: IRI focus node as an IRI"
  (let ((g (make-graph :name "shsp-http")))
    (add-triple g (ex "fn") (ex "inPackage") (ex "pkg"))
    (shacl-sparql-member-shape g *member-select*)
    (is (equal (list (cons (ex "pkg") (ex "fn")))
               (shacl-sparql-results g)))))

(test shacl-sparql-this-iri-without-authority
  "$this binds IRIs without \"://\" (urn:, mailto:, custom schemes) as IRIs"
  (let ((g (make-graph :name "shsp-urn")))
    (add-triple g "urn:example:fn" (ex "inPackage") "urn:example:pkg")
    (add-triple g "mailto:a@example.org" (ex "inPackage") "mailto:list@example.org")
    (add-triple g "pkg:my-pkg/fn" (ex "inPackage") "pkg:my-pkg")
    (shacl-sparql-member-shape g *member-select*)
    (is (equal '(("mailto:list@example.org" . "mailto:a@example.org")
                 ("pkg:my-pkg" . "pkg:my-pkg/fn")
                 ("urn:example:pkg" . "urn:example:fn"))
               (shacl-sparql-results g)))))

(test shacl-sparql-this-blank-node
  "$this binds a blank node focus node so that it matches in a triple pattern"
  (let ((g (make-graph :name "shsp-bnode")))
    (add-triple g (ex "fn") (ex "inPackage") "_:pkg1")
    (shacl-sparql-member-shape g *member-select*)
    (is (equal (list (cons "_:pkg1" (ex "fn")))
               (shacl-sparql-results g)))))

(test shacl-sparql-this-literal
  "$this binds a literal focus node as a literal"
  (let ((g (make-graph :name "shsp-lit")))
    (add-triple g (ex "alice") (ex "name") (intern-literal "Alice" +xsd-string+))
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetObjectsOf ex:name ;
  sh:sparql [ sh:message \"m\" ;
    sh:select \"\"\"SELECT $this ?path ?value WHERE { ?value <http://example.org/name> $this . FILTER(isLiteral($this)) }\"\"\" ] .")
    (is (equal (list (cons "Alice" (ex "alice")))
               (shacl-sparql-results g)))))

(test shacl-sparql-component-this-iri-without-authority
  "A constraint component's SELECT validator binds a urn: focus node as an IRI"
  (let ((g (make-graph :name "shsp-comp-urn")))
    (add-triple g "urn:example:fn" (ex "inPackage") "urn:example:pkg")
    (shacl-sparql-shapes g "
ex:MemberComponent a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:reportMembers ] ;
  sh:nodeValidator [ sh:message \"member\" ;
    sh:select \"\"\"SELECT $this ?value WHERE { ?value <http://example.org/inPackage> $this }\"\"\" ] .
ex:shape a sh:NodeShape ;
  sh:targetObjectsOf ex:inPackage ;
  ex:reportMembers true .")
    (is (equal '("urn:example:pkg")
               (mapcar #'car (shacl-sparql-results g))))))

;;; ==========================================================================
;;; Literal pre-binding: datatype, language and escapes survive substitution
;;; ==========================================================================

(defun shacl-sparql-value-shape (g predicate)
  "Add a shape targeting objects of ex:PREDICATE whose sh:select reports
the subject pointing at each focus node through that predicate."
  (shacl-sparql-shapes g (format nil "
ex:shape a sh:NodeShape ;
  sh:targetObjectsOf ex:~A ;
  sh:sparql [ sh:message \"m\" ;
    sh:select \"\"\"SELECT $this ?path ?value WHERE { ?value <http://example.org/~A> $this }\"\"\" ] ." predicate predicate)))

(test shacl-sparql-this-typed-literal
  "$this keeps a typed literal's datatype (\"42\"^^xsd:integer, not \"42\")"
  (let ((g (make-graph :name "shsp-typed")))
    (shacl-sparql-shapes g "ex:alice ex:age 42 .")
    (shacl-sparql-value-shape g "age")
    (is (equal (list (cons 42 (ex "alice"))) (shacl-sparql-results g)))))

(test shacl-sparql-this-lang-literal
  "$this keeps a literal's language tag"
  (let ((g (make-graph :name "shsp-lang")))
    (shacl-sparql-shapes g "ex:alice ex:label \"Alice\"@en .")
    (shacl-sparql-value-shape g "label")
    (is (equal (list (cons "Alice" (ex "alice"))) (shacl-sparql-results g)))))

(test shacl-sparql-this-literal-with-quote-and-backslash
  "$this escapes quotes and backslashes in a literal"
  (let ((g (make-graph :name "shsp-esc")))
    (add-triple g (ex "f") (ex "path") (intern-literal "C:\\dir \"x\"" +xsd-string+))
    (shacl-sparql-value-shape g "path")
    (is (equal (list (cons "C:\\dir \"x\"" (ex "f"))) (shacl-sparql-results g)))))

(test shacl-sparql-this-in-ask-uses-same-term-rules
  "$this in an sh:ask next to sh:select is substituted like in sh:select"
  (let ((g (make-graph :name "shsp-ask-lit")))
    (add-triple g (ex "alice") (ex "name") (intern-literal "Alice" +xsd-string+))
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetObjectsOf ex:name ;
  sh:sparql [ sh:message \"m\" ;
    sh:select \"SELECT $this WHERE { FILTER(false) }\" ;
    sh:ask \"ASK { FILTER(isLiteral($this)) }\" ] .")
    (is-true (getf (shacl-validate g) :conforms))))

;;; ==========================================================================
;;; Constraint component parameters and $value
;;; ==========================================================================

(test shacl-sparql-component-iri-parameter
  "An IRI parameter value is substituted as an IRI"
  (let ((g (make-graph :name "shsp-comp-iri-param")))
    (add-triple g (ex "fn") (ex "inPackage") (ex "pkg"))
    (shacl-sparql-shapes g "
ex:MemberComponent a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:memberPredicate ] ;
  sh:nodeValidator [ sh:message \"member\" ;
    sh:select \"\"\"SELECT $this ?value WHERE { ?value $memberPredicate $this }\"\"\" ] .
ex:shape a sh:NodeShape ;
  sh:targetObjectsOf ex:inPackage ;
  ex:memberPredicate ex:inPackage .")
    (is (equal (list (ex "pkg")) (mapcar #'car (shacl-sparql-results g))))))

(test shacl-sparql-component-literal-parameter-escaped
  "A literal parameter value with a backslash and quotes is substituted intact"
  (let ((g (make-graph :name "shsp-comp-lit-param")))
    (add-triple g (ex "f") (ex "path") (intern-literal "C:\\dir \"x\"" +xsd-string+))
    (add-triple g (ex "g") (ex "path") (intern-literal "D:\\ok" +xsd-string+))
    (shacl-sparql-shapes g "
ex:ForbiddenComponent a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:forbidden ] ;
  sh:nodeValidator [ sh:message \"forbidden\" ;
    sh:select \"\"\"SELECT $this ?value WHERE { $this <http://example.org/path> ?value FILTER(?value = $forbidden) }\"\"\" ] .
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:path ;
  ex:forbidden \"C:\\\\dir \\\"x\\\"\" .")
    (is (equal (list (ex "f")) (mapcar #'car (shacl-sparql-results g))))))

(defun shacl-sparql-ask-validator-graph (ask &rest values)
  "A shape whose ex:p values are checked by a property validator with ASK.
VALUES are the objects of ex:p on ex:s."
  (let ((g (make-graph :name "shsp-ask-validator")))
    (dolist (v values) (add-triple g (ex "s") (ex "p") v))
    (shacl-sparql-shapes g (format nil "
ex:AskComponent a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:check ] ;
  sh:propertyValidator [ sh:message \"m\" ; sh:ask \"\"\"~A\"\"\" ] .
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:p ;
  sh:property [ sh:path ex:p ; ex:check true ] ." ask))
    g))

(test shacl-sparql-ask-validator-value-iri
  "$value in an ASK validator is an IRI for IRI values, with or without \"://\""
  (is-true (getf (shacl-validate (shacl-sparql-ask-validator-graph
                                  "ASK { FILTER(isIRI($value)) }"
                                  (ex "o") "urn:example:o"))
                 :conforms)))

(test shacl-sparql-ask-validator-value-literal
  "$value in an ASK validator is a literal for literal values; a false ASK is a violation"
  (let ((g (shacl-sparql-ask-validator-graph
            "ASK { FILTER(STRSTARTS(STR($value), \"ok\")) }"
            (intern-literal "ok \"quoted\" \\ value" +xsd-string+)
            (intern-literal "bad \"quoted\" \\ value" +xsd-string+))))
    (is (equal '("bad \"quoted\" \\ value")
               (mapcar #'cdr (shacl-sparql-results g))))))

;;; ==========================================================================
;;; BIND and pre-bound variables
;;; ==========================================================================

(test shacl-sparql-bind-new-var-then-this-same-line
  "BIND to a new variable followed by $this on the same line is allowed"
  (let ((g (make-graph :name "shsp-bind-ok")))
    (add-triple g (ex "fn") (ex "inPackage") (ex "pkg"))
    (shacl-sparql-member-shape
     g "SELECT $this ?path ?value WHERE { ?value <http://example.org/inPackage> ?p . BIND(?p AS ?q) FILTER(?q = $this) }")
    (is (equal (list (cons (ex "pkg") (ex "fn")))
               (shacl-sparql-results g)))))

(test shacl-sparql-bind-new-var-then-this-next-line
  "BIND to a new variable with $this on the next line is allowed"
  (let ((g (make-graph :name "shsp-bind-ok2")))
    (add-triple g (ex "fn") (ex "inPackage") (ex "pkg"))
    (shacl-sparql-member-shape
     g "SELECT $this ?path ?value WHERE { ?value <http://example.org/inPackage> ?p . BIND(?p AS ?q)
          FILTER(?q = $this) }")
    (is (equal (list (cons (ex "pkg") (ex "fn")))
               (shacl-sparql-results g)))))

(test shacl-sparql-bind-reassigning-prebound-rejected
  "BIND ... AS a pre-bound variable is rejected, in either case and sigil"
  (dolist (bind '("BIND(?p AS $this)" "bind(?p as $this)" "BIND(?p AS ?this)"
                  "BIND(?p AS $PATH)" "BIND(?p AS $shapesGraph)" "BIND(?p AS $currentShape)"))
    (let ((g (make-graph :name "shsp-bind-bad")))
      (add-triple g (ex "fn") (ex "inPackage") (ex "pkg"))
      (shacl-sparql-member-shape
       g (format nil "SELECT $this ?path ?value WHERE { ?value <http://example.org/inPackage> ?p . ~A }" bind))
      (signals error (shacl-validate g)))))

(test shacl-sparql-bind-to-prefixed-variable-name-allowed
  "BIND to a variable that only starts with a pre-bound name (?thisOne) is allowed"
  (let ((g (make-graph :name "shsp-bind-prefix")))
    (add-triple g (ex "fn") (ex "inPackage") (ex "pkg"))
    (shacl-sparql-member-shape
     g "SELECT $this ?path ?value WHERE { ?value <http://example.org/inPackage> ?p . BIND(?p AS ?thisOne) FILTER(?thisOne = $this) }")
    (is (equal (list (cons (ex "pkg") (ex "fn")))
               (shacl-sparql-results g)))))

;;; ==========================================================================
;;; sh:ask on sh:sparql
;;; ==========================================================================

(test shacl-sparql-ask-only-constraint-ignored
  "An sh:sparql constraint with sh:ask but no sh:select is ignored.
SPARQL-based constraints are defined by sh:select (SHACL 5.1); sh:ask belongs
to validators of constraint components. Ariadne does not warn about this."
  (let ((g (make-graph :name "shsp-ask-only")))
    (add-triple g (ex "n") (ex "p") (ex "o"))
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:p ;
  sh:sparql [ sh:message \"always fails\" ; sh:ask \"ASK { FILTER(false) }\" ] .")
    (is-true (getf (shacl-validate g) :conforms))))

;;; ==========================================================================
;;; Regression: forbidden-keyword scan must not match inside string literals,
;;; IRIs or comments (2026-12-27 form-graph trial, REPORT.md bug 2).
;;; ==========================================================================

(test shacl-sparql-forbidden-keyword-in-string-literal-allowed
  "A string literal that happens to contain a forbidden-keyword spelling
(e.g. \"LOAD\") is not mistaken for the LOAD update operation"
  (let ((g (make-graph :name "shsp-kw-literal")))
    (add-triple g (ex "fn") (ex "name") "LOAD")
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetObjectsOf ex:name ;
  sh:sparql [ sh:message \"tagged\" ; sh:select \"\"\"
    SELECT $this ?path ?value WHERE { ?value <http://example.org/name> $this . FILTER($this = \"LOAD\") }\"\"\" ] .")
    (is-false (getf (shacl-validate g) :conforms))))

(test shacl-sparql-forbidden-keyword-in-iri-allowed
  "A forbidden-keyword spelling inside an IRI is not mistaken for a SPARQL
update operation"
  (let ((g (make-graph :name "shsp-kw-iri")))
    (add-triple g (ex "n") (ex "p") (ex "o"))
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:p ;
  sh:sparql [ sh:message \"ok\" ; sh:select \"SELECT $this ?path ?value WHERE { $this <http://example.org/load> ?v . BIND($this AS ?value) }\" ] .")
    (is-true (getf (shacl-validate g) :conforms))))

(test shacl-sparql-forbidden-keyword-still-rejected-as-update
  "A real LOAD operation in the query text (not inside a literal/IRI) is
still rejected"
  (let ((g (make-graph :name "shsp-kw-real")))
    (add-triple g (ex "n") (ex "p") (ex "o"))
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:p ;
  sh:sparql [ sh:message \"bad\" ; sh:select \"SELECT $this ?path ?value WHERE { $this ?value ?o } ; LOAD <http://example.org/g>\" ] .")
    (signals error (shacl-validate g))))

;;; ==========================================================================
;;; Regression: GROUP BY $this (2026-12-30-group-by-this). $this is replaced
;;; by the focus node; the SELECT and GROUP BY items must both become the
;;; projected variable, or the query is rejected as "not in GROUP BY".
;;; ==========================================================================

(defun shacl-sparql-tag-graph ()
  "ex:a has three ex:tag values, ex:b one."
  (let ((g (make-graph :name "shsp-group-by")))
    (dolist (o '("x" "y" "z")) (add-triple g (ex "a") (ex "tag") (ex o)))
    (add-triple g (ex "b") (ex "tag") (ex "x"))
    g))

(test shacl-sparql-group-by-this
  "A sh:select with GROUP BY $this and HAVING is evaluated per focus node"
  (dolist (case '(("COUNT(?t) >= 3" "a") ("COUNT(?t) >= 1" "a" "b")
                  ("COUNT(DISTINCT ?t) >= 3" "a") ("COUNT(?t) >= 4")))
    (let ((g (shacl-sparql-tag-graph)))
      (shacl-sparql-shapes g (format nil "
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:tag ;
  sh:sparql [ sh:message \"tags\" ; sh:select \"\"\"
    SELECT $this WHERE { $this <http://example.org/tag> ?t } GROUP BY $this HAVING (~A)\"\"\" ] ."
                                     (first case)))
      (is (equal (mapcar #'ex (rest case)) (mapcar #'car (shacl-sparql-results g)))
          "HAVING (~A)" (first case)))))

(test shacl-sparql-group-by-this-with-other-key
  "GROUP BY with $this and another variable, in either order"
  (dolist (group-by '("$this ?t" "?t $this"))
    (let ((g (shacl-sparql-tag-graph)))
      (shacl-sparql-shapes g (format nil "
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:tag ;
  sh:sparql [ sh:message \"x\" ; sh:select \"\"\"
    SELECT $this ?t WHERE { $this <http://example.org/tag> ?t } GROUP BY ~A HAVING (?t = <http://example.org/x>)\"\"\" ] ."
                                     group-by))
      (is (equal (list (ex "a") (ex "b")) (mapcar #'car (shacl-sparql-results g)))
          "GROUP BY ~A" group-by))))

(test shacl-sparql-component-group-by-this
  "GROUP BY $this in a constraint component's validator"
  (let ((g (shacl-sparql-tag-graph)))
    (shacl-sparql-shapes g "
ex:MinTagsComponent a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:minTags ] ;
  sh:nodeValidator [ sh:message \"tags\" ;
    sh:select \"\"\"SELECT $this WHERE { $this <http://example.org/tag> ?t } GROUP BY $this HAVING (COUNT(?t) >= $minTags)\"\"\" ] .
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:tag ;
  ex:minTags 3 .")
    (is (equal (list (ex "a")) (mapcar #'car (shacl-sparql-results g))))))
;;; string literal (2026-12-28-select-in-literal).
;;; ==========================================================================

(defun shacl-sparql-text-shape (g needle)
  "Shape flagging ex:text values that contain NEEDLE."
  (shacl-sparql-shapes g (format nil "
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:text ;
  sh:sparql [ sh:message \"sql\" ; sh:select \"\"\"
    PREFIX ex: <http://example.org/>
    SELECT $this WHERE { $this ex:text ?t . FILTER(CONTAINS(?t, \"~A\")) }\"\"\" ] ." needle)))

(test shacl-sparql-select-in-string-literal-allowed
  "A string literal containing SELECT is not taken for a nested subquery"
  (dolist (needle '("SELECT" "FROM"))
    (let ((g (make-graph :name "shsp-select-literal")))
      (add-triple g (ex "q") (ex "text")
                  (intern-literal "SELECT * FROM users WHERE id = 1" +xsd-string+))
      (shacl-sparql-text-shape g needle)
      (is (= 1 (length (getf (shacl-validate g) :results)))
          "needle ~S" needle))))

(test shacl-sparql-unsupported-subquery-still-rejected
  "A real nested SELECT * is still rejected"
  (let ((g (make-graph :name "shsp-subquery")))
    (add-triple g (ex "q") (ex "text") "x")
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:text ;
  sh:sparql [ sh:message \"m\" ; sh:select \"\"\"
    SELECT $this WHERE { $this <http://example.org/text> ?t . { SELECT * WHERE { ?a ?b ?c } } }\"\"\" ] .")
    (signals error (shacl-validate g))))

;;; ==========================================================================
;;; Result mapping (SHACL 5.3.2): component, source constraint, ?path and
;;; ?value by name
;;; ==========================================================================

(test shacl-sparql-result-source-constraint
  "A sh:sparql result names sh:SPARQLConstraintComponent and the sh:sparql
node; ?value and ?path are read by name, not by column; without ?value a
node shape reports the focus node"
  (let ((g (make-graph :name "shsp-mapping")))
    (add-triple g (ex "fn") (ex "inPackage") (ex "pkg"))
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetObjectsOf ex:inPackage ;
  sh:sparql ex:byName , ex:noValue .
ex:byName sh:select \"\"\"SELECT ?value $this (<http://example.org/inPackage> AS ?path)
    WHERE { ?value <http://example.org/inPackage> $this }\"\"\" .
ex:noValue sh:select \"\"\"SELECT $this WHERE { ?x <http://example.org/inPackage> $this }\"\"\" .")
    (let* ((results (getf (shacl-validate g) :results))
           (by-name (find (ex "byName") results :key (lambda (r) (getf r :source-constraint))
                                                 :test #'equal))
           (no-value (find (ex "noValue") results :key (lambda (r) (getf r :source-constraint))
                                                  :test #'equal)))
      (is (= 2 (length results)))
      (is (every (lambda (r) (equal (sh "SPARQLConstraintComponent")
                                    (getf r :source-constraint-component)))
                 results))
      (is (equal (ex "fn") (getf by-name :value)))
      (is (equal (ex "inPackage") (getf by-name :result-path)))
      (is (equal (ex "pkg") (getf no-value :value)))
      (is (null (getf no-value :result-path))))))

(test shacl-sparql-result-property-shape-path
  "A sh:sparql constraint of a property shape reports its sh:path and the
property shape as source shape"
  (let ((g (make-graph :name "shsp-prop-path")))
    (add-triple g (ex "a") (ex "p") (ex "b"))
    (shacl-sparql-shapes g "
ex:P a sh:PropertyShape ; sh:targetNode ex:a ; sh:path ex:p ;
  sh:sparql [ sh:select \"\"\"SELECT $this ?value WHERE { $this $PATH ?value }\"\"\" ] .")
    (let ((results (getf (shacl-validate g) :results)))
      (is (= 1 (length results)))
      (is (equal (ex "p") (getf (first results) :result-path)))
      (is (equal (ex "b") (getf (first results) :value)))
      (is (equal (ex "P") (getf (first results) :source-shape))))))

(test shacl-sparql-component-result-mapping
  "A SPARQL-based constraint component's results name the component and
take ?value by name"
  (let ((g (make-graph :name "shsp-component-mapping")))
    (add-triple g (ex "a") (ex "p") (ex "b"))
    (shacl-sparql-shapes g "
ex:Comp a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:forbidden ] ;
  sh:propertyValidator [ sh:select \"\"\"SELECT DISTINCT $this ?value
    WHERE { $this $PATH ?value . FILTER (?value = $forbidden) }\"\"\" ] .
ex:shape a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; ex:forbidden ex:b ] .")
    (let ((results (getf (shacl-validate g) :results)))
      (is (= 1 (length results)))
      (is (equal (ex "Comp") (getf (first results) :source-constraint-component)))
      (is (equal (ex "b") (getf (first results) :value))))))

(test shacl-sparql-component-on-nested-property-of-property-shape
  "A custom component on a sh:property of a property shape that has its
own target runs with each value node of the outer path as focus node"
  (let ((g (make-graph :name "shsp-component-nested")))
    (add-triple g (ex "a") (ex "p") (ex "b"))
    (add-triple g (ex "a") (ex "p") (ex "c"))
    (add-triple g (ex "b") (ex "q") (ex "bad"))
    (add-triple g (ex "c") (ex "q") (ex "good"))
    (shacl-sparql-shapes g "
ex:Comp a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:forbidden ] ;
  sh:propertyValidator [ sh:select \"\"\"SELECT DISTINCT $this ?value
    WHERE { $this $PATH ?value . FILTER (?value = $forbidden) }\"\"\" ] .
ex:P a sh:PropertyShape ; sh:targetNode ex:a ; sh:path ex:p ;
  sh:property ex:Q .
ex:Q sh:path ex:q ; ex:forbidden ex:bad .")
    (let ((results (getf (shacl-validate g) :results)))
      (is (= 1 (length results)))
      (is (equal (ex "Comp") (getf (first results) :source-constraint-component)))
      (is (equal (ex "b") (getf (first results) :focus-node)))
      (is (equal (ex "bad") (getf (first results) :value)))
      (is (equal (ex "q") (getf (first results) :result-path)))
      (is (equal (ex "Q") (getf (first results) :source-shape))))))

(test shacl-sparql-component-skips-deactivated-nested-property
  "A custom component on a deactivated sh:property shape gives no result,
under a targeted property shape and under a targeted node shape"
  (flet ((results-for (outer)
           (let ((g (make-graph :name "shsp-component-deactivated")))
             (add-triple g (ex "a") (ex "p") (ex "b"))
             (add-triple g (ex "b") (ex "q") (ex "bad"))
             (shacl-sparql-shapes g (concatenate 'string "
ex:Comp a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:forbidden ] ;
  sh:propertyValidator [ sh:ask \"ASK { FILTER NOT EXISTS { $this $PATH $forbidden } }\" ] .
ex:Q sh:path ex:q ; ex:forbidden ex:bad ; sh:deactivated true .
" outer))
             (getf (shacl-validate g) :results))))
    (is (null (results-for
               "ex:P a sh:PropertyShape ; sh:targetNode ex:a ; sh:path ex:p ; sh:property ex:Q .")))
    (is (null (results-for
               "ex:P a sh:NodeShape ; sh:targetNode ex:b ; sh:property ex:Q .")))))
