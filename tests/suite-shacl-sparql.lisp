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

(test shacl-sparql-ask-only-constraint-warns
  "An sh:sparql constraint with sh:ask but no sh:select gives no results
and signals a shacl-ill-formed-shape-warning, once per shacl-validate call
although two focus nodes reach it. SPARQL-based constraints are defined
by exactly one sh:select (SHACL 5.1); sh:ask belongs to validators of
constraint components."
  (let ((g (make-graph :name "shsp-ask-only"))
        (warnings nil))
    (add-triple g (ex "n") (ex "p") (ex "o"))
    (add-triple g (ex "m") (ex "p") (ex "o"))
    (shacl-sparql-shapes g "
ex:shape a sh:NodeShape ;
  sh:targetSubjectsOf ex:p ;
  sh:sparql ex:askOnly .
ex:askOnly sh:message \"always fails\" ; sh:ask \"ASK { FILTER(false) }\" .")
    (let ((report (handler-bind ((shacl-ill-formed-shape-warning
                                   (lambda (w) (push w warnings) (muffle-warning w))))
                    (shacl-validate g))))
      (is-true (getf report :conforms))
      (is (= 1 (length warnings)))
      (is (typep (first warnings) 'warning))
      (is (equal (ex "shape") (shacl-ill-formed-shape-warning-shape (first warnings))))
      (is (equal (ex "askOnly") (shacl-ill-formed-shape-warning-constraint (first warnings))))
      (is (search "sh:select" (princ-to-string (first warnings)))))))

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

;;; ==========================================================================
;;; sh:sparql and custom components on every shape a focus node is
;;; validated against: nested sh:property shapes, sh:node, logical members
;;; and sh:qualifiedValueShape (SHACL 4.6, 4.7)
;;; ==========================================================================

(defparameter *shsp-forbid-bad-property*
  "sh:sparql [ sh:message \"bad value\" ; sh:select \"\"\"SELECT $this ?value
    WHERE { $this $PATH ?value . FILTER(?value = <http://example.org/bad>) }\"\"\" ]"
  "A sh:sparql constraint for a property shape: a result for the value
node ex:bad.")

(defparameter *shsp-bad-node-shape*
  "ex:NotBad a sh:NodeShape ;
  sh:sparql [ sh:message \"bad node\" ;
    sh:select \"SELECT $this WHERE { FILTER($this = <http://example.org/bad>) }\" ] ."
  "A node shape whose only constraint is a sh:sparql: ex:bad does not
conform, every other node does.")

(defun shsp-validate (turtle)
  "The result plists of validating TURTLE (sh: and ex: prefixes predeclared)."
  (let ((g (make-graph :name "shsp-depth")))
    (shacl-sparql-shapes g turtle)
    (getf (shacl-validate g) :results)))

(defun shsp-component-results (results name)
  "The results in RESULTS whose component is sh:<NAME>ConstraintComponent."
  (remove-if-not (lambda (r) (equal (getf r :source-constraint-component)
                                    (sh (concatenate 'string name "ConstraintComponent"))))
                 results))

(test shacl-sparql-on-property-shape-of-node-shape
  "A sh:sparql on a sh:property shape of a targeted node shape runs with
the focus node as $this and the property shape's path as $PATH"
  (let ((results (shsp-validate (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:P .
ex:P sh:path ex:p ; ~A .
ex:a ex:p ex:bad , ex:good ." *shsp-forbid-bad-property*))))
    (is (= 1 (length results)))
    (let ((r (first results)))
      (is (equal (ex "a") (getf r :focus-node)))
      (is (equal (ex "bad") (getf r :value)))
      (is (equal (ex "p") (getf r :result-path)))
      (is (equal (ex "P") (getf r :source-shape)))
      (is (equal (sh "SPARQLConstraintComponent") (getf r :source-constraint-component))))))

(test shacl-sparql-on-deeply-nested-property-shape
  "A sh:sparql on a property shape three sh:property levels down runs on
the value nodes of the shape above it"
  (let ((results (shsp-validate (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:property [ sh:path ex:q ; sh:property ex:R ] ] .
ex:R sh:path ex:r ; ~A .
ex:a ex:p ex:b . ex:b ex:q ex:c . ex:c ex:r ex:bad , ex:good ." *shsp-forbid-bad-property*))))
    (is (= 1 (length results)))
    (is (equal (ex "c") (getf (first results) :focus-node)))
    (is (equal (ex "bad") (getf (first results) :value)))
    (is (equal (ex "R") (getf (first results) :source-shape)))))

(test shacl-sparql-in-shape-reached-through-node
  "A sh:sparql of a shape reached through sh:node decides conformance:
only the value that fails it gets a sh:node result"
  (let ((results (shsp-validate (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:node ex:NotBad ] .
~A
ex:a ex:p ex:bad , ex:good ." *shsp-bad-node-shape*))))
    (is (= 1 (length results)))
    (is (equal (sh "NodeConstraintComponent") (getf (first results) :source-constraint-component)))
    (is (equal (ex "bad") (getf (first results) :value)))))

(defun getf-focus (result) (getf result :focus-node))

(test shacl-sparql-in-logical-members
  "A sh:sparql in a member of sh:not, sh:and, sh:or and sh:xone decides
whether a value conforms to the member, for members without and with
sh:path"
  (flet ((foci (constraint &optional (targets "ex:bad , ex:good"))
           (sort (mapcar #'getf-focus
                         (shsp-validate (format nil "
ex:S a sh:NodeShape ; sh:targetNode ~A ; ~A .
~A
ex:a ex:p ex:bad . ex:c ex:p ex:good ." targets constraint *shsp-bad-node-shape*)))
                 #'string<)))
    ;; ex:bad does not conform to ex:NotBad, ex:good does
    (is (equal (list (ex "good")) (foci "sh:not ex:NotBad")))
    (is (equal (list (ex "bad")) (foci "sh:and ( ex:NotBad )")))
    (is (equal (list (ex "bad")) (foci "sh:or ( ex:NotBad )")))
    (is (equal (list (ex "bad")) (foci "sh:xone ( ex:NotBad )")))
    ;; A member with sh:path: ex:a has the value ex:bad, ex:c does not
    (is (equal (list (ex "c"))
               (foci (format nil "sh:not [ sh:path ex:p ; ~A ]" *shsp-forbid-bad-property*)
                     "ex:a , ex:c")))
    (is (equal (list (ex "a"))
               (foci (format nil "sh:or ( [ sh:path ex:p ; ~A ] )" *shsp-forbid-bad-property*)
                     "ex:a , ex:c")))))


(test shacl-sparql-in-qualified-value-shape
  "A sh:sparql of a sh:qualifiedValueShape decides which values count"
  (let ((results (shsp-validate (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:qualifiedValueShape ex:NotBad ; sh:qualifiedMinCount 2 ] .
~A
ex:a ex:p ex:bad , ex:good ." *shsp-bad-node-shape*))))
    (is (= 1 (length results)))
    (is (equal (sh "QualifiedMinCountConstraintComponent")
               (getf (first results) :source-constraint-component)))))

(defparameter *shsp-forbid-components*
  "ex:ForbidSelect a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:forbidSelect ] ;
  sh:propertyValidator [ sh:select \"\"\"SELECT DISTINCT $this ?value
    WHERE { $this $PATH ?value . FILTER(?value = $forbidSelect) }\"\"\" ] ;
  sh:nodeValidator [ sh:select \"SELECT $this WHERE { FILTER($this = $forbidSelect) }\" ] .
ex:ForbidAsk a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:forbidAsk ] ;
  sh:validator [ sh:ask \"ASK { FILTER($value != $forbidAsk) }\" ] ."
  "A component with SELECT validators and one with an ASK validator, each
reporting the value given as its parameter.")

(defun shsp-component-results-by (results local-name)
  "The results in RESULTS whose component is ex:LOCAL-NAME."
  (remove-if-not (lambda (r) (equal (getf r :source-constraint-component) (ex local-name)))
                 results))

(test shacl-sparql-components-on-nested-property-shape
  "SELECT and ASK component validators run on a property shape two
sh:property levels below a targeted node shape"
  (let ((results (shsp-validate (format nil "~A
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ;
    sh:property ex:Q ] .
ex:Q sh:path ex:q ; ex:forbidSelect ex:bad ; ex:forbidAsk ex:bad2 .
ex:a ex:p ex:b . ex:b ex:q ex:bad , ex:bad2 , ex:good ." *shsp-forbid-components*))))
    (is (= 2 (length results)))
    (is (every (lambda (r) (and (equal (ex "b") (getf r :focus-node))
                                (equal (ex "Q") (getf r :source-shape))
                                (equal (ex "q") (getf r :result-path))))
               results))
    (is (equal (list (ex "bad")) (mapcar (lambda (r) (getf r :value))
                                         (shsp-component-results-by results "ForbidSelect"))))
    (is (equal (list (ex "bad2")) (mapcar (lambda (r) (getf r :value))
                                          (shsp-component-results-by results "ForbidAsk"))))))

(test shacl-sparql-components-in-shape-reached-through-node
  "SELECT and ASK component validators of a node shape reached through
sh:node decide conformance"
  (let ((results (shsp-validate (format nil "~A
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:node ex:N ] .
ex:N a sh:NodeShape ; ex:forbidSelect ex:bad ; ex:forbidAsk ex:bad2 .
ex:a ex:p ex:bad , ex:bad2 , ex:good ." *shsp-forbid-components*))))
    (is (= 2 (length (shsp-component-results results "Node"))))
    (is (equal (list (ex "bad") (ex "bad2"))
               (sort (mapcar (lambda (r) (getf r :value)) results) #'string<)))))

;;; ==========================================================================
;;; $PATH for complex paths (SHACL 2.3.1, 5.3, 6.3)
;;; ==========================================================================

(defun shsp-path-values (path &key (focus "ex:a"))
  "The sh:value of each result of a targeted property shape with sh:path
PATH whose sh:sparql reports every value reached through $PATH, sorted,
and the result paths."
  (let* ((g (make-graph :name "shsp-path"))
         (results (progn
                    (shacl-sparql-shapes g (format nil "
ex:P a sh:PropertyShape ; sh:targetNode ~A ; sh:path ~A ;
  sh:sparql [ sh:select \"SELECT $this ?value WHERE { $this $PATH ?value }\" ] .
ex:a ex:p ex:b . ex:b ex:q ex:c . ex:x ex:p ex:a . ex:b ex:p ex:d ." focus path))
                    (getf (shacl-validate g) :results))))
    (values (sort (mapcar (lambda (r) (getf r :value)) results) #'string<)
            (mapcar (lambda (r) (getf r :result-path)) results)
            (ariadne::prop-shape-path g (ex "P")))))

(test shacl-sparql-path-complex
  "$PATH becomes the SPARQL property path of a sequence, inverse,
alternative, zero-or-more and nested path, giving the value nodes the
SHACL path reaches; the result path is the path node"
  (dolist (case `(("( ex:p ex:q )" ,(ex "c"))
                  ("[ sh:inversePath ex:p ]" ,(ex "x"))
                  ("[ sh:alternativePath ( ex:q [ sh:inversePath ex:p ] ) ]" ,(ex "x"))
                  ("[ sh:alternativePath ( ex:p [ sh:inversePath ex:p ] ) ]" ,(ex "b") ,(ex "x"))
                  ("[ sh:zeroOrMorePath ex:p ]" ,(ex "a") ,(ex "b") ,(ex "d"))
                  ("[ sh:oneOrMorePath ex:p ]" ,(ex "b") ,(ex "d"))
                  ("[ sh:zeroOrOnePath ( ex:p ex:q ) ]" ,(ex "a") ,(ex "c"))))
    (multiple-value-bind (vals paths path) (shsp-path-values (first case))
      (is (equal (rest case) vals) "path ~A" (first case))
      (is (every (lambda (p) (equal path p)) paths) "result path of ~A" (first case))))
  ;; The inverse of a sequence, from ex:c: ex:a reaches ex:c through ex:p / ex:q
  (is (equal (list (ex "a"))
             (shsp-path-values "[ sh:inversePath ( ex:p ex:q ) ]" :focus "ex:c"))))

(test shacl-sparql-component-path-sequence
  "A SELECT property validator's $PATH and an ASK property validator's
value nodes follow a sequence path"
  (let ((results (shsp-validate (format nil "~A
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property ex:P .
ex:P sh:path ( ex:p ex:q ) ; ex:forbidSelect ex:c ; ex:forbidAsk ex:e .
ex:a ex:p ex:b . ex:b ex:q ex:c , ex:e . ex:a ex:q ex:c ." *shsp-forbid-components*))))
    (is (equal (list (ex "c")) (mapcar (lambda (r) (getf r :value))
                                       (shsp-component-results-by results "ForbidSelect"))))
    (is (equal (list (ex "e")) (mapcar (lambda (r) (getf r :value))
                                       (shsp-component-results-by results "ForbidAsk"))))
    (is (every (lambda (r) (ariadne::blank-node-p (getf r :result-path))) results))))

(test shacl-sparql-ill-formed-path-only-when-used
  "A custom component or sh:sparql constraint whose query doesn't use
$PATH runs on a property shape whose sh:path is ill-formed (a blank node
with none of the path properties), as the built-in constraints do; a
query that uses $PATH on such a path signals a SHACL-FAILURE. Before,
any such constraint aborted validation with a plain error"
  (let ((components "
ex:Always a sh:ConstraintComponent ; sh:parameter [ sh:path ex:always ] ;
  sh:propertyValidator [ sh:select \"SELECT $this WHERE { }\" ] .
ex:UsesPath a sh:ConstraintComponent ; sh:parameter [ sh:path ex:usesPath ] ;
  sh:propertyValidator [ sh:select \"SELECT $this ?value WHERE { $this $PATH ?value }\" ] .
"))
    (let ((results (shsp-validate (concatenate 'string components "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path [ ex:weird ex:x ] ; ex:always true ;
                sh:sparql [ sh:select \"SELECT $this WHERE { }\" ] ] .
ex:a ex:p 1 ."))))
      (is (= 1 (length (shsp-component-results results "SPARQL"))))
      (is (= 1 (length (remove-if-not (lambda (r) (equal (ex "Always")
                                                          (getf r :source-constraint-component)))
                                      results)))))
    (dolist (constraint (list "ex:usesPath true"
                              "sh:sparql [ sh:select \"SELECT $this ?value WHERE { $this $PATH ?value }\" ]"))
      (let ((f (shsp-failure-of (format nil "~A
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path [ ex:weird ex:x ] ; ~A ] .
ex:a ex:p 1 ." components constraint))))
        (is (typep f 'shacl-failure) "~A" constraint)
        (when f
          (is (equal (ex "a") (shacl-failure-focus-node f)))
          (is (search "not a well-formed property path" (shacl-failure-reason f))))))))

;;; ==========================================================================
;;; sh:message templates (SHACL 5.3.2, 6.3)
;;; ==========================================================================

(defun shsp-messages (turtle)
  "The :result-messages of the results of validating TURTLE, as (text
. language) pairs, sorted."
  (sort (loop for r in (shsp-validate turtle)
              append (mapcar (lambda (m) (cons (ariadne::rdf-literal-value m)
                                               (ariadne::rdf-literal-language m)))
                             (getf r :result-messages)))
        #'string< :key #'car))

(test shacl-sparql-message-template-constraint
  "{?value} and {$this} in the sh:message of a sh:sparql constraint are
filled in from the solution and the focus node; language tags are kept,
a placeholder without a value stays as written, and :result-message is
the first filled message"
  (let ((turtle "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:sparql [ sh:message \"{$this} has {?value} ({?missing})\"@en ,
                         \"{?value} bei {$this}\"@de ;
    sh:select \"SELECT $this ?value WHERE { $this <http://example.org/p> ?value }\" ] .
ex:a ex:p \"x\"@fr ."))
    (is (equal '(("http://example.org/a has x ({?missing})" . "en")
                 ("x bei http://example.org/a" . "de"))
               (sort (shsp-messages turtle) #'string> :key #'cdr)))
    (let ((r (first (shsp-validate turtle))))
      (is (member (getf r :result-message)
                  '("http://example.org/a has x ({?missing})" "x bei http://example.org/a")
                  :test #'equal)))))

(test shacl-sparql-message-template-components
  "{$param}, {$this} and {?value} in the sh:message of a SELECT validator
and {$value} in that of an ASK validator are filled in; a number is
written in its lexical form"
  (is (equal '(("http://example.org/a: http://example.org/bad is forbidden (http://example.org/bad)" . "en"))
             (shsp-messages "
ex:C a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:forbid ] ;
  sh:propertyValidator [
    sh:message \"{$this}: {?value} is forbidden ({$forbid})\"@en ;
    sh:select \"\"\"SELECT DISTINCT $this ?value
      WHERE { $this $PATH ?value . FILTER(?value = $forbid) }\"\"\" ] .
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; ex:forbid ex:bad ] .
ex:a ex:p ex:bad , ex:good .")))
  (is (equal '(("42 exceeds 10" . nil))
             (shsp-messages "
ex:Max a sh:ConstraintComponent ;
  sh:parameter [ sh:path ex:max ] ;
  sh:validator [ sh:message \"{$value} exceeds {$max}\" ;
    sh:ask \"ASK { FILTER($value <= $max) }\" ] .
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:n ; ex:max 10 ] .
ex:a ex:n 42 , 7 ."))))

(test shacl-sparql-message-from-component
  "Without sh:message on the shape or the validator, a component result
takes the component's sh:message (SHACL 5.3.2), with templates filled in"
  (is (equal '(("not ok: http://example.org/a" . nil))
             (shsp-messages "
ex:C a sh:ConstraintComponent ;
  sh:message \"not ok: {$this}\" ;
  sh:parameter [ sh:path ex:fail ] ;
  sh:validator [ sh:ask \"ASK { FILTER(false) }\" ] .
ex:S a sh:NodeShape ; sh:targetNode ex:a ; ex:fail true ."))))

;;; ==========================================================================
;;; Failures (SHACL 3.6.1): a validator query that signals an error
;;; ==========================================================================

(defun shsp-failure-of (turtle)
  "The SHACL-FAILURE that validating TURTLE signals, or NIL."
  (let ((g (make-graph :name "shsp-failure")))
    (shacl-sparql-shapes g turtle)
    (handler-case (progn (shacl-validate g) nil)
      (shacl-failure (f) f))))

(test shacl-sparql-validator-query-error-is-failure
  "An ASK or SELECT validator of a custom constraint component whose query
signals an error makes shacl-validate signal a SHACL-FAILURE naming the
shape, the component and the focus node, with the error as cause, at
node and at property level. Before, such a query counted as passed"
  (dolist (case '(("sh:nodeValidator" "sh:ask" "ASK { $this <http://example.org/p>{2} ?o }" nil)
                  ("sh:propertyValidator" "sh:ask" "ASK { $value <http://example.org/p>{2} ?o }" t)
                  ("sh:nodeValidator" "sh:select"
                   "SELECT $this ?x WHERE { $this <http://example.org/p> ?x } GROUP BY ?y" nil)
                  ("sh:propertyValidator" "sh:select"
                   "SELECT $this ?value WHERE { $this $PATH ?value } GROUP BY ?y" t)))
    (destructuring-bind (validator kind query property-p) case
      (let ((f (shsp-failure-of (format nil "
ex:C a sh:ConstraintComponent ; sh:parameter [ sh:path ex:param ] ;
  ~A [ ~A ~S ] .
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  ~:[ex:param 1~;sh:property ex:PS . ex:PS sh:path ex:p ; ex:param 1~] .
ex:a ex:p 1 ." validator kind query property-p))))
        (is (typep f 'shacl-failure) "~A ~A" validator kind)
        (when f
          (is (typep f 'error))
          (is (equal (ex (if property-p "PS" "S")) (shacl-failure-shape f)))
          (is (equal (ex "C") (shacl-failure-constraint f)))
          (is (equal (ex "a") (shacl-failure-focus-node f)))
          (is (typep (shacl-failure-cause f) 'error))
          (is (search (if (equal kind "sh:ask") "ASK query" "SELECT query") (shacl-failure-reason f)))
          (is (search (ex "C") (princ-to-string f))))))))

(test shacl-sparql-constraint-failures-are-shacl-failures
  "An sh:sparql constraint whose solution has ?failure true, whose query
uses a forbidden feature or signals an error signals a SHACL-FAILURE; the
?failure message text is kept"
  (let ((f (shsp-failure-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:sparql ex:c . ex:c sh:select \"SELECT $this ?failure WHERE { BIND(true AS ?failure) }\" .")))
    (is (typep f 'shacl-failure))
    (when f
      (is (equal (ex "c") (shacl-failure-constraint f)))
      (is (null (shacl-failure-cause f)))
      (is (search "reported a failure" (princ-to-string f)))))
  (let ((f (shsp-failure-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:sparql [ sh:select \"SELECT $this WHERE { $this ?p ?o MINUS { $this ?p ?o } }\" ] .")))
    (is (typep f 'shacl-failure))
    (when f (is (search "MINUS not allowed" (princ-to-string f)))))
  (let ((f (shsp-failure-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:sparql [ sh:select \"SELECT $this ?x WHERE { $this ?p ?x } GROUP BY ?y\" ] .")))
    (is (typep f 'shacl-failure))
    (when f (is (typep (shacl-failure-cause f) 'error)))))

(test shacl-sparql-malformed-query-is-failure
  "An sh:sparql constraint or an ASK validator whose query has a syntax
error that earlier versions accepted (an unclosed bracket, a trailing },
a dangling GROUP BY) signals a SHACL-FAILURE, also on a property shape
of a node shape. Before, such a query conformed"
  (dolist (query '("SELECT $this WHERE { FILTER (false"
                   "SELECT $this WHERE { FILTER (false) } }"
                   "SELECT $this WHERE { $this ?p ?o FILTER (false) } GROUP BY"))
    (dolist (property-p '(nil t))
      (let ((f (shsp-failure-of (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  ~:[sh:sparql [ sh:select ~S ]~;sh:property [ sh:path ex:p ; sh:sparql [ sh:select ~S ] ]~] .
ex:a ex:p 1 ." property-p query))))
        (is (typep f 'shacl-failure) "~S~:[~; on a property shape~]" query property-p)
        (when f (is (typep (shacl-failure-cause f) 'error))))))
  (let ((f (shsp-failure-of "
ex:C a sh:ConstraintComponent ; sh:parameter [ sh:path ex:param ] ;
  sh:validator [ sh:ask \"ASK { FILTER (true\" ] .
ex:S a sh:NodeShape ; sh:targetNode ex:a ; ex:param 1 .
ex:a ex:p 1 .")))
    (is (typep f 'shacl-failure))))

(test shacl-sparql-dollar-variables-are-ordinary
  "In a sh:sparql query $x is the variable ?x, and names that only start
like a pre-bound variable ($PATHX, $thisOne, $shapesGraphX) are ordinary
variables, also on a property shape of a node shape. Before, each was a
SHACL-FAILURE (\"unresolved pre-bound variable\")"
  (let ((results (shsp-validate "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:P .
ex:P sh:path ex:p ;
  sh:sparql [ sh:select \"\"\"SELECT $this ?value WHERE {
      $this $PATH $x . BIND ($x AS $PATHX) BIND ($PATHX AS $thisOne)
      BIND (1 AS $shapesGraphX) BIND (1 AS $currentShapeX)
      BIND ($thisOne AS ?value) FILTER (?value = <http://example.org/bad>) }\"\"\" ] .
ex:a ex:p ex:bad , ex:good .")))
    (is (equal (list (ex "bad")) (mapcar (lambda (r) (getf r :value)) results)))))

(test shacl-sparql-reassigning-prebound-still-rejected
  "AS $this (or ?this, $PATH, $shapesGraph, $currentShape) in a sh:sparql
query is still a SHACL-FAILURE, in BIND (also around a nested function
call) and in a SELECT expression"
  (dolist (query '("SELECT $this WHERE { BIND (true AS $this) }"
                   "SELECT $this WHERE { BIND (CONCAT(\\\"a\\\", \\\"b\\\") AS ?this) }"
                   "SELECT $this WHERE { BIND (1 AS $shapesGraph) }"
                   "SELECT $this (1 AS $currentShape) WHERE { }"
                   "SELECT $this WHERE { BIND (<http://example.org/p> AS $PATH) }"))
    (let ((f (shsp-failure-of (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:sparql [ sh:select \"~A\" ] .
ex:a ex:p 1 ." query))))
      (is (typep f 'shacl-failure) "~A" query)
      (when f (is (search "pre-bound" (princ-to-string f)) "~A" query)))))

(test shacl-sparql-message-template-variable-case
  "{?x} and {?X} in a sh:message take the values of the two variables ?x
and ?X of the query; {?value} still finds ?value, whose symbol is ?VALUE"
  (is (equal '(("1 2 v" . nil))
             (shsp-messages "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:sparql [ sh:message \"{?x} {?X} {?value}\" ;
    sh:select \"SELECT $this ?x ?X ?value WHERE { BIND (1 AS ?x) BIND (2 AS ?X) BIND (\\\"v\\\" AS ?value) }\" ] .
ex:a ex:p 1 ."))))
