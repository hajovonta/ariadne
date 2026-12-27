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
