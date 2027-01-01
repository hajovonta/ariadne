;;;; tests/suite-shacl.lisp
;;;; Tests for SHACL (Shapes Constraint Language) validation

(in-package #:ariadne/tests)

(in-suite :shacl)

(defvar *sh* "http://www.w3.org/ns/shacl#")
(defvar *rdf* "http://www.w3.org/1999/02/22-rdf-syntax-ns#")
(defvar *xsd* "http://www.w3.org/2001/XMLSchema#")
(defvar *ex* "http://example.org/")

(defun sh (name) (concatenate 'string *sh* name))
(defun rdf (name) (concatenate 'string *rdf* name))
(defun xsd (name) (concatenate 'string *xsd* name))
(defun ex (name) (concatenate 'string *ex* name))

;;; ==========================================================================
;;; Target declarations
;;; ==========================================================================

(test shacl-target-class
  "sh:targetClass selects instances of a class"
  (let ((g (make-graph :name "shacl-tc")))
    ;; Shape
    (add-triple g (ex "PersonShape") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "PersonShape") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "PersonShape") (sh "property") (ex "NameProp"))
    (add-triple g (ex "NameProp") (sh "path") (ex "name"))
    (add-triple g (ex "NameProp") (sh "minCount") "1")
    ;; Data — alice has name, bob doesn't
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "name") "Alice")
    (add-triple g (ex "bob") (rdf "type") (ex "Person"))
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms))
      (is (= 1 (length (getf report :results))))
      (is (string= (ex "bob") (getf (first (getf report :results)) :focus-node))))))

(test shacl-target-node
  "sh:targetNode validates specific nodes"
  (let ((g (make-graph :name "shacl-tn")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetNode") (ex "alice"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "age"))
    (add-triple g (ex "P1") (sh "minCount") "1")
    ;; alice has no age
    (add-triple g (ex "alice") (ex "name") "Alice")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms))
      (is (= 1 (length (getf report :results)))))))

(test shacl-target-subjects-of
  "sh:targetSubjectsOf selects subjects of a predicate"
  (let ((g (make-graph :name "shacl-tso")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetSubjectsOf") (ex "knows"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "name"))
    (add-triple g (ex "P1") (sh "minCount") "1")
    ;; alice knows bob but has no name
    (add-triple g (ex "alice") (ex "knows") (ex "bob"))
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

;;; ==========================================================================
;;; Cardinality constraints
;;; ==========================================================================

(test shacl-min-count
  "sh:minCount validates minimum cardinality"
  (let ((g (make-graph :name "shacl-minc")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "name"))
    (add-triple g (ex "P1") (sh "minCount") "2")
    ;; alice has only 1 name
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "name") "Alice")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-max-count
  "sh:maxCount validates maximum cardinality"
  (let ((g (make-graph :name "shacl-maxc")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "name"))
    (add-triple g (ex "P1") (sh "maxCount") "1")
    ;; alice has 2 names
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "name") "Alice")
    (add-triple g (ex "alice") (ex "name") "Ali")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-cardinality-pass
  "Cardinality constraints pass when satisfied"
  (let ((g (make-graph :name "shacl-card-ok")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "name"))
    (add-triple g (ex "P1") (sh "minCount") "1")
    (add-triple g (ex "P1") (sh "maxCount") "2")
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "name") "Alice")
    (let ((report (shacl-validate g)))
      (is-true (getf report :conforms)))))

;;; ==========================================================================
;;; Datatype constraint
;;; ==========================================================================

(test shacl-datatype
  "sh:datatype validates literal datatype"
  (let ((g (make-graph :name "shacl-dt")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "age"))
    (add-triple g (ex "P1") (sh "datatype") (xsd "integer"))
    ;; alice has string age
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "age") "thirty")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-datatype-integer-pass
  "sh:datatype xsd:integer passes for numeric strings"
  (let ((g (make-graph :name "shacl-dt-ok")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "age"))
    (add-triple g (ex "P1") (sh "datatype") (xsd "integer"))
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "age") 30)
    (let ((report (shacl-validate g)))
      (is-true (getf report :conforms)))))

;;; ==========================================================================
;;; Pattern constraint
;;; ==========================================================================

(test shacl-pattern
  "sh:pattern validates regex on values"
  (let ((g (make-graph :name "shacl-pat")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "email"))
    (add-triple g (ex "P1") (sh "pattern") "^.+@.+\\..+$")
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "email") "not-an-email")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

;;; ==========================================================================
;;; nodeKind constraint
;;; ==========================================================================

(test shacl-node-kind-iri
  "sh:nodeKind sh:IRI rejects literals"
  (let ((g (make-graph :name "shacl-nk")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "knows"))
    (add-triple g (ex "P1") (sh "nodeKind") (sh "IRI"))
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "knows") (intern-literal "just-a-string" +xsd-string+))
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-node-kind-by-type
  "sh:nodeKind decides IRI / blank node / literal by node type, not spelling"
  (let ((values (list (ex "x") "urn:example:x" "mailto:a@example.org" "_:b1"
                      (intern-literal "s" +xsd-string+) (intern-literal "s" +rdf-langstring+ "en")
                      42 t))
        ;; expected match per value, in the order above
        (table '(("IRI"                t   t   t   nil nil nil nil nil)
                 ("BlankNode"          nil nil nil t   nil nil nil nil)
                 ("Literal"            nil nil nil nil t   t   t   t)
                 ("BlankNodeOrIRI"     t   t   t   t   nil nil nil nil)
                 ("IRIOrLiteral"       t   t   t   nil t   t   t   t)
                 ("BlankNodeOrLiteral" nil nil nil t   t   t   t   t))))
    (dolist (row table)
      (loop for val in values
            for expected in (rest row)
            do (is (eq expected
                       (not (null (ariadne::value-matches-node-kind-p val (sh (first row))))))
                   "sh:~A on ~S: expected ~A" (first row) val expected)))))

;;; ==========================================================================
;;; sh:in constraint
;;; ==========================================================================

(test shacl-in
  "sh:in validates value is in allowed list"
  (let ((g (make-graph :name "shacl-in")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "status"))
    ;; Allowed values as an RDF list (simplified: use multiple sh:in triples)
    (add-triple g (ex "P1") (sh "in") "active")
    (add-triple g (ex "P1") (sh "in") "inactive")
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "status") "unknown")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

;;; ==========================================================================
;;; Validation report format
;;; ==========================================================================

(test shacl-report-structure
  "Validation report has standard structure"
  (let ((g (make-graph :name "shacl-report")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "name"))
    (add-triple g (ex "P1") (sh "minCount") "1")
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (let ((report (shacl-validate g)))
      (is (member :conforms report))
      (is (member :results report))
      (let ((r (first (getf report :results))))
        (is (getf r :focus-node))
        (is (getf r :result-path))
        (is (getf r :source-shape))
        (is (getf r :result-message))))))

(test shacl-conforms-empty
  "Graph with no shapes conforms"
  (let ((g (make-graph :name "shacl-empty")))
    (add-triple g (ex "alice") (ex "name") "Alice")
    (let ((report (shacl-validate g)))
      (is-true (getf report :conforms)))))

;;; ==========================================================================
;;; Phase 2: Value range constraints
;;; ==========================================================================

(test shacl-min-inclusive
  "sh:minInclusive validates minimum value"
  (let ((g (make-graph :name "shacl-mini")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "age"))
    (add-triple g (ex "P1") (sh "minInclusive") 0)
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "age") -1)
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-max-inclusive
  "sh:maxInclusive validates maximum value"
  (let ((g (make-graph :name "shacl-maxi")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "age"))
    (add-triple g (ex "P1") (sh "maxInclusive") 150)
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "age") 200)
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-min-exclusive
  "sh:minExclusive validates strict minimum"
  (let ((g (make-graph :name "shacl-mine")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "score"))
    (add-triple g (ex "P1") (sh "minExclusive") 0)
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "score") 0)
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-max-exclusive
  "sh:maxExclusive validates strict maximum"
  (let ((g (make-graph :name "shacl-maxe")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "score"))
    (add-triple g (ex "P1") (sh "maxExclusive") 100)
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "score") 100)
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-range-pass
  "Value range constraints pass when satisfied"
  (let ((g (make-graph :name "shacl-range-ok")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "age"))
    (add-triple g (ex "P1") (sh "minInclusive") 0)
    (add-triple g (ex "P1") (sh "maxInclusive") 150)
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "age") 30)
    (let ((report (shacl-validate g)))
      (is-true (getf report :conforms)))))

;;; ==========================================================================
;;; Phase 2: String length constraints
;;; ==========================================================================

(test shacl-min-length
  "sh:minLength validates minimum string length"
  (let ((g (make-graph :name "shacl-minl")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "name"))
    (add-triple g (ex "P1") (sh "minLength") 3)
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "name") "Al")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-max-length
  "sh:maxLength validates maximum string length"
  (let ((g (make-graph :name "shacl-maxl")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "code"))
    (add-triple g (ex "P1") (sh "maxLength") 5)
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "code") "ABCDEF")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

;;; ==========================================================================
;;; Phase 2: sh:hasValue
;;; ==========================================================================

(test shacl-has-value
  "sh:hasValue requires a specific value"
  (let ((g (make-graph :name "shacl-hv")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "status"))
    (add-triple g (ex "P1") (sh "hasValue") "active")
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "status") "inactive")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

;;; ==========================================================================
;;; Phase 2: sh:class
;;; ==========================================================================

(test shacl-class
  "sh:class requires values to be instances of a class"
  (let ((g (make-graph :name "shacl-cls")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "knows"))
    (add-triple g (ex "P1") (sh "class") (ex "Person"))
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "knows") (ex "fido"))
    ;; fido is not a Person
    (add-triple g (ex "fido") (rdf "type") (ex "Dog"))
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

;;; ==========================================================================
;;; Phase 3: Logical operators
;;; ==========================================================================

(test shacl-not
  "sh:not inverts a shape constraint"
  (let ((g (make-graph :name "shacl-not")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "status"))
    ;; Must NOT have datatype integer (i.e. must be a string)
    (add-triple g (ex "P1") (sh "not") (ex "NotShape"))
    (add-triple g (ex "NotShape") (sh "datatype") (xsd "integer"))
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "status") 42)
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-not-pass
  "sh:not passes when inner constraint fails"
  (let ((g (make-graph :name "shacl-not-ok")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "status"))
    (add-triple g (ex "P1") (sh "not") (ex "NotShape"))
    (add-triple g (ex "NotShape") (sh "datatype") (xsd "integer"))
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "status") "active")
    (let ((report (shacl-validate g)))
      (is-true (getf report :conforms)))))

(test shacl-and
  "sh:and requires all sub-shapes to pass"
  (let ((g (make-graph :name "shacl-and")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "age"))
    ;; AND: must be integer AND >= 0
    (add-triple g (ex "P1") (sh "and") (ex "And1"))
    (add-triple g (ex "P1") (sh "and") (ex "And2"))
    (add-triple g (ex "And1") (sh "datatype") (xsd "integer"))
    (add-triple g (ex "And2") (sh "minInclusive") 0)
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "age") -5)
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-or
  "sh:or requires at least one sub-shape to pass"
  (let ((g (make-graph :name "shacl-or")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "contact"))
    ;; OR: must match email pattern OR be an IRI
    (add-triple g (ex "P1") (sh "or") (ex "Or1"))
    (add-triple g (ex "P1") (sh "or") (ex "Or2"))
    (add-triple g (ex "Or1") (sh "pattern") "^.+@.+$")
    (add-triple g (ex "Or2") (sh "nodeKind") (sh "IRI"))
    ;; "hello" matches neither
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "contact") (intern-literal "hello" +xsd-string+))
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

(test shacl-or-pass
  "sh:or passes when at least one sub-shape matches"
  (let ((g (make-graph :name "shacl-or-ok")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "contact"))
    (add-triple g (ex "P1") (sh "or") (ex "Or1"))
    (add-triple g (ex "P1") (sh "or") (ex "Or2"))
    (add-triple g (ex "Or1") (sh "pattern") "^.+@.+$")
    (add-triple g (ex "Or2") (sh "nodeKind") (sh "IRI"))
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "contact") (intern-literal "alice@example.org" +xsd-string+))
    (let ((report (shacl-validate g)))
      (is-true (getf report :conforms)))))

(test shacl-xone
  "sh:xone requires exactly one sub-shape to pass"
  (let ((g (make-graph :name "shacl-xone")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "id"))
    ;; XONE: must be integer XOR match pattern (not both)
    (add-triple g (ex "P1") (sh "xone") (ex "X1"))
    (add-triple g (ex "P1") (sh "xone") (ex "X2"))
    (add-triple g (ex "X1") (sh "datatype") (xsd "integer"))
    (add-triple g (ex "X2") (sh "datatype") (xsd "string"))
    ;; 42 is integer — matches X1 only — should pass
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "id") 42)
    (let ((report (shacl-validate g)))
      (is-true (getf report :conforms)))))

(test shacl-xone-fail-both
  "sh:xone fails when more than one sub-shape passes"
  (let ((g (make-graph :name "shacl-xone-f")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Person"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "val"))
    ;; Both sub-shapes accept integers
    (add-triple g (ex "P1") (sh "xone") (ex "X1"))
    (add-triple g (ex "P1") (sh "xone") (ex "X2"))
    (add-triple g (ex "X1") (sh "datatype") (xsd "integer"))
    (add-triple g (ex "X2") (sh "minInclusive") 0)
    ;; 42 matches both — should fail
    (add-triple g (ex "alice") (rdf "type") (ex "Person"))
    (add-triple g (ex "alice") (ex "val") 42)
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms)))))

;;; ==========================================================================
;;; Regression: sh:or (and sibling logical operators) member shapes that are
;;; property shapes must be checked via their own sh:path, not against the
;;; focus node directly (2026-12-27 form-graph trial, REPORT.md bug 1).
;;; ==========================================================================

(test shacl-or-property-shape-member-uses-its-own-path
  "A member of sh:or with sh:path is checked by resolving that path from the
value, not by applying its constraints to the value itself"
  (let ((g (make-graph :name "shacl-or-path")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Call"))
    (add-triple g (ex "S1") (sh "or") (ex "Or1"))
    (add-triple g (ex "S1") (sh "or") (ex "Or2"))
    (add-triple g (ex "Or1") (sh "path") (ex "head"))
    (add-triple g (ex "Or1") (sh "hasValue") (ex "car"))
    (add-triple g (ex "Or2") (sh "path") (ex "head"))
    (add-triple g (ex "Or2") (sh "hasValue") (ex "nothing"))
    ;; c1's ex:head is ex:eval — matches neither member's path value, so it
    ;; must be reported; c2's ex:head is ex:car — matches Or1 via its path.
    (add-triple g (ex "c1") (rdf "type") (ex "Call"))
    (add-triple g (ex "c1") (ex "head") (ex "eval"))
    (add-triple g (ex "c2") (rdf "type") (ex "Call"))
    (add-triple g (ex "c2") (ex "head") (ex "car"))
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms))
      (is (equal (list (ex "c1"))
                 (mapcar (lambda (r) (getf r :focus-node)) (getf report :results)))))))

(test shacl-or-property-shape-member-pass
  "sh:or of property-shape members passes once one member's path resolves
to the required value"
  (let ((g (make-graph :name "shacl-or-path-ok")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Call"))
    (add-triple g (ex "S1") (sh "or") (ex "Or1"))
    (add-triple g (ex "S1") (sh "or") (ex "Or2"))
    (add-triple g (ex "Or1") (sh "path") (ex "head"))
    (add-triple g (ex "Or1") (sh "hasValue") (ex "car"))
    (add-triple g (ex "Or2") (sh "path") (ex "head"))
    (add-triple g (ex "Or2") (sh "hasValue") (ex "nothing"))
    (add-triple g (ex "c2") (rdf "type") (ex "Call"))
    (add-triple g (ex "c2") (ex "head") (ex "car"))
    (let ((report (shacl-validate g)))
      (is-true (getf report :conforms)))))

;;; ==========================================================================
;;; Regression: sh:hasValue must hold against the whole value set, so it must
;;; still catch a violation when the path reaches zero values, and must
;;; report exactly one violation (not one per value) when it reaches several
;;; (2026-12-27 form-graph trial, REPORT.md bug 3).
;;; ==========================================================================

(test shacl-has-value-path-reaches-nothing
  "sh:hasValue is violated when its path reaches no values at all, not just
when it reaches a different value"
  (let ((g (make-graph :name "shacl-hv-empty")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Call"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "tag"))
    (add-triple g (ex "P1") (sh "hasValue") "x")
    (add-triple g (ex "c") (rdf "type") (ex "Call"))
    ;; ex:c has no ex:tag at all.
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms))
      (is (equal (list (ex "c"))
                 (mapcar (lambda (r) (getf r :focus-node)) (getf report :results)))))))

(test shacl-has-value-multiple-values-one-violation
  "sh:hasValue reports exactly one violation even when several values fail
to satisfy it"
  (let ((g (make-graph :name "shacl-hv-multi")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetClass") (ex "Call"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "tag"))
    (add-triple g (ex "P1") (sh "hasValue") "x")
    (add-triple g (ex "c") (rdf "type") (ex "Call"))
    (add-triple g (ex "c") (ex "tag") "y")
    (add-triple g (ex "c") (ex "tag") "z")
    (let ((report (shacl-validate g)))
      (is-false (getf report :conforms))
      (is (= 1 (length (getf report :results)))))))

;;; ==========================================================================
;;; Validation report graph (shacl-report-graph)
;;; ==========================================================================

(defun report-results (rg)
  "Result nodes of the report graph RG."
  (let ((root (triple-subject (first (get-triples rg :predicate (rdf "type")
                                                     :object (sh "ValidationReport"))))))
    (mapcar #'triple-object (get-triples rg :subject root :predicate (sh "result")))))

(defun report-value (rg node pred)
  (let ((tr (first (get-triples rg :subject node :predicate pred))))
    (when tr (triple-object tr))))

(defun same-path-structure-p (g1 n1 g2 n2)
  "Is the blank-node structure at N1 in G1 the same as at N2 in G2?"
  (if (or (not (ariadne::blank-node-p n1)) (not (ariadne::blank-node-p n2)))
      (equal n1 n2)
      (let ((t1 (get-triples g1 :subject n1)) (t2 (get-triples g2 :subject n2)))
        (and (= (length t1) (length t2))
             (every (lambda (a)
                      (some (lambda (b)
                              (and (equal (triple-predicate a) (triple-predicate b))
                                   (same-path-structure-p g1 (triple-object a) g2 (triple-object b))))
                            t2))
                    t1)))))

(defun path-blank-nodes (g node)
  "All blank nodes of the path structure at NODE in G."
  (when (ariadne::blank-node-p node)
    (cons node (mapcan (lambda (tr) (path-blank-nodes g (triple-object tr)))
                       (get-triples g :subject node)))))

(test shacl-report-graph-conforms
  "A conforming graph gives a report with sh:conforms true and no sh:result"
  (let ((g (make-graph :name "shacl-rg-ok")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetNode") (ex "alice"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "name"))
    (add-triple g (ex "P1") (sh "minCount") 1)
    (add-triple g (ex "alice") (ex "name") "Alice")
    (let* ((report (shacl-validate g))
           (rg (shacl-report-graph g report))
           (roots (get-triples rg :predicate (rdf "type") :object (sh "ValidationReport"))))
      (is (= 1 (length roots)))
      (is (ariadne::blank-node-p (triple-subject (first roots))))
      (is (eq t (report-value rg (triple-subject (first roots)) (sh "conforms"))))
      (is (null (get-triples rg :predicate (sh "result"))))
      (is (= 2 (triple-count rg))))))

(test shacl-report-graph-min-count
  "A minCount violation gives one result with focus node, path, severity
and source shape, and the shacl-validate plist keeps its keys"
  (let ((g (make-graph :name "shacl-rg-min")))
    (add-triple g (ex "S1") (rdf "type") (sh "NodeShape"))
    (add-triple g (ex "S1") (sh "targetNode") (ex "bob"))
    (add-triple g (ex "S1") (sh "property") (ex "P1"))
    (add-triple g (ex "P1") (sh "path") (ex "name"))
    (add-triple g (ex "P1") (sh "minCount") 1)
    (let* ((report (shacl-validate g))
           (rg (shacl-report-graph g report))
           (results (report-results rg))
           (r (first results))
           (root (triple-subject (first (get-triples rg :predicate (sh "result"))))))
      ;; The keys before FEAT-003 come first, in their old order; results
      ;; now also carry :source-constraint-component
      (is (equal '(:focus-node :result-path :source-shape :result-message :value :result-severity
                   :source-constraint-component)
                 (loop for k in (first (getf report :results)) by #'cddr collect k)))
      (is (equal (sh "MinCountConstraintComponent")
                 (report-value rg r (sh "sourceConstraintComponent"))))
      (is (equal (ex "P1") (report-value rg r (sh "sourceShape"))))
      (is (null (report-value rg root (sh "conforms"))))
      (is (has-triple-p rg root (sh "conforms") nil))
      (is (= 1 (length results)))
      (is (ariadne::blank-node-p r))
      (is (has-triple-p rg r (rdf "type") (sh "ValidationResult")))
      (is (equal (ex "bob") (report-value rg r (sh "focusNode"))))
      (is (equal (ex "name") (report-value rg r (sh "resultPath"))))
      (is (equal (sh "Violation") (report-value rg r (sh "resultSeverity"))))
      (is (equal (getf (first (getf report :results)) :source-shape)
                 (report-value rg r (sh "sourceShape"))))
      (is (null (get-triples rg :subject r :predicate (sh "value")))))))

(test shacl-report-graph-cloned-paths
  "Blank-node result paths (sequence with an inverse path) are copied per
result: no two results share path blank nodes, the structure equals the
original, and report blank nodes do not occur in the data graph"
  (let ((g (make-graph :name "shacl-rg-path")))
    (import-turtle g "@prefix ex: <http://example.org/> .
@prefix sh: <http://www.w3.org/ns/shacl#> .
ex:S1 a sh:NodeShape ; sh:targetNode ex:a, ex:b ;
  sh:property ex:P1 .
ex:P1 sh:path ( ex:p [ sh:inversePath ex:q ] ) ; sh:minCount 1 .")
    (let* ((report (shacl-validate g))
           (rg (shacl-report-graph g report))
           (results (report-results rg))
           (original (triple-object (first (get-triples g :subject (ex "P1") :predicate (sh "path")))))
           (paths (mapcar (lambda (r) (report-value rg r (sh "resultPath"))) results)))
      (is (= 2 (length results)))
      (is (every #'ariadne::blank-node-p paths))
      (is (every (lambda (p) (same-path-structure-p g original rg p)) paths))
      (let ((b1 (path-blank-nodes rg (first paths)))
            (b2 (path-blank-nodes rg (second paths))))
        (is (= 3 (length b1)))
        (is (null (intersection b1 b2 :test #'equal))))
      (is (notany (lambda (tr)
                    (or (and (ariadne::blank-node-p (triple-subject tr))
                             (get-triples g :subject (triple-subject tr)))
                        (and (ariadne::blank-node-p (triple-object tr))
                             (get-triples g :subject (triple-object tr)))))
                  (get-triples rg))))))

;;; ==========================================================================
;;; Validation result contents (SHACL 3.6.2, section 4 result definitions)
;;; ==========================================================================

(defparameter *shacl-result-prefixes*
  "@prefix ex: <http://example.org/> .
@prefix sh: <http://www.w3.org/ns/shacl#> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
")

(defun shacl-result-graph (turtle)
  "A graph holding TURTLE (with ex:, sh:, xsd:, rdf: and rdfs: prefixes)."
  (let ((g (make-graph :name "shacl-results")))
    (import-turtle g (concatenate 'string *shacl-result-prefixes* turtle))
    g))

(defun shacl-results-of (turtle)
  "The result plists of validating TURTLE."
  (getf (shacl-validate (shacl-result-graph turtle)) :results))

(defun results-with-component (results name)
  "The results in RESULTS whose component is sh:<NAME>ConstraintComponent."
  (remove-if-not (lambda (r) (equal (getf r :source-constraint-component)
                                    (sh (concatenate 'string name "ConstraintComponent"))))
                 results))

(test shacl-result-source-constraint-component
  "Every result names its constraint component"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:nodeKind sh:BlankNode ;
  sh:property [ sh:path ex:p ; sh:minCount 2 ; sh:datatype xsd:integer ;
                sh:pattern \"^x\" ; sh:class ex:C ] .
ex:a ex:p \"y\" .")))
    (is (= 5 (length results)))
    (is (every (lambda (r) (getf r :source-constraint-component)) results))
    (dolist (name '("NodeKind" "MinCount" "Datatype" "Pattern" "Class"))
      (is (= 1 (length (results-with-component results name))) "~A" name))
    ;; The keys of earlier versions are still there
    (dolist (r results)
      (dolist (k '(:focus-node :result-path :source-shape :result-message :value :result-severity))
        (is (member k r))))))

(test shacl-result-source-shape-is-property-shape
  "A property shape's results have the property shape as :source-shape,
also for a property shape nested in a property shape"
  (let* ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:P .
ex:P sh:path ex:p ; sh:minCount 2 ; sh:property ex:Q .
ex:Q sh:path ex:q ; sh:minCount 1 .
ex:a ex:p ex:b ."))
         (min-p (find (ex "a") results :key (lambda (r) (getf r :focus-node)) :test #'equal))
         (min-q (find (ex "b") results :key (lambda (r) (getf r :focus-node)) :test #'equal)))
    (is (= 2 (length results)))
    (is (equal (ex "P") (getf min-p :source-shape)))
    (is (equal (ex "Q") (getf min-q :source-shape)))
    (is (equal (ex "q") (getf min-q :result-path)))))

(test shacl-result-node-level-value
  "Node-level value constraints report the focus node as :value; hasValue
reports none"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:class ex:C ; sh:hasValue ex:b .")))
    (is (= 2 (length results)))
    (is (equal (ex "a") (getf (first (results-with-component results "Class")) :value)))
    (is (null (getf (first (results-with-component results "HasValue")) :value)))))

(test shacl-result-class-subclass
  "sh:class accepts instances of subclasses (SHACL instance) and rejects literals"
  (let ((results (shacl-results-of "
ex:Sub rdfs:subClassOf ex:C .
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:class ex:C ] .
ex:a ex:p ex:b , \"lit\" .
ex:b a ex:Sub .")))
    (is (= 1 (length results)))
    (is (equal "lit" (ariadne::lit-val (getf (first results) :value))))))

(test shacl-result-severity-and-message
  "sh:severity and sh:message of the shape are used; any result makes the
graph non-conforming"
  (let* ((g (shacl-result-graph "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:minCount 1 ; sh:severity sh:Warning ;
                sh:message \"Test message\"@en ] .
ex:T a sh:NodeShape ; sh:targetNode ex:a ; sh:severity ex:MySeverity ; sh:nodeKind sh:Literal ."))
         (report (shacl-validate g))
         (results (getf report :results))
         (min (first (results-with-component results "MinCount")))
         (nk (first (results-with-component results "NodeKind"))))
    (is-false (getf report :conforms))
    (is (equal (sh "Warning") (getf min :result-severity)))
    (is (equal "Test message" (getf min :result-message)))
    (is (equal "en" (ariadne::rdf-literal-language (first (getf min :result-messages)))))
    (is (equal (ex "MySeverity") (getf nk :result-severity)))
    ;; Without sh:message the generated text stays
    (is (stringp (getf nk :result-message)))
    (is (null (getf nk :result-messages)))
    ;; The report graph keeps the language tag
    (let* ((rg (shacl-report-graph g report))
           (msgs (mapcar #'triple-object (get-triples rg :predicate (sh "resultMessage")))))
      (is (find-if (lambda (m) (and (ariadne::rdf-literal-p m)
                                    (equal "en" (ariadne::rdf-literal-language m))))
                   msgs)))))

(test shacl-result-unique-lang-count
  "sh:uniqueLang gives one result per duplicated language, without :value"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:uniqueLang true ] .
ex:a ex:p \"a\"@en , \"b\"@en , \"c\"@en , \"d\"@de , \"e\"@de , \"f\"@fr .")))
    (is (= 2 (length results)))
    (is (every (lambda (r) (null (getf r :value))) results))))

(test shacl-result-closed
  "sh:closed gives one result per triple with a predicate that is not
allowed, with the predicate as path and the object as value; rdf:type is
not allowed implicitly"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:closed true ;
  sh:property [ sh:path ex:p ] .
ex:a ex:p 1 ; ex:q 2 ; a ex:C .")))
    (is (= 2 (length results)))
    (is (equal (list (ex "q") (rdf "type"))
               (sort (mapcar (lambda (r) (getf r :result-path)) results) #'string<)))
    (is (member (ex "C") results :key (lambda (r) (getf r :value)) :test #'equal))))

(test shacl-result-equals
  "sh:equals gives one result per value missing on either side"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:equals ex:q ] .
ex:a ex:p 1 , 2 ; ex:q 2 , 3 .")))
    (is (= 2 (length results)))
    (is (equal '(1 3) (sort (mapcar (lambda (r) (ariadne::lit-val (getf r :value))) results) #'<)))))

(test shacl-result-ill-formed-datatype
  "An ill-formed or out-of-range literal does not match its datatype"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:datatype xsd:byte ] .
ex:a ex:p \"300\"^^xsd:byte , \"c\"^^xsd:byte , \"12\"^^xsd:byte .")))
    (is (= 2 (length results)))
    (is (equal '("300" "c") (sort (mapcar (lambda (r) (ariadne::lit-val (getf r :value))) results)
                                  #'string<)))))

(test shacl-result-incomparable-range
  "sh:minInclusive rejects values that can't be compared: an IRI, and a
dateTime without timezone that is within 14 hours of one with a timezone"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:minInclusive \"2002-10-10T12:00:00\"^^xsd:dateTime ;
  sh:targetNode ex:S , \"2002-10-10T12:00:00-05:00\"^^xsd:dateTime ,
                \"2002-10-11T12:00:00\"^^xsd:dateTime .")))
    (is (= 2 (length results)))
    (is (member (ex "S") results :key (lambda (r) (getf r :value)) :test #'equal))))

(test shacl-result-value-nodes-are-a-set
  "A value reached twice through a path is one value node"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ( ex:p ex:q ) ; sh:maxCount 1 ; sh:nodeKind sh:IRI ] .
ex:a ex:p [ ex:q \"v\" ] , [ ex:q \"v\" ] .")))
    (is (= 1 (length results)))
    (is (= 1 (length (results-with-component results "NodeKind"))))))

(test shacl-result-property-shape-with-target
  "A property shape with its own target checks the values of its path, not
the focus node itself"
  (let ((results (shacl-results-of "
ex:P a sh:PropertyShape ; sh:targetNode ex:a ; sh:path ex:p ; sh:nodeKind sh:Literal .
ex:a ex:p 1 .")))
    (is (null results))))

(test shacl-report-graph-path-triples-only
  "The report copies only the triples that form the path: a list node that
also has sh:inversePath is copied as the list"
  (let* ((g (shacl-result-graph "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:P .
ex:P sh:path _:path ; sh:minCount 1 .
_:path rdf:first ex:p ; rdf:rest rdf:nil ; sh:inversePath ex:q ."))
         (rg (shacl-report-graph g (shacl-validate g)))
         (path (report-value rg (first (report-results rg)) (sh "resultPath"))))
    (is (ariadne::blank-node-p path))
    (is (equal (ex "p") (report-value rg path (rdf "first"))))
    (is (null (get-triples rg :subject path :predicate (sh "inversePath"))))
    (is (= 2 (length (get-triples rg :subject path))))))

;;; ==========================================================================
;;; Shapes without sh:path inside sh:or / sh:not / sh:node use the same
;;; checks as a top-level node shape
;;; ==========================================================================

(test shacl-nested-shape-pattern-rejects-blank-node
  "sh:pattern in a sh:or member rejects a blank node instead of matching
its label"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:or ( [ sh:pattern \"b\" ] ) ] .
ex:a ex:p _:b1 , \"abc\" .")))
    (is (= 1 (length results)))
    (is (= 1 (length (results-with-component results "Or"))))
    (is (ariadne::blank-node-p (getf (first results) :value)))))

(test shacl-nested-shape-pattern-flags
  "sh:flags applies to sh:pattern in a sh:node shape"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:node [ sh:pattern \"^abc$\" ; sh:flags \"i\" ] ] .
ex:a ex:p \"ABC\" .")))
    (is (null results))))

(test shacl-nested-shape-every-class
  "Every sh:class value of a sh:not member is checked: a node that is an
instance of only one of the classes does not conform to the member"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:not [ sh:class ex:C1 , ex:C2 ] ] .
ex:a ex:p ex:v , ex:w , ex:x .
ex:v a ex:C1 . ex:w a ex:C2 . ex:x a ex:C1 , ex:C2 .")))
    (is (= 1 (length results)))
    (is (equal (ex "x") (getf (first results) :value)))))

(test shacl-nested-shape-length-language-equals
  "sh:minLength, sh:languageIn and sh:equals apply in a sh:node shape"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:node [ sh:minLength 3 ] ] ;
  sh:property [ sh:path ex:l ; sh:node [ sh:languageIn ( \"en\" ) ] ] ;
  sh:property [ sh:path ex:e ; sh:node [ sh:equals ex:same ] ] .
ex:a ex:p \"ab\" , \"abc\" ; ex:l \"x\"@en , \"y\"@de ; ex:e ex:b , ex:c .
ex:b ex:same ex:b . ex:c ex:same ex:d .")))
    (is (= 3 (length results)))
    (is (every (lambda (r) (equal (sh "NodeConstraintComponent")
                                  (getf r :source-constraint-component)))
               results))
    (is (equal '("ab" "y")
               (sort (mapcar (lambda (r) (ariadne::lit-val (getf r :value)))
                             (remove (ex "c") results :key (lambda (r) (getf r :value))
                                                      :test #'equal))
                     #'string<)))
    (is (member (ex "c") results :key (lambda (r) (getf r :value)) :test #'equal))))

(test shacl-nested-shape-deactivated
  "Every value conforms to a deactivated shape reached through sh:node or
a logical member (SHACL 2.1.6), and a deactivated sh:property inside such
a shape is skipped, as it is on a top-level shape"
  ;; property-level sh:node to a deactivated shape
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:node ex:N ] .
ex:N sh:deactivated true ; sh:datatype xsd:integer .
ex:a ex:p \"x\" .")))
  ;; node-level sh:node to a deactivated shape
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:node ex:N .
ex:N sh:deactivated true ; sh:class ex:C .")))
  ;; deactivated sh:property inside a sh:node shape
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:node ex:N ] .
ex:N sh:property [ sh:path ex:q ; sh:minCount 1 ; sh:deactivated true ] .
ex:a ex:p ex:b .")))
  ;; deactivated sh:or member with sh:path
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:or ( [ sh:path ex:q ; sh:minCount 1 ; sh:deactivated true ] ) ."))))

(test shacl-not-deactivated-member
  "Every value conforms to a deactivated sh:not member, so sh:not gives a
result for each value"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:not [ sh:class ex:C ; sh:deactivated true ] ] .
ex:a ex:p ex:v , ex:w .")))
    (is (= 2 (length results)))
    (is (= 2 (length (results-with-component results "Not"))))))

(test shacl-xone-deactivated-member
  "Every value conforms to a deactivated sh:xone member (SHACL 2.1.6), so a
value that also conforms to another member gives a result (N = 2) and a
value that conforms to no other member gives none (N = 1)"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ;
    sh:xone ( [ sh:class ex:C ; sh:deactivated true ] [ sh:nodeKind sh:IRI ] ) ] .
ex:a ex:p ex:v , \"x\" .")))
    (is (= 1 (length results)))
    (is (= 1 (length (results-with-component results "Xone"))))
    (is (equal (ex "v") (getf (first results) :value)))))

(test shacl-qualified-max-count-deactivated-shape
  "Every value conforms to a deactivated sh:qualifiedValueShape (SHACL
2.1.6), so every value counts toward sh:qualifiedMaxCount"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:qualifiedMaxCount 1 ;
    sh:qualifiedValueShape [ sh:class ex:C ; sh:deactivated true ] ] .
ex:a ex:p ex:v , ex:w .")))
    (is (= 1 (length results)))
    (is (= 1 (length (results-with-component results "QualifiedMaxCount"))))))

(test shacl-qualified-disjoint-deactivated-sibling
  "Under sh:qualifiedValueShapesDisjoint, every value conforms to a
deactivated sibling shape (SHACL 2.1.6, 4.7.3), so no value counts toward
sh:qualifiedMinCount"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property ex:PS1 , ex:PS2 .
ex:PS1 sh:path ex:p ; sh:qualifiedMinCount 1 ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:nodeKind sh:IRI ] .
ex:PS2 sh:path ex:p ; sh:qualifiedMaxCount 5 ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:class ex:C ; sh:deactivated true ] .
ex:a ex:p ex:v .")))
    (is (= 1 (length results)))
    (is (= 1 (length (results-with-component results "QualifiedMinCount"))))
    (is (equal (ex "PS1") (getf (first results) :source-shape)))))

(test shacl-qualified-disjoint-sibling-other-path
  "The sibling shapes of sh:qualifiedValueShapesDisjoint are the
sh:property/sh:qualifiedValueShape values of the parent whatever their
sh:path (SHACL 4.7.3): ex:v conforms to the sibling of ex:PS2 and does
not count for ex:PS1"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property ex:PS1 , ex:PS2 .
ex:PS1 sh:path ex:p ; sh:qualifiedMinCount 1 ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:class ex:C ] .
ex:PS2 sh:path ex:q ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:class ex:D ] .
ex:a ex:p ex:v .
ex:v a ex:C , ex:D .")))
    (is (= 1 (length results)))
    (is (= 1 (length (results-with-component results "QualifiedMinCount"))))
    (is (equal (ex "PS1") (getf (first results) :source-shape)))))

(test shacl-qualified-disjoint-sibling-other-parent
  "Every shape that has the property shape as an sh:property value
contributes sibling shapes (SHACL 4.7.3), also a parent that does not
target the focus node: ex:PS1 is reached only through ex:S1, and its
sibling under ex:S2 still excludes ex:v"
  (let ((results (shacl-results-of "
ex:S1 a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:PS1 .
ex:S2 a sh:NodeShape ; sh:property ex:PS1 , ex:PS2 .
ex:PS1 sh:path ex:p ; sh:qualifiedMinCount 1 ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:class ex:C ] .
ex:PS2 sh:path ex:p ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:class ex:D ] .
ex:a ex:p ex:v .
ex:v a ex:C , ex:D .")))
    (is (= 1 (length results)))
    (is (= 1 (length (results-with-component results "QualifiedMinCount"))))
    (is (equal (ex "PS1") (getf (first results) :source-shape)))))

(test shacl-qualified-disjoint-shared-qualified-value-shape
  "A qualified value shape is not its own sibling (SHACL 4.7.3 removes
the sh:qualifiedValueShape of the shape itself), also when another
property shape of the parent reuses the same node: ex:v still counts"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property ex:PS1 , ex:PS2 .
ex:PS1 sh:path ex:p ; sh:qualifiedMinCount 1 ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape ex:Q .
ex:PS2 sh:path ex:p ; sh:qualifiedMaxCount 5 ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape ex:Q .
ex:Q sh:class ex:C .
ex:a ex:p ex:v .
ex:v a ex:C .")))
    (is (null results))))

(test shacl-qualified-disjoint-sibling-not-matched
  "Values that conform to no sibling shape all count: with siblings under
another path and another parent, ex:v and ex:w both conform to
[ sh:class ex:C ], which exceeds sh:qualifiedMaxCount 1"
  (let ((results (shacl-results-of "
ex:S1 a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:PS1 , ex:PS2 .
ex:S2 a sh:NodeShape ; sh:property ex:PS1 , ex:PS3 .
ex:PS1 sh:path ex:p ; sh:qualifiedMaxCount 1 ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:class ex:C ] .
ex:PS2 sh:path ex:q ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:class ex:D ] .
ex:PS3 sh:path ex:p ; sh:qualifiedValueShapesDisjoint true ;
  sh:qualifiedValueShape [ sh:class ex:E ] .
ex:a ex:p ex:v , ex:w .
ex:v a ex:C .
ex:w a ex:C .")))
    (is (= 1 (length results)))
    (is (= 1 (length (results-with-component results "QualifiedMaxCount"))))
    (is (equal (ex "PS1") (getf (first results) :source-shape)))))

;;; ==========================================================================
;;; sh:datatype and sh:pattern on values added as bare Lisp values
;;; ==========================================================================

(defun shacl-datatype-results (datatype &rest values)
  "The results of sh:datatype DATATYPE on the ex:p values VALUES of ex:a,
added with ADD-TRIPLE as they are."
  (let ((g (shacl-result-graph (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:datatype <~A> ] ."
                                       datatype))))
    (dolist (v values) (add-triple g (ex "a") (ex "p") v))
    (getf (shacl-validate g) :results)))

(test shacl-datatype-bare-lisp-string
  "A bare Lisp string is an xsd:string literal only without an IRI scheme;
text that starts with a word and a colon must be an rdf-literal"
  (is (null (shacl-datatype-results (xsd "string") "plain text")))
  (is (null (shacl-datatype-results (xsd "string")
                                    (intern-literal "Note: call back" +xsd-string+))))
  (let ((results (shacl-datatype-results (xsd "string") "Note: call back")))
    (is (= 1 (length results)))
    (is (equal "Note: call back" (getf (first results) :value)))))

(test shacl-datatype-bare-lisp-number
  "A bare Lisp integer matches xsd:integer only, the datatype SPARQL
DATATYPE gives it, not xsd:decimal, xsd:float, xsd:double, the derived
integer types or xsd:string"
  (is (null (shacl-datatype-results (xsd "integer") 5)))
  (dolist (dt '("decimal" "float" "double" "nonNegativeInteger" "int" "long" "string"))
    (is (= 1 (length (shacl-datatype-results (xsd dt) 5))) "~A" dt))
  (is (null (shacl-datatype-results (xsd "nonNegativeInteger")
                                    (intern-literal "5" (xsd "nonNegativeInteger"))))))

(test shacl-pattern-on-decimal-printed-form
  "sh:pattern checks a decimal in its printed form, which is its lexical
form when it has at most about seven significant digits"
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:pattern \"^19.99$\" ] .
ex:a ex:p 19.99 ."))))

;;; ==========================================================================
;;; Literals written in a non-canonical lexical form
;;; ==========================================================================

(test shacl-ill-formed-boolean-fails-datatype
  "\"none\"^^xsd:boolean is ill-typed: it fails sh:datatype xsd:boolean and
is the result's value; \"1\"^^xsd:boolean is well-formed"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:datatype xsd:boolean ] .
ex:a ex:p \"none\"^^xsd:boolean , \"1\"^^xsd:boolean , false .")))
    (is (= 1 (length results)))
    (is (equal "none" (ariadne::lit-val (getf (first results) :value))))))

(test shacl-boolean-parameter-needs-true
  "A boolean shape parameter is on only for true itself: sh:uniqueLang
\"1\"^^xsd:boolean is not true (W3C uniqueLang-002), sh:uniqueLang true is"
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:uniqueLang \"1\"^^xsd:boolean ] .
ex:a ex:p \"x\"@en , \"y\"@en .")))
  (is (= 1 (length (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:uniqueLang \"true\"^^xsd:boolean ] .
ex:a ex:p \"x\"@en , \"y\"@en ."))))
  (is (= 1 (length (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:deactivated \"1\"^^xsd:boolean ;
  sh:property [ sh:path ex:p ; sh:minCount 1 ] ."))))
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:deactivated true ;
  sh:property [ sh:path ex:p ; sh:minCount 1 ] ."))))

(test shacl-pattern-on-lexical-form
  "sh:pattern and sh:maxLength see the lexical form a literal was written with"
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:pattern \"^0[0-9]$\" ] .
ex:a ex:p \"07\"^^xsd:integer .")))
  (is (= 1 (length (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:maxLength 1 ] .
ex:a ex:p \"07\"^^xsd:integer .")))))

;;; ==========================================================================
;;; Nested complex paths and recursive shapes
;;; ==========================================================================

(test shacl-nested-complex-paths
  "sh:inversePath, sh:zeroOrMorePath, sh:oneOrMorePath and sh:zeroOrOnePath
of a path that is not a single IRI follow that path"
  (flet ((values-of (path focus)
           (sort (mapcar (lambda (r) (getf r :value))
                         (shacl-results-of (format nil "
ex:S a sh:NodeShape ; sh:targetNode ~A ;
  sh:property [ sh:path ~A ; sh:nodeKind sh:Literal ] .
ex:a ex:p ex:b . ex:b ex:q ex:c . ex:c ex:p ex:d . ex:d ex:q ex:e ." focus path)))
                 #'string<)))
    ;; ex:a reaches ex:c through ex:p / ex:q
    (is (equal (list (ex "a")) (values-of "[ sh:inversePath ( ex:p ex:q ) ]" "ex:c")))
    (is (equal (list (ex "a") (ex "c") (ex "e"))
               (values-of "[ sh:zeroOrMorePath ( ex:p ex:q ) ]" "ex:a")))
    (is (equal (list (ex "c") (ex "e"))
               (values-of "[ sh:oneOrMorePath ( ex:p ex:q ) ]" "ex:a")))
    (is (equal (list (ex "a") (ex "c"))
               (values-of "[ sh:oneOrMorePath [ sh:inversePath ( ex:p ex:q ) ] ]" "ex:e")))
    (is (equal (list (ex "a") (ex "b"))
               (values-of "[ sh:zeroOrOnePath [ sh:alternativePath ( ex:p ex:r ) ] ]" "ex:a")))))

(test shacl-recursive-shapes-terminate
  "A shape reached again for the same focus node while it is being
validated (a sh:node cycle, or sh:property through cyclic data) conforms
there, so validation ends; results outside the cycle are kept"
  (is (null (shacl-results-of "
ex:A a sh:NodeShape ; sh:targetNode ex:x ; sh:node ex:A .")))
  (is (null (shacl-results-of "
ex:P a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:knows ; sh:node ex:P ] .
ex:a ex:knows ex:b . ex:b ex:knows ex:a .")))
  (is (null (shacl-results-of "
ex:P a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:PS .
ex:PS sh:path ex:knows ; sh:property ex:PS .
ex:a ex:knows ex:b . ex:b ex:knows ex:a .")))
  (let ((results (shacl-results-of "
ex:P a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:knows ; sh:node ex:P ] ;
  sh:property [ sh:path ex:name ; sh:minCount 1 ] .
ex:a ex:knows ex:b ; ex:name \"a\" . ex:b ex:knows ex:a .")))
    ;; ex:b has no ex:name, so it does not conform to ex:P
    (is (= 1 (length results)))
    (is (equal (sh "NodeConstraintComponent") (getf (first results) :source-constraint-component)))
    (is (equal (ex "b") (getf (first results) :value)))))

;;; ==========================================================================
;;; Several values for a parameter that takes one
;;; ==========================================================================

(defun shacl-component-count (turtle component)
  "The number of results of validating TURTLE whose component is
sh:<COMPONENT>ConstraintComponent."
  (length (results-with-component (shacl-results-of turtle) component)))

(test shacl-property-parameter-values-each-checked
  "A property shape with two values for a parameter that takes one checks
each value as its own constraint; in each case below, each value gives one
result on its own, so checking only one of them gives one result, not two"
  (dolist (case
           '(("Datatype" 2 "sh:datatype xsd:string ; sh:datatype xsd:integer" "ex:p \"x\" , 5")
             ("MinCount" 2 "sh:minCount 3 ; sh:minCount 4" "ex:p 1 , 2")
             ("MaxCount" 2 "sh:maxCount 0 ; sh:maxCount 1" "ex:p 1 , 2")
             ("NodeKind" 2 "sh:nodeKind sh:IRI ; sh:nodeKind sh:Literal" "ex:p ex:v , \"x\"")
             ("In" 2 "sh:in ( ex:a ex:b ) ; sh:in ( ex:b ex:c )" "ex:p ex:a , ex:b , ex:c")
             ("HasValue" 2 "sh:hasValue ex:a ; sh:hasValue ex:b" "ex:p ex:c")
             ("MinInclusive" 2 "sh:minInclusive 5 ; sh:minInclusive 10" "ex:p 3")
             ("MaxInclusive" 2 "sh:maxInclusive 1 ; sh:maxInclusive 2" "ex:p 3")
             ("MinExclusive" 2 "sh:minExclusive 3 ; sh:minExclusive 10" "ex:p 3")
             ("MaxExclusive" 2 "sh:maxExclusive 1 ; sh:maxExclusive 3" "ex:p 3")
             ("MinLength" 2 "sh:minLength 3 ; sh:minLength 4" "ex:p \"ab\"")
             ("MaxLength" 2 "sh:maxLength 0 ; sh:maxLength 1" "ex:p \"ab\"")
             ("Not" 2 "sh:not [ sh:datatype xsd:integer ] ; sh:not [ sh:datatype xsd:string ]"
              "ex:p 5 , \"x\"")
             ("And" 2 "sh:and ( [ sh:datatype xsd:integer ] ) ; sh:and ( [ sh:datatype xsd:string ] )"
              "ex:p 5 , \"x\"")
             ("Or" 2 "sh:or ( [ sh:datatype xsd:integer ] ) ; sh:or ( [ sh:datatype xsd:string ] )"
              "ex:p 5 , \"x\"")
             ("Xone" 2 "sh:xone ( [ sh:datatype xsd:integer ] ) ; sh:xone ( [ sh:datatype xsd:string ] )"
              "ex:p 5 , \"x\"")
             ("Node" 2 "sh:node ex:N1 ; sh:node ex:N2"
              "ex:p ex:v1 , ex:v2 . ex:v1 a ex:C1 . ex:v2 a ex:C2 .
ex:N1 a sh:NodeShape ; sh:class ex:C1 . ex:N2 a sh:NodeShape ; sh:class ex:C2")
             ("LanguageIn" 2 "sh:languageIn ( \"en\" ) ; sh:languageIn ( \"de\" )"
              "ex:p \"x\"@en , \"y\"@de")
             ("Equals" 4 "sh:equals ex:q ; sh:equals ex:r" "ex:p ex:v ; ex:q ex:w1 ; ex:r ex:w2")
             ("Disjoint" 2 "sh:disjoint ex:q ; sh:disjoint ex:r" "ex:p ex:v ; ex:q ex:v ; ex:r ex:v")
             ("LessThan" 2 "sh:lessThan ex:q ; sh:lessThan ex:r" "ex:p 5 ; ex:q 3 ; ex:r 4")
             ("LessThanOrEquals" 2 "sh:lessThanOrEquals ex:q ; sh:lessThanOrEquals ex:r"
              "ex:p 5 ; ex:q 3 ; ex:r 4")))
    (destructuring-bind (component expected constraints data) case
      (is (= expected
             (shacl-component-count
              (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; ~A ] .
ex:a ~A ." constraints data)
              component))
          "~A: ~A" component constraints)))
  ;; sh:uniqueLang false and true: the true one applies
  (is (= 1 (shacl-component-count "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:uniqueLang false ; sh:uniqueLang true ] .
ex:a ex:p \"x\"@en , \"y\"@en ." "UniqueLang"))))

(test shacl-pattern-values-each-checked-with-flags
  "Each sh:pattern value is checked, each with the shape's sh:flags"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:pattern \"^a\" ; sh:pattern \"b$\" ; sh:flags \"i\" ] .
ex:a ex:p \"Ax\" , \"xB\" , \"AB\" .")))
    ;; \"Ax\" fails b$, \"xB\" fails ^a, \"AB\" matches both without case
    (is (= 2 (length results)))
    (is (equal '("Ax" "xB")
               (sort (mapcar (lambda (r) (ariadne::lit-val (getf r :value))) results) #'string<))))
  (is (= 2 (shacl-component-count "
ex:S a sh:NodeShape ; sh:targetNode \"x\" ; sh:pattern \"^a\" ; sh:pattern \"b$\" ." "Pattern"))))

(test shacl-node-parameter-values-each-checked
  "A node shape with two values for a parameter that takes one checks each
value as its own constraint"
  (dolist (case
           '(("Datatype" 2 "ex:a" "sh:datatype xsd:string ; sh:datatype xsd:integer")
             ("NodeKind" 2 "ex:a" "sh:nodeKind sh:Literal ; sh:nodeKind sh:BlankNode")
             ("In" 2 "ex:a" "sh:in ( ex:b ) ; sh:in ( ex:c )")
             ("HasValue" 2 "ex:a" "sh:hasValue ex:b ; sh:hasValue ex:c")
             ("MinInclusive" 2 "3" "sh:minInclusive 5 ; sh:minInclusive 10")
             ("MaxExclusive" 2 "3" "sh:maxExclusive 1 ; sh:maxExclusive 3")
             ("MinLength" 2 "\"ab\"" "sh:minLength 5 ; sh:minLength 6")
             ("MaxLength" 2 "\"ab\"" "sh:maxLength 0 ; sh:maxLength 1")
             ("Not" 2 "ex:a" "sh:not [ sh:nodeKind sh:IRI ] ; sh:not [ sh:nodeKind sh:BlankNodeOrIRI ]")
             ("Or" 2 "ex:a" "sh:or ( [ sh:nodeKind sh:BlankNode ] ) ; sh:or ( [ sh:nodeKind sh:Literal ] )")
             ("LanguageIn" 2 "\"x\"" "sh:languageIn ( \"en\" ) ; sh:languageIn ( \"de\" )")
             ("Equals" 2 "ex:a" "sh:equals ex:q ; sh:equals ex:r")))
    (destructuring-bind (component expected focus constraints) case
      (is (= expected
             (shacl-component-count
              (format nil "
ex:S a sh:NodeShape ; sh:targetNode ~A ; ~A ." focus constraints)
              component))
          "~A: ~A" component constraints)))
  (is (= 2 (shacl-component-count "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:disjoint ex:q ; sh:disjoint ex:r .
ex:a ex:q ex:a ; ex:r ex:a ." "Disjoint"))))

(test shacl-less-than-gives-one-result-per-pair
  "sh:lessThan gives a result for each pair of a value node and a value of
the other property that fail (SHACL 4.5.3), so one value node can have two
results with the same sh:value"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:lessThan ex:q ] .
ex:a ex:p 5 ; ex:q 3 , 4 , 6 .")))
    (is (= 2 (length results)))
    (is (every (lambda (r) (eql 5 (ariadne::lit-val (getf r :value)))) results))))

;;; ==========================================================================
;;; Bare Lisp numbers: string form and datatype
;;; ==========================================================================

(defun bare-value-graph (value shape-turtle)
  "A graph with SHAPE-TURTLE (which names its property shape ex:PS, path
ex:p, focus node ex:a) and VALUE added as the ex:p value of ex:a with
ADD-TRIPLE, as it is."
  (let ((g (shacl-result-graph shape-turtle)))
    (add-triple g (ex "a") (ex "p") value)
    g))

(defun sparql-str-of (g)
  "STR of the ex:p value of ex:a in G, as a Lisp string."
  (ariadne::lit-val
   (first (first (sparql g "SELECT (STR(?o) AS ?s) WHERE { <http://example.org/a> <http://example.org/p> ?o }")))))

(test shacl-string-of-bare-numbers
  "sh:pattern, sh:minLength and sh:maxLength see a bare Lisp number as the
string SPARQL STR gives, which is its lexical form in the exports and
after re-import"
  (dolist (case '((1.0e20 "100000000000000000000.0") (1.5 "1.5") (2.5d0 "2.5")
                  (1.0d40 "1.0e40") (7/2 "3.5") (1/3 "0.33333333333333333333") (42 "42")))
    (destructuring-bind (value expected) case
      (let* ((shape "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:PS . ex:PS sh:path ex:p .")
             (g (bare-value-graph value shape)))
        (is (equal expected (sparql-str-of g)) "STR of ~S" value)
        ;; The same string after export and re-import
        (let ((g2 (make-graph :name "bare-reimport")))
          (import-ntriples g2 (export-ntriples g))
          (is (equal expected (sparql-str-of g2)) "STR of ~S after re-import" value))
        (add-triple g (ex "PS") (sh "pattern")
                    (intern-literal (format nil "^~A$" (cl-ppcre:quote-meta-chars expected))
                                    +xsd-string+))
        (add-triple g (ex "PS") (sh "minLength") (length expected))
        (add-triple g (ex "PS") (sh "maxLength") (length expected))
        (is (null (getf (shacl-validate g) :results)) "sh:pattern / length of ~S" value)))))

(test shacl-datatype-of-bare-values
  "sh:datatype matches a bare Lisp value exactly against the datatype
SPARQL DATATYPE gives it, the datatype it has after export and re-import"
  (let ((datatypes (mapcar #'xsd '("integer" "decimal" "float" "double" "boolean"
                                   "positiveInteger" "string"))))
    (dolist (case '((5 "integer") (1.5 "decimal") (2.5d0 "double") (7/2 "decimal")
                    (t "boolean") (nil "boolean")))
      (destructuring-bind (value matching) case
        (let ((g (bare-value-graph value "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property ex:PS . ex:PS sh:path ex:p .")))
          (is (equal (xsd matching)
                     (first (first (sparql g "SELECT (DATATYPE(?o) AS ?d) WHERE { <http://example.org/a> <http://example.org/p> ?o }"))))
              "DATATYPE of ~S" value)
          (dolist (dt datatypes)
            (is (eq (equal dt (xsd matching))
                    (null (shacl-datatype-results dt value)))
                "~S against ~A" value dt)))))))

;;; ==========================================================================
;;; A value node that is the boolean false
;;; ==========================================================================

(defun false-value-p (v)
  "Is V the xsd:boolean literal false, the :value of a result for a
value node that is a bare NIL?"
  (and v (ariadne::rdf-literal-p v) (null (ariadne::lit-val v))
       (equal (xsd "boolean") (ariadne::rdf-literal-datatype v))))

(test shacl-false-value-node-has-value
  "A result whose value node is the boolean false (a bare NIL) has the
xsd:boolean literal false as :value, and the report graph has sh:value
false"
  (let* ((g (shacl-result-graph "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:in ( true ) ; sh:datatype xsd:string ; sh:hasValue true ] .
ex:N a sh:NodeShape ; sh:targetNode false ; sh:datatype xsd:string .
ex:a ex:p false ."))
         (report (shacl-validate g))
         (results (getf report :results)))
    (is (= 4 (length results)))
    (dolist (component '("In" "Datatype"))
      (is (every (lambda (r) (false-value-p (getf r :value)))
                 (results-with-component results component))
          "~A" component))
    ;; sh:hasValue gives no sh:value
    (is (null (getf (first (results-with-component results "HasValue")) :value)))
    ;; Node level: the focus node false is the value
    (let ((node-result (find (ex "N") results :key (lambda (r) (getf r :source-shape)) :test #'equal)))
      (is (false-value-p (getf node-result :value))))
    (let* ((rg (shacl-report-graph g report))
           (values (remove nil (mapcar (lambda (n) (first (get-triples rg :subject n :predicate (sh "value"))))
                                       (report-results rg)))))
      (is (= 3 (length values)))
      (is (every (lambda (tr) (null (ariadne::lit-val (triple-object tr)))) values))
      (is (search "sh:value \"false\"^^xsd:boolean" (export-turtle rg))))))

(test shacl-sparql-false-value-has-value
  "A SPARQL-based result whose ?value is false (SPARQL gives it as the
literal false), and an ASK validator's result for the value node false,
have the xsd:boolean literal false as :value"
  (let ((results (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:sparql [ sh:select \"SELECT $this ?value WHERE { $this <http://example.org/p> ?value }\" ] .
ex:a ex:p false .")))
    (is (= 1 (length results)))
    (is (false-value-p (getf (first results) :value))))
  (let ((results (shacl-results-of "
ex:TrueComponent a sh:ConstraintComponent ; sh:parameter [ sh:path ex:mustBeTrue ] ;
  sh:propertyValidator [ a sh:SPARQLAskValidator ; sh:ask \"ASK { FILTER ($value = true) }\" ] .
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; ex:mustBeTrue true ] .
ex:a ex:p false .")))
    (is (= 1 (length results)))
    (is (false-value-p (getf (first results) :value)))))

(test shacl-range-constraints-compare-decimals-exactly
  "sh:minInclusive, sh:maxInclusive, sh:minExclusive, sh:maxExclusive and
sh:lessThan compare decimals by the exact value of their lexical form
(0.1234567891 and 0.1234567890 are the same single float), and doubles
with double precision"
  (flet ((n (constraint value)
           (length (shacl-results-of (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; ~A ] .
ex:a ex:p ~A ; ex:q 0.1234567891 ." constraint value)))))
    (is (= 1 (n "sh:minInclusive 0.1234567891" "0.1234567890")))
    (is (= 0 (n "sh:minInclusive 0.1234567891" "0.1234567891")))
    (is (= 1 (n "sh:maxInclusive 0.1234567890" "0.1234567891")))
    (is (= 1 (n "sh:minExclusive 0.1234567891" "0.1234567891")))
    (is (= 0 (n "sh:minExclusive 0.1234567890" "0.1234567891")))
    (is (= 1 (n "sh:maxExclusive 0.1234567891" "0.1234567891")))
    (is (= 0 (n "sh:maxExclusive 0.1234567892" "0.1234567891")))
    (is (= 1 (n "sh:lessThan ex:q" "0.1234567891")))
    (is (= 0 (n "sh:lessThan ex:q" "0.1234567890")))
    (is (= 1 (n "sh:minInclusive \"1.23456789013e0\"^^xsd:double" "\"1.23456789012e0\"^^xsd:double")))
    (is (= 0 (n "sh:maxInclusive \"1.23456789013e0\"^^xsd:double" "\"1.23456789012e0\"^^xsd:double")))))

(test shacl-pattern-flags-as-in-sparql-regex
  "sh:flags compiles sh:pattern as SPARQL REGEX compiles its flags (SHACL
4.4.3): s lets . match a newline, m lets ^ and $ match at line ends, x
ignores whitespace in the pattern, q matches the pattern as plain text,
i ignores case; the same pattern without the flag gives the other
outcome. A flag character other than s, m, i, x, q signals an error, as
in SPARQL REGEX"
  (flet ((n (pattern flags value)
           ;; VALUE is written into Turtle as it is, so \\n is a newline
           (length (shacl-results-of (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:pattern ~S ~@[; sh:flags ~S~] ] .
ex:a ex:p \"~A\" ." pattern flags value)))))
    (dolist (case '(("^a.b$" "s" "a\\nb" 0 1)
                    ("^b$" "m" "a\\nb" 0 1)
                    ("^a b$" "x" "ab" 0 1)
                    ("a.b" "q" "axb" 1 0)
                    ("a.b" "q" "xa.by" 0 0)
                    ("^AB$" "i" "ab" 0 1)
                    ("A.B" "iq" "xa.by" 0 1)
                    ("A.B" "iq" "xaxby" 1 1)
                    ("^a.B$" "si" "A\\nb" 0 1)))
      (destructuring-bind (pattern flags value with without) case
        (is (= with (n pattern flags value)) "~S with flags ~S on ~S" pattern flags value)
        (is (= without (n pattern nil value)) "~S without flags on ~S" pattern value))))
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode \"a\\nb\" ; sh:pattern \"^a.b$\" ; sh:flags \"s\" ."))
      "node shape with sh:flags s")
  (signals error (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ;
  sh:property [ sh:path ex:p ; sh:pattern \"a\" ; sh:flags \"u\" ] .
ex:a ex:p \"a\" .")))

(test shacl-empty-list-logical-constraints
  "sh:or () and sh:xone () give a result for every value node: it conforms
to none of the members of an empty list, and sh:xone needs exactly one
(SHACL 4.6.3, 4.6.4); sh:and () gives none (SHACL 4.6.2); sh:in () and
sh:languageIn () give a result for every value node, the IRI rdf:nil
included. At node level and at property level"
  (flet ((count-of (constraint component)
           (list (length (results-with-component (shacl-results-of (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a , ex:b , rdf:nil ; ~A () ." constraint))
                                                 component))
                 (length (results-with-component (shacl-results-of (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; ~A () ] .
ex:a ex:p 1 , \"x\"@en , rdf:nil ." constraint))
                                                 component)))))
    (is (equal '(3 3) (count-of "sh:or" "Or")))
    (is (equal '(3 3) (count-of "sh:xone" "Xone")))
    (is (equal '(0 0) (count-of "sh:and" "And")))
    (is (equal '(3 3) (count-of "sh:in" "In")))
    (is (equal '(3 3) (count-of "sh:languageIn" "LanguageIn"))))
  (is (null (shacl-results-of "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; sh:or ( [ sh:datatype xsd:integer ] ) ] .
ex:a ex:p 1 ."))
      "a non-empty sh:or is unchanged"))

(test shacl-range-constraints-with-infinities
  "INF, -INF, NaN and out-of-range xsd:double values compare as the float
infinities and NaN in sh:minInclusive ... sh:maxExclusive (SPARQL
comparison); NaN compares false, so it violates every range constraint;
they are well-formed xsd:double literals for sh:datatype"
  (flet ((n (constraint value)
           (length (shacl-results-of (format nil "
ex:S a sh:NodeShape ; sh:targetNode ex:a ; sh:property [ sh:path ex:p ; ~A ] .
ex:a ex:p ~A ." constraint value)))))
    (is (= 0 (n "sh:maxInclusive \"INF\"^^xsd:double" "\"1.0e308\"^^xsd:double")))
    (is (= 0 (n "sh:maxInclusive \"INF\"^^xsd:double" "\"INF\"^^xsd:double")))
    (is (= 1 (n "sh:maxExclusive \"INF\"^^xsd:double" "\"INF\"^^xsd:double")))
    (is (= 0 (n "sh:maxExclusive \"INF\"^^xsd:double" "12")))
    (is (= 0 (n "sh:minInclusive \"-INF\"^^xsd:double" "-5")))
    (is (= 1 (n "sh:minInclusive 0" "\"-INF\"^^xsd:double")))
    (is (= 0 (n "sh:minInclusive 1.0e308" "\"1e400\"^^xsd:double")))
    (is (= 1 (n "sh:maxInclusive 1.0e308" "\"1e400\"^^xsd:double")))
    (is (= 0 (n "sh:minInclusive \"INF\"^^xsd:double" "\"1e400\"^^xsd:double")))
    (is (= 1 (n "sh:minInclusive 0" "\"NaN\"^^xsd:double")))
    (is (= 1 (n "sh:maxInclusive \"INF\"^^xsd:double" "\"NaN\"^^xsd:double")))
    (dolist (v '("\"INF\"" "\"+INF\"" "\"-INF\"" "\"NaN\"" "\"1e400\"" "\"-1e400\""))
      (is (= 0 (n "sh:datatype xsd:double" (concatenate 'string v "^^xsd:double")))
          "~A^^xsd:double is well-formed" v))))
