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
      (is (equal '(:focus-node :result-path :source-shape :result-message :value :result-severity)
                 (loop for k in (first (getf report :results)) by #'cddr collect k)))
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
