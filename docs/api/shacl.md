# SHACL Validation

W3C Shapes Constraint Language validation — `sh:conforms` is correct on 98/98 core and 23/23 SPARQL tests (partial compliance; see [../conformance.md](../conformance.md)).

## `shacl-validate`

```lisp
(shacl-validate graph)
```

Validate graph G against all SHACL shapes defined within it. Shapes and data can coexist in the same graph. Returns a plist with `:conforms` (boolean) and `:results` (list of violation plists).

### Supported Features

**Targets:** `sh:targetClass` (with subclass traversal), `sh:targetNode`, `sh:targetSubjectsOf`, `sh:targetObjectsOf`, implicit target class

**Constraints:** `sh:minCount`, `sh:maxCount`, `sh:datatype`, `sh:class`, `sh:nodeKind`, `sh:pattern`, `sh:in`, `sh:hasValue`, `sh:minInclusive`, `sh:maxInclusive`, `sh:minExclusive`, `sh:maxExclusive`, `sh:minLength`, `sh:maxLength`, `sh:equals`, `sh:disjoint`, `sh:lessThan`, `sh:lessThanOrEquals`, `sh:uniqueLang`, `sh:languageIn`, `sh:closed`, `sh:qualifiedValueShape`, `sh:qualifiedValueShapesDisjoint`, `sh:deactivated`

**Logical:** `sh:not`, `sh:and`, `sh:or`, `sh:xone`

**Shapes:** `sh:NodeShape`, `sh:PropertyShape`, `sh:node` (nested shape reference), nested `sh:property`

**Paths:** `sh:inversePath`, `sh:alternativePath`, `sh:zeroOrMorePath`, `sh:oneOrMorePath`, `sh:zeroOrOnePath`, sequence paths

**Value types:** Numbers, strings, booleans, language-tagged strings, `xsd:dateTime` (via local-time), `xsd:byte`/`short`/`int` range validation

### SPARQL-based Constraints (SHACL-SPARQL)

**`sh:sparql`:** each constraint runs its `sh:select` query once per focus node. Every result row is a violation, with the columns `$this ?path ?value`.

**Custom constraint components:** `sh:ConstraintComponent` with `sh:parameter`, and `sh:validator`, `sh:nodeValidator` or `sh:propertyValidator` using `sh:select` or `sh:ask`.

**Pre-bound variables:** `$this`, `$PATH`, `$shapesGraph` and `$currentShape` are replaced in the query text before it runs. In component validators, so are `$value` and the parameter variables. A node becomes a SPARQL term according to its type, not its spelling:
- A plain string becomes an IRI, `<...>`. For example, `urn:x:y`, `mailto:a@b` and `_:b1` all become IRIs.
- An `rdf-literal` becomes a literal that keeps its datatype, language tag and escaped characters.
- Lisp numbers and booleans become bare SPARQL numbers and `true`/`false`.

`sh:nodeKind` uses the same rule.

**Rejected queries:** `MINUS`, `VALUES`, `SERVICE`, SPARQL Update keywords, and `BIND(... AS $this)` (or `?this`, `$PATH`, `$shapesGraph`, `$currentShape`) signal an error.

**`sh:ask` on `sh:sparql` is not a constraint.** SHACL defines SPARQL-based constraints by `sh:select` only. `sh:ask` belongs to validators of constraint components. An `sh:sparql` node that has `sh:ask` but no `sh:select` is ignored, so it never reports a violation, and Ariadne does not warn about it. To use an ASK query, define a constraint component with an `sh:ask` validator.

### Example

```lisp
(let ((g (make-graph :name "shacl-demo")))
  ;; Define shape
  (add-triple g "ex:PersonShape" "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
              "http://www.w3.org/ns/shacl#NodeShape")
  (add-triple g "ex:PersonShape" "http://www.w3.org/ns/shacl#targetClass" "ex:Person")
  (add-triple g "ex:PersonShape" "http://www.w3.org/ns/shacl#property" "ex:NameProp")
  (add-triple g "ex:NameProp" "http://www.w3.org/ns/shacl#path" "ex:name")
  (add-triple g "ex:NameProp" "http://www.w3.org/ns/shacl#minCount" "1")
  ;; Data
  (add-triple g "ex:alice" "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" "ex:Person")
  (add-triple g "ex:alice" "ex:name" "Alice")
  (add-triple g "ex:bob" "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" "ex:Person")
  ;; bob has no name — violation
  (let ((report (shacl-validate g)))
    (format t "Conforms: ~A~%" (getf report :conforms))
    (dolist (r (getf report :results))
      (format t "  ~A: ~A~%" (getf r :focus-node) (getf r :result-message)))))
;; Conforms: NIL
;;   ex:bob: minCount 1 but found 0
```

### Validation Report

Each result in `:results` is a plist with:

| Key | Value |
|-----|-------|
| `:focus-node` | The node that failed validation |
| `:result-path` | The property path (or NIL for node constraints) |
| `:source-shape` | The shape that produced the violation |
| `:result-message` | Human-readable description |
| `:value` | The offending value (if applicable) |
| `:result-severity` | `sh:Violation` (default) |
