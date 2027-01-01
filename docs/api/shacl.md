# SHACL Validation

W3C Shapes Constraint Language validation. On the W3C SHACL test suite, the full validation report matches the expected report on 98/98 SHACL Core and 23/23 SHACL-SPARQL tests (full compliance), and `sh:conforms` is correct on 98/98 and 23/23 (partial compliance). The known gaps are listed in [../conformance.md](../conformance.md#shacl).

## `shacl-validate`

```lisp
(shacl-validate graph)
```

Validate graph G against all SHACL shapes defined within it. Shapes and data can coexist in the same graph. Returns a plist with `:conforms` (boolean) and `:results` (list of result plists, see [Validation Report](#validation-report)). `:conforms` is NIL when there is any result, whatever its severity (SHACL 3.6.1).

### Supported Features

**Targets:** `sh:targetClass` (with subclass traversal), `sh:targetNode`, `sh:targetSubjectsOf`, `sh:targetObjectsOf`, implicit target class

**Constraints:** `sh:minCount`, `sh:maxCount`, `sh:datatype`, `sh:class`, `sh:nodeKind`, `sh:pattern`, `sh:in`, `sh:hasValue`, `sh:minInclusive`, `sh:maxInclusive`, `sh:minExclusive`, `sh:maxExclusive`, `sh:minLength`, `sh:maxLength`, `sh:equals`, `sh:disjoint`, `sh:lessThan`, `sh:lessThanOrEquals`, `sh:uniqueLang`, `sh:languageIn`, `sh:closed`, `sh:qualifiedValueShape`, `sh:qualifiedValueShapesDisjoint`, `sh:deactivated`

The boolean parameters `sh:uniqueLang`, `sh:closed`, `sh:deactivated`, `sh:qualifiedValueShapesDisjoint` and `sh:optional` are on only when their value is `true` (or `"true"^^xsd:boolean`). `"1"^^xsd:boolean` has the value true but is a different RDF term, and does not turn them on, as the W3C test `uniqueLang-002` requires.

**`sh:qualifiedValueShapesDisjoint`:** the sibling shapes are those SHACL 4.7.3 defines: the `sh:qualifiedValueShape` values of all `sh:property` shapes of every shape in the graph that has the property shape as an `sh:property` value, whatever their `sh:path`, minus the property shape's own `sh:qualifiedValueShape` node. A parent shape counts even when it does not target the focus node, and a property shape that no shape has as an `sh:property` value has no sibling shapes. A value that conforms to any sibling shape does not count toward `sh:qualifiedMinCount` and `sh:qualifiedMaxCount`. Every value conforms to a deactivated sibling shape, so one deactivated `sh:qualifiedValueShape` under any parent stops all values from counting for the other property shapes of that parent.

**Shape properties:** `sh:severity` (any IRI; the default is `sh:Violation`) and `sh:message` (one or more literals, language tags kept) apply to every result of the shape's constraints. Message templates such as `{?value}` are not filled in.

**`sh:closed`:** only the paths of the shape's `sh:property` shapes and the `sh:ignoredProperties` are allowed. `rdf:type` is not allowed implicitly; list it in `sh:ignoredProperties` if the shape's focus nodes have types.

**Datatypes and comparisons:** a literal whose lexical form is not valid for its XSD datatype (`"aldi"^^xsd:integer`, `"300"^^xsd:byte`, `"none"^^xsd:boolean`) does not match `sh:datatype`. The range constraints and `sh:lessThan` / `sh:lessThanOrEquals` use SPARQL's comparison operators; values that can't be compared (an IRI, a string against a number) violate. `sh:pattern`, `sh:minLength` and `sh:maxLength` check the string form of each value. A literal keeps the lexical form it was written with when that is not the form Ariadne prints for its value (`"07"^^xsd:integer`, `1.50`, a decimal with more significant digits than a single float holds, such as `1234567.25`), and that form is checked. Otherwise the value is checked in its printed form, which is then the same as its lexical form. A number added with `add-triple` as a bare Lisp value has only its printed form (`1234567.25` as a Lisp single float prints as `1234567.3`).

**Values added with `add-triple`:** a bare Lisp string (not an `rdf-literal`) is a plain `xsd:string` literal only when it does not start with an IRI scheme and a colon, the rule the SPARQL engine uses; otherwise it is an IRI. So `"plain text"` matches `sh:datatype xsd:string`, but `"Note: call back"` does not; store such text as `(intern-literal "Note: call back" +xsd-string+)`. A bare Lisp number matches `xsd:decimal`, `xsd:float` and `xsd:double`, and a Lisp integer also `xsd:integer`; for `xsd:int`, `xsd:nonNegativeInteger` and other datatypes, use an `rdf-literal` with that datatype. Turtle import stores literals as `rdf-literal`s, so this does not concern imported data, except the shorthand booleans `true` and `false`, which are stored as T and NIL and match only `xsd:boolean`.

**Logical:** `sh:not`, `sh:and`, `sh:or`, `sh:xone`. A member shape without `sh:path` (also a `sh:node` or `sh:qualifiedValueShape` shape) is checked like a top-level node shape, including its `sh:property` shapes, except that `sh:sparql` constraints and custom constraint components in it are ignored. As at top level, a deactivated member shape (`sh:deactivated true`) is one every value conforms to, so `sh:not` of it gives a result for each value, and a deactivated `sh:property` shape in a member is skipped.

**Shapes:** `sh:NodeShape`, `sh:PropertyShape`, `sh:node` (nested shape reference), nested `sh:property`

**Paths:** `sh:inversePath`, `sh:alternativePath`, `sh:zeroOrMorePath`, `sh:oneOrMorePath`, `sh:zeroOrOnePath`, sequence paths

**Value types:** Numbers, strings, booleans, language-tagged strings, `xsd:dateTime` (via local-time), `xsd:byte`/`short`/`int` range validation

### SPARQL-based Constraints (SHACL-SPARQL)

**`sh:sparql`:** each constraint runs its `sh:select` query once per focus node of the shape that has it; the shape must have targets (a `sh:sparql` on a `sh:property` shape of another shape is not run, see [../conformance.md](../conformance.md#shacl)). Every solution is a result, read by variable name (SHACL 5.3.2): `?path`, when it is bound to an IRI, is the result path, else the `sh:path` of the property shape; `?value` is the value, else the focus node for a node shape; `?message` is the message, else the constraint's `sh:message`. A solution with `?failure` true signals an error. The result's `:source-constraint` is the `sh:sparql` node. A deactivated constraint (`sh:deactivated true`) is skipped.

**Custom constraint components:** `sh:ConstraintComponent` with `sh:parameter`, and `sh:validator`, `sh:nodeValidator` or `sh:propertyValidator` using `sh:select` or `sh:ask`. A component runs on a shape that has targets and on that shape's `sh:property` shapes; when the shape with targets is a property shape, its `sh:property` shapes are run with each of its value nodes as focus node. Components on a deactivated shape or a deactivated `sh:property` shape do not run.

**Pre-bound variables:** `$this`, `$PATH`, `$shapesGraph` and `$currentShape` are replaced in the query text before it runs. In component validators, so are `$value` and the parameter variables. `$PATH` is replaced correctly only when the path is a single IRI. A node becomes a SPARQL term according to its type, not its spelling:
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

Each result in `:results` is a plist. The first seven keys are always present, in this order (the first six are the keys of earlier versions); `:source-constraint` and `:result-messages` follow when they apply.

| Key | Value |
|-----|-------|
| `:focus-node` | The focus node that failed validation |
| `:result-path` | The path of the property shape (an IRI, or the blank node of a complex path), or NIL for node-level constraints |
| `:source-shape` | The shape that declares the constraint. For a property shape this is the property shape itself, not the node shape that refers to it with `sh:property` |
| `:result-message` | The text of the first `sh:message` that applies, else a description Ariadne generates (e.g. `"minCount 1 but found 0"`) |
| `:value` | The value that failed (SHACL `sh:value`). For node-level constraints it is the focus node; for `sh:closed` the object of the triple that is not allowed; NIL when there is none (`sh:minCount`, `sh:uniqueLang`, node-level `sh:hasValue`) |
| `:result-severity` | The `sh:severity` of the shape, `sh:Violation` by default |
| `:source-constraint-component` | The constraint component, e.g. `sh:MinCountConstraintComponent`; for `sh:sparql` constraints `sh:SPARQLConstraintComponent`, for custom components the component's IRI |
| `:source-constraint` | Only for `sh:sparql` constraints: the `sh:sparql` node |
| `:result-messages` | Only when `sh:message` applies: all `sh:message` literals, with their language tags (or the `?message` binding of a SPARQL solution) |

IRIs are full IRI strings, e.g. `"http://www.w3.org/ns/shacl#Violation"`. A value that is the boolean false is NIL, the same as "no value", so it can't be told apart from a result without a value.

## `shacl-report-graph`

```lisp
(shacl-report-graph graph report)
```

Return a new graph holding REPORT, the result of `(shacl-validate graph)`, as a SHACL validation report (SHACL 3.6): a blank node of type `sh:ValidationReport` with `sh:conforms` and one `sh:result` per result plist. Each result is a blank node of type `sh:ValidationResult` with `sh:focusNode`, `sh:resultSeverity`, `sh:sourceShape` and, when the plist has them, `sh:resultPath`, `sh:value`, `sh:resultMessage` (every literal of `:result-messages`, else `:result-message` as an `xsd:string` literal), `sh:sourceConstraintComponent` and `sh:sourceConstraint`. A result path that is a blank node is copied from GRAPH with the triples that form the path. The report's blank nodes are new and don't occur in GRAPH. The graph is named `urn:ariadne:shacl-report`; GRAPH is not changed.

```lisp
;; With G from the example above
(let ((rg (shacl-report-graph g (shacl-validate g))))
  (dolist (tr (get-triples rg))
    (format t "~A ~A ~S~%" (triple-subject tr) (triple-predicate tr) (triple-object tr))))
;; _:shacl-report-1 http://www.w3.org/1999/02/22-rdf-syntax-ns#type "http://www.w3.org/ns/shacl#ValidationReport"
;; _:shacl-report-1 http://www.w3.org/ns/shacl#conforms NIL
;; _:shacl-report-1 http://www.w3.org/ns/shacl#result "_:shacl-report-2"
;; _:shacl-report-2 http://www.w3.org/1999/02/22-rdf-syntax-ns#type "http://www.w3.org/ns/shacl#ValidationResult"
;; _:shacl-report-2 http://www.w3.org/ns/shacl#focusNode "ex:bob"
;; _:shacl-report-2 http://www.w3.org/ns/shacl#resultPath "ex:name"
;; _:shacl-report-2 http://www.w3.org/ns/shacl#sourceShape "ex:NameProp"
;; _:shacl-report-2 http://www.w3.org/ns/shacl#resultSeverity "http://www.w3.org/ns/shacl#Violation"
;; _:shacl-report-2 http://www.w3.org/ns/shacl#resultMessage #<rdf-literal "minCount 1 but found 0"^^http://www.w3.org/2001/XMLSchema#string>
;; _:shacl-report-2 http://www.w3.org/ns/shacl#sourceConstraintComponent "http://www.w3.org/ns/shacl#MinCountConstraintComponent"
```

`sh:conforms` is stored as T or NIL, the values Ariadne uses for the booleans true and false. For the same reason, a `:value` that is the boolean false is not written as `sh:value`. The numbers in the blank node labels come from a counter shared by all calls, so they differ from call to call.
