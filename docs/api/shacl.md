# SHACL Validation

W3C Shapes Constraint Language validation. On the W3C SHACL test suite, the full validation report matches the expected report on 98/98 SHACL Core and 23/23 SHACL-SPARQL tests (full compliance), and `sh:conforms` is correct on 98/98 and 23/23 (partial compliance). Behaviour the test suite does not check is described in [../conformance.md](../conformance.md#shacl).

## `shacl-validate`

```lisp
(shacl-validate graph)
```

Validate graph G against all SHACL shapes defined within it. Shapes and data can coexist in the same graph. Returns a plist with `:conforms` (boolean) and `:results` (list of result plists, see [Validation Report](#validation-report)). `:conforms` is NIL when there is any result, whatever its severity (SHACL 3.6.1). A failure (SHACL 3.6.1), such as a SPARQL query of a constraint that signals an error, signals a [`shacl-failure`](#shacl-failure) instead of giving results.

### Supported Features

**Targets:** `sh:targetClass` (with subclass traversal), `sh:targetNode`, `sh:targetSubjectsOf`, `sh:targetObjectsOf`, implicit target class

**Constraints:** `sh:minCount`, `sh:maxCount`, `sh:datatype`, `sh:class`, `sh:nodeKind`, `sh:pattern`, `sh:in`, `sh:hasValue`, `sh:minInclusive`, `sh:maxInclusive`, `sh:minExclusive`, `sh:maxExclusive`, `sh:minLength`, `sh:maxLength`, `sh:equals`, `sh:disjoint`, `sh:lessThan`, `sh:lessThanOrEquals`, `sh:uniqueLang`, `sh:languageIn`, `sh:closed`, `sh:qualifiedValueShape`, `sh:qualifiedValueShapesDisjoint`, `sh:deactivated`

**Several values for one parameter:** when a shape has two values for a parameter that takes one (`sh:datatype`, `sh:nodeKind`, `sh:minCount`, `sh:maxCount`, `sh:minLength`, `sh:maxLength`, the range constraints, `sh:hasValue`, `sh:in`, `sh:pattern`, `sh:not`, `sh:and`, `sh:or`, `sh:xone`, `sh:node`, `sh:languageIn`, `sh:equals`, `sh:disjoint`, `sh:lessThan`, `sh:lessThanOrEquals`, `sh:uniqueLang`), each value is checked as a constraint of its own, at node and at property level. SHACL calls most such shapes ill-formed; checking every value hides no violation. `sh:pattern` uses the first `sh:flags` of the shape with each pattern. `sh:qualifiedValueShape` and custom constraint components, which have several parameters, use one value of each parameter.

**`sh:pattern` and `sh:flags`:** the pattern is compiled with the flags as SPARQL `REGEX` compiles them (SHACL 4.4.3): `s` lets `.` match a newline, `m` lets `^` and `$` match at line ends, `i` ignores case, `x` ignores whitespace in the pattern, `q` matches the pattern as plain text. A flag character other than these signals an error, as in SPARQL `REGEX`. A blank node never matches.

**Pairs:** `sh:lessThan` and `sh:lessThanOrEquals` give one result for each pair of a value node and a value of the other property that fail, as SHACL 4.5.3 and 4.5.4 require, so a value node can have several results with the same `sh:value`.

The boolean parameters `sh:uniqueLang`, `sh:closed`, `sh:deactivated`, `sh:qualifiedValueShapesDisjoint` and `sh:optional` are on only when their value is `true` (or `"true"^^xsd:boolean`). `"1"^^xsd:boolean` has the value true but is a different RDF term, and does not turn them on, as the W3C test `uniqueLang-002` requires.

**`sh:qualifiedValueShapesDisjoint`:** the sibling shapes are those SHACL 4.7.3 defines: the `sh:qualifiedValueShape` values of all `sh:property` shapes of every shape in the graph that has the property shape as an `sh:property` value, whatever their `sh:path`, minus the property shape's own `sh:qualifiedValueShape` node. A parent shape counts even when it does not target the focus node, and a property shape that no shape has as an `sh:property` value has no sibling shapes. A value that conforms to any sibling shape does not count toward `sh:qualifiedMinCount` and `sh:qualifiedMaxCount`. Every value conforms to a deactivated sibling shape, so one deactivated `sh:qualifiedValueShape` under any parent stops all values from counting for the other property shapes of that parent.

**Shape properties:** `sh:severity` (any IRI; the default is `sh:Violation`) and `sh:message` (one or more literals, language tags kept) apply to every result of the shape's constraints, copied as written (SHACL 2.1.5). Message templates such as `{?value}` are filled in only in the messages of SPARQL-based constraints and components (see below).

**`sh:closed`:** only the paths of the shape's `sh:property` shapes and the `sh:ignoredProperties` are allowed. `rdf:type` is not allowed implicitly; list it in `sh:ignoredProperties` if the shape's focus nodes have types.

**Datatypes and comparisons:** a literal whose lexical form is not valid for its XSD datatype (`"aldi"^^xsd:integer`, `"300"^^xsd:byte`, `"none"^^xsd:boolean`) does not match `sh:datatype`. The range constraints and `sh:lessThan` / `sh:lessThanOrEquals` use SPARQL's comparison operators; values that can't be compared (an IRI, a string against a number) violate. `"INF"^^xsd:double`, `"-INF"^^xsd:double` and a double beyond the double range (`"1e400"^^xsd:double`, which XSD 1.1 rounds to `INF`) compare as infinities, so `sh:maxInclusive "INF"^^xsd:double` accepts every number; `NaN` compares false with everything, so it violates every range constraint. These literals are well-formed for `sh:datatype xsd:double`. Decimals are compared by the exact value of their lexical form and doubles with double precision, as in SPARQL ([Numbers](sparql-parser.md#numbers)), so `sh:minInclusive 0.1234567891` rejects `0.1234567890`. `sh:pattern`, `sh:minLength` and `sh:maxLength` check the string form of each value. A literal keeps the lexical form it was written with when that is not the form Ariadne prints for its value (`"07"^^xsd:integer`, `1.50`, a decimal with more significant digits than a single float holds, such as `1234567.25`), and that form is checked. Otherwise the value is checked in its printed form, which is then the same as its lexical form. The string is the one SPARQL `STR` gives, so a SPARQL-based constraint that uses `STR` sees the same. A number added with `add-triple` as a bare Lisp value is checked in the lexical form the exporters write for it, which it also has after export and re-import: an integer or double float in its canonical form (`2.5` for 2.5d0, `1.0e40`), a single float or ratio as an `xsd:decimal` without an exponent, with the shortest digits that read back as the float (`100000000000000000000.0` for 1.0e20, `1234567.3` for the single float 1234567.25, `3.5` for 7/2, and 20 digits after the point for a ratio such as 1/3 that has no finite decimal expansion).

**Values added with `add-triple`:** a bare Lisp string (not an `rdf-literal`) is a plain `xsd:string` literal only when it does not start with an IRI scheme and a colon, the rule the SPARQL engine uses; otherwise it is an IRI. So `"plain text"` matches `sh:datatype xsd:string`, but `"Note: call back"` does not; store such text as `(intern-literal "Note: call back" +xsd-string+)`. A bare Lisp value has the datatype SPARQL `DATATYPE` and the exporters give it, and `sh:datatype` compares it exactly: an integer is `xsd:integer`, a double float `xsd:double`, a single float or ratio `xsd:decimal` (an infinite or NaN float `xsd:double`), T and NIL `xsd:boolean`, a local-time timestamp `xsd:dateTime`. So a Lisp integer does not match `xsd:decimal`, and a single float does not match `xsd:float` or `xsd:double`; for these and for `xsd:int`, `xsd:nonNegativeInteger` and other datatypes, use an `rdf-literal` with that datatype, e.g. `(intern-literal 1.5 +xsd-double+)`. Turtle import stores literals as `rdf-literal`s, so this does not concern imported data, except the shorthand booleans `true` and `false`, which are stored as T and NIL and match only `xsd:boolean`.

**Logical:** `sh:not`, `sh:and`, `sh:or`, `sh:xone`. With an empty list, `sh:or ()` and `sh:xone ()` give a result for every value node, which conforms to none of the members, and `sh:and ()` gives none (SHACL 4.6.2 to 4.6.4); `sh:in ()` and `sh:languageIn ()` also give a result for every value node. A member shape without `sh:path` (also a `sh:node` or `sh:qualifiedValueShape` shape) is checked like a top-level node shape, including its `sh:property` shapes, `sh:sparql` constraints and custom constraint components; a member with `sh:path` is checked on the values of its path. As at top level, a deactivated member shape (`sh:deactivated true`) is one every value conforms to, so `sh:not` of it gives a result for each value, and a deactivated `sh:property` shape in a member is skipped.

**Shapes:** `sh:NodeShape`, `sh:PropertyShape`, `sh:node` (nested shape reference), nested `sh:property`. A focus node is validated against a shape in the same way at any depth: built-in constraints, `sh:sparql` constraints, custom constraint components and `sh:property` shapes. SHACL leaves recursive shapes undefined; when validation reaches the same shape for the same focus node again (a `sh:node` cycle, or `sh:property` through cyclic data), the focus node conforms to it there.

**Paths:** `sh:inversePath`, `sh:alternativePath`, `sh:zeroOrMorePath`, `sh:oneOrMorePath`, `sh:zeroOrOnePath`, sequence paths, nested to any depth (for example `sh:inversePath` of a sequence)

**Value types:** Numbers, strings, booleans, language-tagged strings, `xsd:dateTime` (via local-time), `xsd:byte`/`short`/`int` range validation

### SPARQL-based Constraints (SHACL-SPARQL)

**`sh:sparql`:** each constraint runs its `sh:select` query once per focus node validated against the shape that has it: a focus node of a shape with targets, a value node for a `sh:property` shape, or a node checked against a shape reached through `sh:node`, `sh:not`, `sh:and`, `sh:or`, `sh:xone` or `sh:qualifiedValueShape`. Every solution is a result, read by variable name (SHACL 5.3.2): `?path`, when it is bound to an IRI, is the result path, else the `sh:path` of the property shape; `?value` is the value, else the focus node for a node shape; `?message` is the message, else the constraint's `sh:message`, with `{?name}` and `{$name}` replaced by the solution's value of that variable or by `$this`, `$currentShape` or `$shapesGraph`. An IRI or blank node is written as it is, a literal as its lexical form; the language tag of the message is kept, and a placeholder without a value stays as written. A solution with `?failure` true, and a query that signals an error, signal a [`shacl-failure`](#shacl-failure). The result's `:source-constraint` is the `sh:sparql` node. A deactivated constraint (`sh:deactivated true`) is skipped.

**Custom constraint components:** `sh:ConstraintComponent` with `sh:parameter`, and `sh:validator`, `sh:nodeValidator` or `sh:propertyValidator` using `sh:select` or `sh:ask`. A component runs on every shape that has values for all its mandatory parameters, wherever the shape is validated, as for `sh:sparql` above. An ASK validator of a property shape checks each value node of the shape's path, whatever the path. The messages of a result are `?message`, else the shape's `sh:message` (as written), else the validator's, else the component's, with `{?name}` and `{$name}` filled in from `$this`, the ASK validator's `$value`, the parameter values and the SELECT solution. Components on a deactivated shape or a deactivated `sh:property` shape do not run. A validator query (SELECT or ASK) that signals an error, for example a malformed triple pattern or a SELECT variable that is not in GROUP BY, is a failure and signals a [`shacl-failure`](#shacl-failure); before, it counted as passed.

**Pre-bound variables:** `$this`, `$PATH`, `$shapesGraph` and `$currentShape` are replaced in the query text before it runs. In component validators, so are `$value` and the parameter variables. `$PATH` becomes the SPARQL property path of the shape's `sh:path`: `<iri>`, a sequence `(p1/p2)`, `(p1|p2)` for `sh:alternativePath`, `(^p)`, `(p*)`, `(p+)` and `(p?)`, nested as the path is (see [`shacl-failure`](#shacl-failure) for a path that is none of these). A node becomes a SPARQL term according to its type, not its spelling:
- A plain string becomes an IRI, `<...>`. For example, `urn:x:y`, `mailto:a@b` and `_:b1` all become IRIs.
- An `rdf-literal` becomes a literal that keeps its datatype, language tag and escaped characters.
- Lisp numbers and booleans become bare SPARQL numbers and `true`/`false`.

`sh:nodeKind` uses the same rule.

**Rejected queries:** in an `sh:sparql` query, `MINUS`, `VALUES`, `SERVICE`, SPARQL Update keywords and `AS $this` (or `?this`, `$PATH`, `$shapesGraph`, `$currentShape`) in `BIND` or a SELECT expression signal a [`shacl-failure`](#shacl-failure). Variable names are case-sensitive and matched whole: `$x` is the ordinary variable `?x`, and `$PATHX` or `$thisNode` is an ordinary variable too. A query with a syntax error, such as an unclosed bracket or a `}` after the end of the query, signals a `shacl-failure` as well. In a validator query of a constraint component, `BIND(... AS $value)` (or `$this`, `$PATH`) does; the other keywords are not checked there.

**`sh:ask` on `sh:sparql` is not a constraint.** SHACL defines SPARQL-based constraints by `sh:select` only. `sh:ask` belongs to validators of constraint components. An `sh:sparql` node without `sh:select` (for example one with only `sh:ask`) is ill-formed and gives no results; `shacl-validate` signals a `shacl-ill-formed-shape-warning` for it, once per call (see [below](#shacl-ill-formed-shape-warning)). To use an ASK query, define a constraint component with an `sh:ask` validator.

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
| `:value` | The value that failed (SHACL `sh:value`). For node-level constraints it is the focus node; for `sh:closed` the object of the triple that is not allowed; NIL when there is none (`sh:minCount`, `sh:uniqueLang`, node-level `sh:hasValue`). A value that is the boolean false stored as a bare NIL is the literal `(intern-literal nil +xsd-boolean+)`, whose `lit-val` is NIL |
| `:result-severity` | The `sh:severity` of the shape, `sh:Violation` by default |
| `:source-constraint-component` | The constraint component, e.g. `sh:MinCountConstraintComponent`; for `sh:sparql` constraints `sh:SPARQLConstraintComponent`, for custom components the component's IRI |
| `:source-constraint` | Only for `sh:sparql` constraints: the `sh:sparql` node |
| `:result-messages` | Only when `sh:message` applies: all `sh:message` literals, with their language tags (or the `?message` binding of a SPARQL solution) |

IRIs are full IRI strings, e.g. `"http://www.w3.org/ns/shacl#Violation"`. Turtle `false` is stored as a bare NIL, and a `:value` of NIL means "no value", so a result for a value node that is false has the interned `xsd:boolean` literal false as `:value` instead.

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

`sh:conforms` is stored as T or NIL, the values Ariadne uses for the booleans true and false. A `:value` that is the boolean false literal is written as `sh:value false`; a `:value` of NIL gives no `sh:value`. The numbers in the blank node labels come from a counter shared by all calls, so they differ from call to call.

## `shacl-ill-formed-shape-warning`

A condition class, a subclass of `warning`. `shacl-validate` signals it with `warn` for a constraint in the shapes graph that is ill-formed and so gives no results; today that is an `sh:sparql` node without `sh:select` (SHACL 5.1). It is signalled once per constraint node per `shacl-validate` call, and validation goes on after it. Readers: `shacl-ill-formed-shape-warning-shape` (the shape that has the constraint), `shacl-ill-formed-shape-warning-constraint` (the constraint node) and `shacl-ill-formed-shape-warning-reason` (a text saying what is wrong).

```lisp
;; Collect the warnings instead of printing them
(let ((ill-formed nil))
  (handler-bind ((shacl-ill-formed-shape-warning
                   (lambda (w)
                     (push (shacl-ill-formed-shape-warning-constraint w) ill-formed)
                     (muffle-warning w))))
    (values (shacl-validate g) ill-formed)))
```

## `shacl-failure`

A condition class, a subclass of `error`. `shacl-validate` signals it for a failure (SHACL 3.6.1), where validation can't give a correct report:

- a solution of an `sh:sparql` query with `?failure` true;
- an `sh:sparql` query with a feature SHACL forbids (`MINUS`, `VALUES`, `SERVICE`, an update operation, `AS` with a pre-bound variable);
- an `sh:sparql` query, or a SELECT or ASK validator query of a custom constraint component, that signals an error (a validator query with such an error used to count as passed);
- a validator query that binds `$value`, `$this` or `$PATH` with `BIND`;
- an `sh:sparql` or validator query that uses `$PATH` on a property shape whose `sh:path` is not a well-formed path (a blank node with none of the path properties). A query that doesn't use `$PATH` runs on such a shape, as the built-in constraints do.

Readers: `shacl-failure-shape` (the shape being validated), `shacl-failure-constraint` (the `sh:sparql` node, or the constraint component), `shacl-failure-focus-node`, `shacl-failure-reason` (a text saying what went wrong, starting with `SHACL-SPARQL:`) and `shacl-failure-cause` (the error the query signalled, or NIL). The report prints the reason with the shape, constraint and focus node. An error other than these (a malformed regular expression in `sh:pattern`, an invalid `sh:flags`) is signalled as it is.

```lisp
(handler-case (shacl-validate g)
  (shacl-failure (f)
    (format t "~A failed on ~A: ~A~%"
            (shacl-failure-shape f) (shacl-failure-focus-node f) (shacl-failure-reason f))))
```
