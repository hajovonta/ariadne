# W3C Conformance

What each conformance runner checks, what it covers, and the current
results.

Until 2026-12-31 this project claimed "full conformance: 328/328 (100%)"
for SPARQL 1.1. That number came from a runner that compared only the
**number** of rows a SELECT query returned, not their values, and only the
number of triples a CONSTRUCT returned. With the values compared, 262 of
the 328 tests passed; the same 262 on v0.1.0, so the gap was not caused
by later changes. Fixes since then are in [the changelog](../CHANGELOG.md).

## SPARQL 1.1 Query

`run-sparql-w3c.lisp` runs the 13 categories of the W3C SPARQL 1.1 Query
test suite (`test-data/rdf-tests/sparql/sparql11/manifest-sparql11-query.ttl`):

```
sbcl --load ~/quicklisp/setup.lisp --load run-sparql-w3c.lisp --run-all
```

A query evaluation test passes when the results equal the expected results:

- SELECT: the same multiset of solutions, compared variable by variable as
  RDF terms, with blank nodes matched under one consistent one-to-one
  mapping. With an explicit projection, the projected variables must match
  the expected ones.
- ASK: the same boolean.
- CONSTRUCT: isomorphic graphs.

Literals must have the same datatype, language tag and lexical form, except
that numeric and boolean literals are compared by value. Ariadne's side
uses the lexical form a literal was written with when Ariadne kept it
(`literal-lexical-form`: `"01"^^xsd:integer` comes back as `01`), else
the form Ariadne prints for the value. The value comparison stays because
the expected results write numbers in other forms than the data: the
double `0E1` of `cast/data.ttl` is `0.0` in the expected results, the
`MIN` of `2E-1` is `2.0E-1`, and computed values are written in forms
Ariadne doesn't produce (`"0"^^xsd:float`, `1.0E0`), so an exact
comparison of lexical forms rejects correct answers in the cast, aggregate
and arithmetic tests.

For ORDER BY queries, the solutions must also come in the expected order of
the sort keys, row by row (rows that tie on all keys may come in any
order). This is checked only for keys that are projected variables, and
only when the expected results are ordered (an `.srx` / `.srj` file, or
Turtle results with `rs:index`); 9 of the 328 tests are checked this way.

| Category | Pass | Fail |
|----------|------|------|
| aggregates | 47 | 0 |
| bind | 10 | 0 |
| bindings | 11 | 0 |
| cast | 6 | 0 |
| construct | 7 | 0 |
| exists | 6 | 0 |
| functions | 75 | 0 |
| grouping | 6 | 0 |
| negation | 12 | 0 |
| project-expression | 7 | 0 |
| property-path | 33 | 0 |
| subquery | 14 | 0 |
| syntax-query | 94 | 0 |
| **Total** | **328** | **0** |

All 328 tests of these categories pass. This is not a claim of full
SPARQL 1.1 conformance:

- The order of ORDER BY results is not checked when the sort keys are
  expressions or variables that the query doesn't project.
- Numeric and boolean literals are compared by value, not lexical form
  (see above), so a result that had the right value in the wrong lexical
  form would pass. The SPARQL 1.0 tests on lexical forms (below) check
  this through STR, sameTerm, DISTINCT and pattern matching.
- Variable names are compared case-insensitively. A variable that a query
  spells in one way only is bound to its upcased symbol (`?x` is `?X`),
  as result binding keys always were, so its spelling is not kept. Two
  spellings that differ only in case are two variables (`group03` uses
  `?s` and `?S`), but a test that projected both would not be checked
  correctly.
- Whole test suites are not run (below).

Numeric precision: `xsd:decimal`, `xsd:float` and `xsd:double` literals
in data and queries are stored as Lisp single floats (as double floats
when the number is too large for a single float, e.g. `1e40`), and
`rdf-literal-value` keeps returning these values for compatibility. SPARQL expressions (comparisons, arithmetic, aggregates,
ORDER BY, ABS / ROUND / CEIL / FLOOR, casts) and the SHACL range
constraints don't compute with the stored float: they read an
`xsd:decimal` as the exact rational its lexical form writes and an
`xsd:double` as the double float nearest to its lexical form, so
`0.1234567891` and `0.1234567890`, the same single float, compare as
different decimals. An `xsd:float` is a single float, as XSD defines it.
Numbers of different types are promoted to their common type before they
are compared (17.3), so the decimal `0.1` equals the double `0.1e0`; an
integer or decimal beyond the float range that meets an `xsd:float` or
`xsd:double` becomes an infinity of its sign, and a cast to `xsd:float`
or `xsd:double` of a number beyond that type's range is an infinity. A
computed decimal is held as a single float too (a double float when it
is too large for a single float, one with an integer
value as that integer, as before; a non-integer beyond the double range
as its lexical form, as the importers keep such a decimal), with its
exact lexical form, which STR and the exporters write; a quotient without a finite
decimal expansion (`1 / 3`) is rounded half up to 20 significant digits,
and later operations use that rounded value. ABS, ROUND, CEIL and FLOOR
of a decimal or double keep the Lisp type of the argument's value and
carry the exact lexical form of a result that float doesn't hold
(`FLOOR(123456789.5)` is `123456789`). Filter expressions of the
Query DSL (`query` with an s-expression) still compute with the stored
values, as before: filters see `rdf-literal-value`, and a number written
in a filter is a Lisp single float, so comparing exact data values with
it would make `(>= ?v 0.1)` false for the decimal `0.1`
([query-language.md](query-language.md#filter)).

`INF`, `+INF`, `-INF` and `NaN` (the XSD 1.1 lexical space of
`xsd:double` and `xsd:float`) and a number beyond the float range
(`1e400`, which XSD 1.1 rounds to `INF`) are well-formed `xsd:double`
and `xsd:float` literals. In data and queries they keep the string they
were written with as their value (`rdf-literal-value` of
`"INF"^^xsd:double` is `"INF"`, as before), and SPARQL and the SHACL
range constraints compute with them as the IEEE 754 float infinities
and NaN: `INF` is greater than every finite number, `INF + 1` is `INF`,
`INF - INF` is `NaN`, a comparison with `NaN` is false (`NaN = NaN`
included, `NaN != NaN` is true), and ORDER BY, MIN and MAX put `NaN`
before every other number. A computed infinity or NaN is written `INF`,
`-INF` or `NaN` by STR and the exporters; it holds the float as its
value, so it is not `sameTerm` with an `INF` read from data.

Not run: the result format, federation, entailment, protocol and service
description suites.

## SPARQL 1.0 Query

The same runner runs the W3C SPARQL 1.0 query suite
(`test-data/rdf-tests/sparql/sparql10/`, the 29 directories of
`manifest-evaluation.ttl` and `manifest-syntax.ttl`), with the same
comparison:

```
sbcl --load ~/quicklisp/setup.lisp --load run-sparql-w3c.lisp --run-all --suite sparql10
```

`--suite all` runs this suite, the SPARQL 1.1 Query categories above and
the SPARQL 1.1 Update suite below. Only the tests listed in each manifest's
`mf:entries` are run (a few withdrawn tests are defined in the files but
left out of the lists). Data files are loaded with blank nodes kept apart
per file, RDF/XML with `:string-literals t`, and the files named by FROM /
FROM NAMED are passed as named graphs. Tests with
`mf:resultCardinality mf:LaxCardinality` (REDUCED) compare solutions as
sets.

Result: **481/481**. Until literals kept their lexical forms it was
470/481. These 11 tests need a literal written in a non-canonical form to
be a different term from the canonical one with the same value:

- `"01"^^xsd:integer` and `"1"^^xsd:integer` were the same term in
  Ariadne (and so were `"1.0"` and `"1.0e0"` as doubles), so pattern
  matching, sameTerm, STR and DISTINCT treated them as one: open-eq-01,
  str-1, str-2, sameTerm-simple / -eq / -not-eq, Equality 1-1 / 1-2
  (graph), Numbers: Distinct, All: Distinct.
- `"1"^^xsd:boolean` was stored as false: Equality with bool.

Now a literal whose lexical form is not the one Ariadne prints for its
value keeps that form (`rdf-literal-lexical`) and is a distinct term;
its value is unchanged, so `=` still compares values. Pattern matching,
sameTerm, DISTINCT, GROUP BY and the joins of OPTIONAL, MINUS, VALUES,
EXISTS and of separate groups all treat it as a distinct term. None of
the W3C tests join such literals across groups; the fiveam test
`sparql-joins-keep-lexical-forms-apart` checks that.

## SPARQL 1.1 Update

The same runner runs the W3C SPARQL 1.1 Update tests
(`test-data/rdf-tests/sparql/sparql11/manifest-sparql11-update.ttl`, 13
directories): 94 evaluation tests and 63 syntax tests.

```
sbcl --load ~/quicklisp/setup.lisp --load run-sparql-w3c.lisp --run-all --suite update
```

An evaluation test builds the graph store of its `mf:action`: the
`ut:data` files go into the default graph, and each `ut:graphData` file
becomes the named graph whose IRI is its `rdfs:label`. Files are loaded
as for the query tests, with blank nodes kept apart per file. The runner
then calls `sparql-update` with the `ut:request` and builds the expected
store from `mf:result` the same way (no `ut:data` means an empty default
graph). The test passes when:

- the default graph is isomorphic to the expected default graph;
- each expected named graph is isomorphic to the actual graph with that
  IRI (a missing actual graph counts as empty);
- every actual named graph that the expected store doesn't list is empty.

Graphs are compared as CONSTRUCT results are: blank nodes up to renaming,
literals by datatype, language tag and lexical form, numeric and boolean
literals by value. A syntax test passes when `parse-sparql-update` parses
the request (positive tests) or signals an error (negative tests); this
includes the 8 negative syntax tests in `delete-insert`, whose actions are
Update requests too.

| Category | Evaluation | Syntax | Pass | Fail |
|----------|------------|--------|------|------|
| add | 8 | 0 | 8 | 0 |
| basic-update | 13 | 0 | 13 | 0 |
| clear | 4 | 0 | 4 | 0 |
| copy | 6 | 0 | 6 | 0 |
| delete | 19 | 0 | 19 | 0 |
| delete-data | 6 | 0 | 6 | 0 |
| delete-insert | 9 | 8 | 17 | 0 |
| delete-where | 6 | 0 | 6 | 0 |
| drop | 4 | 0 | 4 | 0 |
| move | 6 | 0 | 6 | 0 |
| syntax-update-1 | 0 | 54 | 54 | 0 |
| syntax-update-2 | 0 | 1 | 1 | 0 |
| update-silent | 13 | 0 | 13 | 0 |
| **Total** | **94** | **63** | **157** | **0** |

All 157 tests pass. This is not a claim of full SPARQL 1.1 Update
conformance, because the runner does not check everything an update
does:

- Graph existence. A missing named graph counts as empty and an extra
  empty one is accepted, so the runner can't tell whether `CREATE` made a
  graph or `DROP` removed one rather than emptying it. The fiveam suite
  `:sparql-update-11` checks this (tests `update-create-drop-clear`,
  `update-drop-clear-named-all`, `update-add-copy-move`).
- Errors. Every evaluation test expects success (`ut:result ut:success`);
  none checks that a request without SILENT fails, e.g. `DROP` of a
  missing graph. The `update-silent` tests only check that the SILENT
  forms change nothing. Errors are checked by the fiveam tests.
- LOAD. The only LOAD tests (`load-silent`, `load-silent-into`) use an
  unknown scheme with SILENT, so no document is loaded. Loading `file:`
  documents (Turtle and RDF/XML) and `http:` documents from a local test
  server (charset, timeout) is checked by fiveam tests; `https:` LOAD
  and remote servers are not tested, since the tests don't use the
  network.
- The count `sparql-update` returns is not part of the W3C tests; fiveam
  tests check it.
- Literal lexical forms are kept, as for queries: an update that copies
  `"01"^^xsd:integer` stores `"01"^^xsd:integer`, and `INSERT DATA { :s
  :p 01 }` stores it too. No update test depends on this.

## SHACL

`run-shacl-w3c.lisp` runs the SHACL Core tests and `run-shacl-sparql.lisp`
the SHACL-SPARQL tests of the W3C SHACL test suite
(`test-data/shacl/data-shapes/data-shapes-test-suite/tests/core/` and
`.../tests/sparql/`, every test file of every category):

```
sbcl --load ~/quicklisp/setup.lisp --eval '(push (truename ".") asdf:*central-registry*)' --load run-shacl-w3c.lisp --run-all
sbcl --load ~/quicklisp/setup.lisp --eval '(push (truename ".") asdf:*central-registry*)' --load run-shacl-sparql.lisp --run-all
```

For each test the runner loads the test file and its data and shapes
files into one graph (Ariadne validates shapes and data in the same
graph), calls `shacl-validate` once and checks the result at the two
levels the test suite defines (`index.html`, "Validate RDF data"):

- **Partial compliance**: the result has the `sh:conforms` value of the
  expected report.
- **Full compliance**: the report graph that `shacl-report-graph` builds
  from the same result is isomorphic to the expected `mf:result` report.
  As the test suite says, only these triples are compared: `rdf:type
  sh:ValidationReport`, `sh:conforms` and `sh:result` on the report, and
  `rdf:type sh:ValidationResult`, `sh:focusNode`, `sh:resultPath` (with
  the blank nodes of a complex path), `sh:resultSeverity`,
  `sh:sourceConstraint`, `sh:sourceConstraintComponent`, `sh:sourceShape`
  and `sh:value` on each result. A `sh:resultMessage` of Ariadne's report
  is compared only when the expected report has a `sh:resultMessage` with
  the same literal; Ariadne's generated messages are dropped otherwise.
  Results are compared as a multiset, so a duplicated result fails the
  test. Nested results (`sh:detail`) are not compared.

Report, result and path blank nodes are matched up to renaming. Other
blank nodes (a blank focus node, value or source shape) come from the same
loaded test files as the expected report, since Turtle import keeps
document labels, so they are compared by label, which is stricter than
isomorphism. Literals are compared by datatype, language tag and value,
and a literal written in a non-canonical lexical form (`"01"^^xsd:integer`,
`"1"^^xsd:boolean`) also by that form, so it doesn't match the canonical
literal with the same value. Both sides come from Ariadne's Turtle import,
so both keep the same lexical forms. An
`sht:Failure` test passes at both levels when `shacl-validate` signals an
error; there are 7, all in `sparql/pre-binding`. The comparison is in
`tests/shacl-report-compare.lisp`. The fiveam test `shacl-w3c-full-compliance`
runs the same checks and lists the tests known to fail fully. The fiveam
test `shacl-w3c-report-export-round-trip` writes the report graph of each
of the 114 tests that are not `sht:Failure` tests with `export-turtle`,
reads the output back with `import-turtle` and checks that the result is
isomorphic to the report graph (114/114; 4/114 before export-turtle
wrote blank-node objects as blank nodes).

| Suite | Partial (`sh:conforms`) | Full (validation report) |
|-------|-------------------------|--------------------------|
| SHACL Core | 98/98 | 98/98 |
| SHACL-SPARQL | 23/23 | 23/23 |

Per category, SHACL Core: targets 7/7, node 32/32, property 38/38, misc
5/5, complex 2/2, path 13/13, validation-reports 1/1 at full compliance.
SHACL-SPARQL: component 4/4, node 4/4, property 1/1, pre-binding 14/14.
Before the fixes listed in [the changelog](../CHANGELOG.md), full
compliance was 4/98 and 7/23: results had no
`sh:sourceConstraintComponent`, property-shape results named the node
shape as `sh:sourceShape`, node-level results had no `sh:value`, and
`sh:severity` and `sh:message` were ignored.

`core/property/or-datatypes-001` failed at full compliance until
literals kept their lexical forms: its data has the ill-formed literal
`"none"^^xsd:boolean`, which fails every `sh:datatype` in the `sh:or`,
and the expected report has a result with that literal as `sh:value`.
The Turtle importer stored an ill-formed `xsd:boolean` as false, so
Ariadne saw a well-formed `false` and reported no result. It now keeps
`"none"` as the literal's value, which no `sh:datatype` accepts.
`core/property/uniqueLang-002` still passes: `sh:uniqueLang
"1"^^xsd:boolean` has the value true, but only the literal `true` turns
the constraint on.

Notes on results the suite does not check:

- `sh:flags` compiles `sh:pattern` as SPARQL `REGEX` compiles its flags
  (SHACL 4.4.3): `s` lets `.` match a newline, `m` lets `^` and `$`
  match at line ends, `i` ignores case, `x` ignores whitespace in the
  pattern, `q` matches the pattern as plain text. A flag character
  other than these signals an error, as it does in SPARQL `REGEX`.
- `sh:or ()` and `sh:xone ()` with an empty list give a result for
  every value node, which conforms to none of the members (SHACL 4.6.3,
  4.6.4); `sh:and ()` gives none. `sh:in ()` and `sh:languageIn ()`
  give a result for every value node, the IRI `rdf:nil` included.
- A failure (SHACL 3.6.1) signals `shacl-failure`, a subclass of
  `error`: an `sh:sparql` query with a `?failure true` solution, with a
  feature SHACL forbids, or that signals an error, and a validator query
  of a constraint component that signals an error. Such a validator
  query used to count as passed.

- When a shape has two values for a parameter that takes one value (two
  `sh:datatype`, `sh:pattern` or `sh:minCount` values, two `sh:in`
  lists, two `sh:not` shapes ...), each value is checked as a constraint
  of its own, at node and at property level. SHACL calls such a shape
  ill-formed for most of these parameters ("A shape has at most one
  value for sh:datatype"); checking every value is what SHACL does for
  a component with one parameter, and it hides no violation.
  `sh:pattern` uses the first `sh:flags` of the shape with each pattern.
  Components with several parameters use one value of each parameter:
  with two `sh:qualifiedValueShape` values, only one of them (with the
  first `sh:qualifiedMinCount` / `sh:qualifiedMaxCount`) is checked, and
  custom constraint components bind one value per parameter.
- `sh:pattern`, `sh:minLength` and `sh:maxLength` check the string
  SPARQL `STR` gives: a literal in its lexical form, and a number added
  with `add-triple` as a bare Lisp value in the lexical form the
  exporters write for it (`2.5` for the double 2.5d0,
  `100000000000000000000.0` for the single float 1.0e20, `3.5` for the
  ratio 7/2).
- A bare Lisp value added with `add-triple` has the datatype SPARQL
  `DATATYPE` and the exporters give it, and `sh:datatype` compares it
  exactly: an integer is `xsd:integer` only, a double float
  `xsd:double`, a single float or ratio `xsd:decimal`, T and NIL
  `xsd:boolean`.
- A value node that is the boolean false stored as a bare NIL (the
  Turtle keyword `false`) is the `:value` of its results as the literal
  `(intern-literal nil +xsd-boolean+)`, so the report has `sh:value
  false`; a `:value` of NIL means "no value".
- `sh:lessThan` / `sh:lessThanOrEquals` give one result for each pair of
  a value node and a value of the other property that fail, so one value
  node can have several results with the same `sh:value`. SHACL 4.5.3
  and 4.5.4 ask for this ("For each pair of value nodes and the values
  of the property $lessThan ... there is a validation result").

Behaviour where SHACL leaves the outcome open or the shapes graph is
ill-formed:

- SHACL does not define validation with recursive shapes (a shape that
  refers to itself through `sh:node`, `sh:property` or the logical
  constraints). Ariadne validates a focus node against such a shape
  until it reaches the same shape for the same focus node again; there
  the focus node conforms, so validation ends. On cyclic data, such as
  `ex:a ex:knows ex:b . ex:b ex:knows ex:a` with a shape that requires
  `sh:node` of itself for `ex:knows` values, every node conforms unless
  another constraint fails. Before this, such shapes exhausted the
  control stack.
- A `sh:sparql` node without `sh:select` (for example one with only
  `sh:ask`) is ill-formed: SHACL 5.1 defines SPARQL-based constraints by
  exactly one `sh:select`, and `sh:ask` is for validators of constraint
  components. It gives no results, and `shacl-validate` signals a
  `shacl-ill-formed-shape-warning` for it, once per call.
- A shape's own `sh:message` is copied into its results as written
  (SHACL 2.1.5). `{?name}` and `{$name}` templates are filled in only
  in the messages SHACL 5.3.2 names: the `sh:message` of a `sh:sparql`
  constraint, of a component's validator, or of the component. Core
  constraint messages have no templates.

`ariadne-shacl-earl.ttl`, generated by `generate-earl.lisp`, records the
outcome of each of the 121 tests as the test suite asks: `earl:passed` for
full compliance (121 tests), `sht:partial` when only `sh:conforms` matches
(0 tests; `core/property/or-datatypes-001` was the one partial result
before literals kept their lexical forms), and `earl:failed` otherwise,
including tests that signal an unexpected error (0 tests).

## Turtle

The `:w3c-turtle` fiveam suite runs the W3C Turtle test suite
(`test-data/w3c-turtle/TurtleTests/`). The tests and their files come from
the suite's `manifest.ttl`, read with Ariadne's own Turtle importer:

- Syntax: the 209 files of the `rdft:TestTurtleEval` and
  `rdft:TestTurtlePositiveSyntax` entries must parse (209/209), and the 82
  files of the `rdft:TestTurtleNegativeSyntax` and
  `rdft:TestTurtleNegativeEval` entries must be rejected (82/82).
- Evaluation (`w3c-turtle-evaluation`): for each of the 132
  `rdft:TestTurtleEval` entries, the graph `import-turtle` builds from the
  `mf:action` file must be isomorphic to the graph `import-ntriples-file`
  builds from the `mf:result` file: the same triples up to a one-to-one
  renaming of blank nodes. IRIs must be equal, and literals must have the
  same lexical form (`literal-lexical-form`), datatype and language tag;
  unlike the SPARQL runner, numbers are not compared by value, since both
  graphs are parsed data. The Turtle keywords `true` and `false`, which
  Ariadne stores as bare `T` and `NIL`, count as
  `"true"^^xsd:boolean` and `"false"^^xsd:boolean`. Each action file is
  parsed with its retrieval IRI as base IRI, as the suite's README says:
  `http://www.w3.org/2013/TurtleTests/` plus the file name.
  Result: 132/132, with no known failures
  (`*w3c-turtle-eval-known-failures*` in `tests/suite-w3c-turtle.lisp` is
  empty). The test prints `W3C Turtle evaluation: N/132 passed` and, for a
  failing test, the missing and extra triples.
- Export round trip (`w3c-turtle-export-round-trip`): each of the 209
  syntax files above is imported (with its retrieval IRI as base),
  written with `export-turtle` and read back with `import-turtle`, and
  written with `export-ntriples` and read back with `import-ntriples`;
  the result must be isomorphic to the imported graph, compared as in the
  evaluation tests. Result: 209/209 for both exporters, with no
  exceptions (`*w3c-turtle-export-round-trip-exceptions*` is empty). The
  test prints `W3C Turtle export round trip (export-turtle): N/209` and
  the same for `export-ntriples`. Before the export fixes in the
  changelog, 174 of the 209 files survived `export-turtle`; the
  N-Triples round trip passed although `export-ntriples` wrote blank-node
  objects as `<_:x>`, because `import-ntriples` reads `<_:x>` back as the
  same blank node. The test also found that `import-turtle` read a number
  starting with a dot (`.1`, in `turtle-syntax-number-05`) as a bare
  string; it is a decimal now.

Measured on the code before the fixes (commit 6e89eb0, reading the
manifest with the directory as base IRI), 105 of the 132 tests passed. The
bugs the comparison found are fixed (see the changelog):

- The N-Triples importer did not replace `\u` and `\U` escapes in IRIs and
  literals, or `\b`, `\f` and `\'` in literals, so the expected graphs
  themselves were wrong (18 of the 27 failures, e.g. the
  `LITERAL*_boundaries`, `localName_with_*` and `turtle-subm-16` tests).
- Turtle import did not replace `\u` and `\U` escapes in IRIs
  (`IRI_with_four_digit_numeric_escape`, `IRI_with_eight_digit_numeric_escape`).
- Escaped characters in prefixed names (`p:o\#x`, `\~`, `\.`) kept their
  backslash (`reserved_escaped_localName`, `number_sign_following_*`).
- Relative IRIs were appended to the base IRI instead of resolved as RFC
  3986 says, and `@base` / `BASE` and prefix IRIs were not resolved
  against the base in scope (`turtle-subm-01`, `turtle-subm-27`).
- A `#` right after a prefixed name became part of the name instead of
  starting a comment (`comment_following_PNAME_NS`,
  `comment_following_localName`).

What the suite does not check: Ariadne lowercases language tags on import
(on both sides of the comparison), and it stores `xsd:double` and
`xsd:decimal` values as single floats (double floats when too large for a
single float). The lexical form is kept, and SPARQL and SHACL compute
with the exact value it writes (see Numeric precision in the SPARQL 1.1
Query section). The expected graph is built by Ariadne's own N-Triples importer,
which shares code with the Turtle importer: both unescape strings and
IRIs with the same function (`turtle-unescape`) and convert typed literals with
`convert-typed-literal`, and a canonical lexical form is printed from the
parsed value on both sides. A bug in that shared code gives the same
wrong term on both sides, and the comparison can't see it.
