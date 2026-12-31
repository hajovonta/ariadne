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
that numeric and boolean literals are compared by value (Ariadne keeps the
value, not the lexical form).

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
  (Ariadne keeps values: `"01"^^xsd:integer` comes back as `1`).
- Variable names are compared case-insensitively (Ariadne upcases them,
  so `?x` and `?X` are the same variable, which SPARQL does not allow).
- Whole test suites are not run (below).

Known gaps found outside the test suite: a double written in a query
(`2e0`) is read as a decimal; `"1"^^xsd:boolean` is stored as false
(SHACL's `sh:uniqueLang` test needs it kept apart from `"true"`, which
Ariadne can't do because it stores values, not lexical forms).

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

Result: **470/481**. All 11 failures depend on things Ariadne doesn't
store, because it keeps literal values instead of lexical forms:

- Non-canonical lexical forms: `"01"^^xsd:integer` and `"1"^^xsd:integer`
  are the same term in Ariadne (and so are `"1.0"` and `"1.0e0"` as
  doubles), so pattern matching, sameTerm, STR and DISTINCT treat them as
  one: open-eq-01, str-1, str-2, sameTerm-simple / -eq / -not-eq,
  Equality 1-1 / 1-2 (graph), Numbers: Distinct, All: Distinct.
- `"1"^^xsd:boolean` is stored as false: Equality with bool.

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
- Literal lexical forms are not kept, as for queries: an update that
  copies `"01"^^xsd:integer` stores `1`. No update test depends on this.

## SHACL

`run-shacl-w3c.lisp` and `run-shacl-sparql.lisp` run the W3C SHACL test
suite (`test-data/shacl/data-shapes/data-shapes-test-suite/tests/`). They
check that the validation result has the expected `sh:conforms` value (or
that an `sht:Failure` test signals an error). The test suite calls this
**partial compliance**. **Full compliance** requires the whole validation
report (focus nodes, paths, values, source shapes, constraint components)
to be isomorphic to the expected report; that is not compared yet.

| Suite | `sh:conforms` matches |
|-------|-----------------------|
| SHACL Core | 98/98 |
| SHACL-SPARQL | 23/23 |

`ariadne-shacl-earl.ttl`, generated by `generate-earl.lisp`, records these
tests as `earl:passed`; the test suite reserves `earl:passed` for full
compliance and `sht:partial` for partial.

## Turtle

The `:w3c-turtle` suite parses the files of the W3C Turtle test suite
(`test-data/w3c-turtle/TurtleTests/`): all 209 positive files parse and all
82 negative files are rejected. For the evaluation tests it does not yet
compare the parsed triples with the expected N-Triples output.
