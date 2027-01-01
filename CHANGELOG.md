# Changelog

All notable changes to this project are documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project uses [Semantic Versioning](https://semver.org/). This file
starts from 2026-12-29; changes before that are only in the git history
(`git log`).

## [Unreleased]

### Conformance figures corrected

- The README, ROADMAP and docs claimed "full conformance: 328/328 (100%)"
  for the W3C SPARQL 1.1 query test suite. `run-sparql-w3c.lisp` counted
  only how many rows a SELECT returned and how many triples a CONSTRUCT
  returned, not what they contained. The runner now compares full
  results (solutions as RDF terms, blank nodes up to renaming, CONSTRUCT
  graphs up to isomorphism), and 262 of the 328 tests passed (the same
  262 on v0.1.0). With the fixes below, all 328 pass; the failures were
  bugs fixed in Ariadne, not changes to the tests. `docs/conformance.md`
  says what the runner checks and what it doesn't (e.g. suites that
  aren't run). The runner also checks that ORDER BY results come in the
  expected order (9 tests, where the sort keys are projected variables).
- The W3C SPARQL 1.0 query suite is now run too (`--suite sparql10`):
  481/481. Before literals kept their lexical forms (see Changed) it was
  470/481: the 11 failures needed `"01"^^xsd:integer` kept apart from
  `1`, and `"1"^^xsd:boolean` was stored as false. The runner now builds
  Ariadne's literals from the lexical form they were written with; it
  still compares numbers and booleans by value, because the expected
  results write them in other forms (`0.0` for the data's `0E1`).
- The W3C SPARQL 1.1 Update tests are now run too (`--suite update`;
  `--suite all` now runs the SPARQL 1.1 query, SPARQL 1.0 query and
  Update suites): 157/157, of which 94 are evaluation tests and 63 syntax
  tests. An evaluation test passes when the default graph and the named
  graphs after the request are isomorphic to the expected ones. The
  runner counts a missing named graph as empty, and no test expects a
  request to fail or loads a real document, so graph existence after
  `CREATE` / `DROP`, errors without `SILENT` and `LOAD` of files are
  checked only by the fiveam suite `:sparql-update-11`. Details in
  `docs/conformance.md`.
- SHACL: the runners checked only that `sh:conforms` is correct, which
  the W3C SHACL test suite calls partial compliance, and the docs claimed
  "100% conformance". The runners now also check full compliance: the
  validation report, built with the new `shacl-report-graph`, must match
  the test's expected report in focus nodes, paths, values, severities,
  source shapes, source constraint components and source constraints
  (the triples the test suite names; `docs/conformance.md` describes the
  comparison). Before the fixes below, full compliance was 4/98 for SHACL
  Core and 7/23 for SHACL-SPARQL; the tests that passed were those that
  expect no results and the `sht:Failure` tests. With the fixes it is
  98/98 and 23/23, and partial compliance stays 98/98 and 23/23. The
  last test to pass, `core/property/or-datatypes-001`, needed an
  ill-formed literal kept: its data has `"none"^^xsd:boolean`, which the
  Turtle importer stored as false, so Ariadne saw a well-formed boolean
  and reported no result. Since literals keep their lexical forms, it is
  kept as the ill-typed literal `"none"`. The comparison of reports
  (`tests/shacl-report-compare.lisp`) now also tells literals written in
  different lexical forms apart, so `"01"^^xsd:integer` no longer
  matches an expected `1`.
  The runners print both figures per category, a `FULL-FAIL` line with
  the difference for each test that passes only partially, and a line
  `=== TOTAL <suite>: partial P/N, full F/N ===`.
- `ariadne-shacl-earl.ttl` recorded every SHACL test as `earl:passed`,
  although the test suite reserves `earl:passed` for full compliance.
  `generate-earl.lisp` now writes `earl:passed` for full compliance (121
  tests), `sht:partial` when only `sh:conforms` matches (0 tests; 1
  before `core/property/or-datatypes-001` passed) and `earl:failed`
  otherwise (0 tests). A test that signalled an unexpected
  error used to be written as `earl:passed` too; it is now
  `earl:failed`. The file has been regenerated.
- `docs/api-reference.md` and `docs/query-language.md` still gave 97/98
  for full compliance on SHACL Core. It is 98/98, as
  `docs/conformance.md` says; both now say so.
- Turtle: the W3C syntax tests were run (209/209 positive, 82/82
  negative), but the 132 evaluation tests only had to parse; the parsed
  triples were not compared with the expected N-Triples. They are now
  compared (see Added): 105/132 passed on the code before the fixes below,
  and 132/132 pass with them. 18 of the 27 failures came from the
  N-Triples importer, which built wrong expected graphs; the other 9 were
  Turtle import bugs. The syntax figures stay 209/209 and 82/82.

### Added

- Export round-trip tests. The fiveam test `w3c-turtle-export-round-trip`
  (suite `:w3c-turtle`) imports each of the 209 files of the W3C Turtle
  `rdft:TestTurtleEval` and `rdft:TestTurtlePositiveSyntax` entries,
  writes it with `export-turtle` and with `export-ntriples`, reads the
  output back with `import-turtle` and `import-ntriples`, and checks that
  the result is isomorphic to the imported graph; it prints `W3C Turtle
  export round trip (export-turtle): N/209` and the same for
  `export-ntriples` (209/209 for both). The test
  `shacl-w3c-report-export-round-trip` (suite `:shacl-w3c`) does the same
  with `export-turtle` for the validation report graph of each of the 114
  W3C SHACL Core and SHACL-SPARQL tests that are not `sht:Failure` tests
  (114/114). The `:turtle-export` suite has a test for each export bug
  fixed below, each checking that the output imports without error into
  an isomorphic graph.

- The fiveam suite `:w3c-turtle` runs the W3C Turtle evaluation tests
  (new test `w3c-turtle-evaluation`): for each of the 132
  `rdft:TestTurtleEval` entries of the suite's manifest, the graph
  `import-turtle` builds from the action file, with the file's retrieval
  IRI as base IRI, must be isomorphic to the graph of the expected
  N-Triples file (blank nodes up to renaming, literals compared by lexical
  form, datatype and language tag). It prints `W3C Turtle evaluation:
  N/132 passed` and the missing and extra triples of a failing test, and
  has an (empty) known-failure list, `*w3c-turtle-eval-known-failures*`.
  The syntax tests now take their files from the manifest too (the same
  209 and 82 files the file names selected before) and check the counts.
- New exported function `shacl-report-graph`, `(shacl-report-graph g
  report)`: returns a new graph that holds REPORT, the result of
  `(shacl-validate g)`, as a SHACL validation report (SHACL 3.6), with a
  `sh:ValidationReport` node, `sh:conforms` and one `sh:ValidationResult`
  per result plist (`sh:focusNode`, `sh:resultPath`, `sh:value`,
  `sh:resultSeverity`, `sh:sourceShape`, `sh:resultMessage`,
  `sh:sourceConstraintComponent`, `sh:sourceConstraint`). A blank-node
  result path is copied from G with only the triples that form the path.
  `shacl-validate` still returns a plist. A `:value` that is the boolean
  false is NIL, so it is not written as `sh:value`.
- SHACL result plists have new keys after the six existing ones, which
  keep their order: `:source-constraint-component` on every result (the
  constraint component IRI, e.g. `sh:MinCountConstraintComponent`,
  `sh:SPARQLConstraintComponent` for `sh:sparql`, or the IRI of a custom
  `sh:ConstraintComponent`); `:source-constraint` on results of
  `sh:sparql` constraints (the `sh:sparql` node); and `:result-messages`
  when `sh:message` applies (all its literals, with their language tags).
  Code that reads results with `getf` is not affected; code that compares
  whole result plists will see the extra keys.
- The W3C SHACL harness function `run-shacl-w3c-test` (test system,
  `tests/suite-shacl-w3c.lisp`) returns two more values, full-p and a
  reason text, after its first three. On an error it now returns
  `(values nil :error :error nil "error: ...")` instead of hiding the
  condition. The new fiveam test `shacl-w3c-full-compliance` checks
  partial compliance on all 121 tests and full compliance on all but the
  known failure.
- New exported condition class `shacl-ill-formed-shape-warning`, a
  subclass of `warning`, with the readers
  `shacl-ill-formed-shape-warning-shape`,
  `shacl-ill-formed-shape-warning-constraint` and
  `shacl-ill-formed-shape-warning-reason`. `shacl-validate` signals it
  for a `sh:sparql` node without `sh:select`, for example one with only
  `sh:ask`, once per constraint node and call. SHACL 5.1 defines
  SPARQL-based constraints by exactly one `sh:select`, so such a node is
  ill-formed; it gives no results, as before, but used to be ignored
  without a word. Validation goes on after the warning; code that
  treats warnings as errors sees it.
- New exported condition class `shacl-failure`, a subclass of `error`,
  with the readers `shacl-failure-shape`, `shacl-failure-constraint`,
  `shacl-failure-focus-node`, `shacl-failure-reason` and
  `shacl-failure-cause`. `shacl-validate` signals it for a failure
  (SHACL 3.6.1): an `sh:sparql` query with a `?failure true` solution,
  with a feature SHACL forbids (`MINUS`, `VALUES`, an update operation,
  `BIND` to a pre-bound variable ...) or that signals an error, and a
  validator query of a custom constraint component that signals an error
  or binds `$value`, `$this` or `$PATH` with `BIND`, and a query of
  either kind that uses `$PATH` on a property shape whose `sh:path` is
  not a well-formed path. These cases
  signalled a `simple-error` before (or passed, see Changed); the
  message texts are kept in the reason, so code that handles `error`
  still catches them.

### Changed

- **SPARQL queries with syntax errors that were accepted now signal an
  error.** The parser accepted queries it could only partly read and ran
  the part it had read: `ASK { FILTER (` was true, `SELECT ?x WHERE {`
  gave a row, and a `}` after the end of the query, a `GROUP BY` or
  `HAVING` without a condition, or any other token after the query was
  ignored. `sparql`, `sparql-update` and `parse-sparql-update` now signal
  an error for a `(`, `[` or `{` that is not closed, a query that ends
  inside a pattern or an expression, a token after the end of the query,
  `GROUP BY`, `ORDER BY` or `HAVING` without a condition, `LIMIT` or
  `OFFSET` without an unsigned integer, solution modifiers out of order
  or repeated, `BIND` without `AS` and a variable, `FILTER ()`, an
  operator without its second operand, function arguments or an `IN`
  list without commas, a `GROUP_CONCAT` separator that is not
  `SEPARATOR = "..."`, `VALUES` data that is not an IRI, literal or
  `UNDEF`, `SELECT` without a variable, `(expression AS ?var)` with more
  than one token after `AS`, and a subquery followed by other patterns in
  its group. A SHACL `sh:sparql` constraint or validator whose query has
  such an error now signals `shacl-failure` instead of conforming. The
  W3C syntax tests pass as before (328/328, 481/481, 157/157).

- **SPARQL variable names that differ only in case are two variables.**
  SPARQL variable names are case-sensitive (SPARQL 1.1, 19.8), but the
  parser upcased every name, so `?x` and `?X` in one query were one
  variable. A variable is still bound to its upcased symbol (`?x` to
  `?X`, the symbol the Lisp reader makes of `'?x`), so queries that spell
  each name in one way bind the same keys as before. When a query, with
  its subqueries and all operations of an Update request, spells a name
  in two ways that differ only in case, the spelling in upper case keeps
  the upcased symbol and every other spelling gets a symbol written as in
  the query: `SELECT ?x ?X WHERE { <s> <p> ?x . <s> <q> ?X }` returns
  both values under `|?x|` and `?X`, where it returned no rows. SERVICE
  query text and `{?x}` / `{?X}` in SHACL messages keep the two apart.
  `?x` and `$x` are still one variable.

- **`ASK` and `CONSTRUCT` evaluate their solution modifiers, and
  `CONSTRUCT` its FILTERs.** `LIMIT`, `OFFSET`, `ORDER BY`, `GROUP BY`,
  `HAVING` and `VALUES` after the WHERE clause of `ASK` and `CONSTRUCT`
  were ignored (`CONSTRUCT ... LIMIT 1` returned every triple, `ASK { ?s
  ?p ?o } VALUES ?s { <nobody> }` was true), and a `FILTER` in the WHERE
  clause of `CONSTRUCT { ... } WHERE { ... }` was dropped. They now
  apply as in `SELECT *`. `DESCRIBE` parses its WHERE clause and
  solution modifiers and describes its first resource, as before.

- **Saved graphs and transaction logs with RDF literals lose their
  literals in earlier versions.** `save-graph` and the transaction log
  now write a triple whose object is an RDF literal (or a NaN) as a
  longer entry (see Fixed). The `load-graph` of earlier versions loads
  such a file without an error but keeps only the value of each literal
  entry: `"01"^^xsd:integer` becomes the Lisp integer 1, `"chat"@fr`
  the plain string `"chat"`, `2.5` of type `xsd:decimal` the bare float
  2.5, and a NaN becomes `NIL`. Datatypes, language tags and lexical
  forms are lost. The `replay-txlog` of earlier versions signals an
  error on such a log, as each entry has more elements than it expects.
  Open files with literals that this version wrote only with this
  version or a later one. Files without literals are written as before
  and load in every version.

- **`import-ntriples` and `import-ntriples-file` fire triggers and
  graph events and write the transaction log.** They added their
  triples without the work `add-triple` does after adding a triple, so
  `on-match` triggers and `:add` callbacks of `on-graph-event` did not
  run for them and the triples were missing from the transaction log
  (`start-txlog`), which then no longer replayed to the graph. The other
  importers add their triples with `add-triple` and were not affected.
  Now each triple new to the graph fires the triggers and events and is
  logged, as with `add-triple`; a triple the graph already has does
  neither. Code that bulk-loads N-Triples into a graph with triggers,
  event hooks or an active transaction log sees the callbacks run and
  the log grow during the import. A graph without any of them is loaded
  about as fast as before: 200 000 triples took 6.5 to 6.6 s, against
  6.9 to 7.0 s before, in two pairs of interleaved runs.
- **`clear-graph` removes the named graphs.** `clear-graph` left the
  named graph lists behind (the documentation said named graph
  associations are preserved), so `get-quads :graph` and `named-graphs`
  still returned the removed triples and graph names. Now the named
  graphs go with the triples (see Fixed).

- **`export-json-ld` writes literals as JSON-LD value objects and
  writes every value.** An `rdf-literal` was handed to the JSON writer
  as a Lisp structure, which wrote it as
  `{"value": ..., "datatype": ..., "language": ..., "lexical": ...}`, a
  shape JSON-LD does not define. It is now a value object with its
  lexical form: `{"@value": "hi", "@language": "en"}`,
  `{"@value": "s"}` for an `xsd:string` literal and
  `{"@value": "01", "@type": "...#integer"}` for other datatypes. A
  predicate with several values of one subject, and a subject with
  several `rdf:type`s, kept only one of them (the others were
  overwritten); such a key now has a JSON array of all values. A key
  with one value still has that value, not an array. A blank node object
  is now `{"@id": "_:x"}` instead of the bare string `"_:x"`, which
  JSON-LD reads as a string; `import-json-ld` reads both. Bare Lisp
  strings, numbers and booleans and IRI strings (`{"@id": ...}`) are
  written as before. Code that parses `export-json-ld` output itself
  sees the new shapes.
- **`clear-graph` and `import-ntriples` take the graph lock.**
  `import-ntriples` and `import-ntriples-file` added their triples
  without the graph's lock, and `clear-graph` emptied the indexes
  without it, so either one running while another thread called
  `add-triple` or `remove-triple` on the same graph could leave the
  indexes inconsistent (a triple in one index and not another, or a
  wrong `triple-count`) or signal "Unsafe concurrent operations" from
  SBCL. Now `clear-graph` holds the lock while it empties the graph and
  the N-Triples import holds it for each triple it adds. An event or
  trigger callback can still call `clear-graph` on its own graph: when
  the current thread already holds the lock, `clear-graph` does not
  take it again.
- **The importers give each document its own blank nodes.** A blank
  node label written in the document (`_:x` in Turtle, N-Triples and
  N-Quads, `rdf:nodeID="x"` in RDF/XML, a `"_:x"` string as an `@id` or
  a value in JSON-LD) was always stored as written, so
  the same label in two imports into one graph named one node and the
  two documents' triples about it were merged. RDF gives every document
  its own blank nodes. Now a written label is kept as written when the
  graph does not have a node with that label yet, as before; when the
  graph already has one, the label names a fresh node (`_:anonN` in
  Turtle, N-Triples, N-Quads and JSON-LD, `_:rdfxmlN` in RDF/XML)
  throughout that document. This applies to `import-turtle`,
  `import-rdf-xml`, `import-ntriples`, `import-ntriples-file`,
  `import-nquads`, `stream-import-ntriples`, `stream-import-nquads` and
  `import-json-ld`; the streaming functions keep one label mapping for
  the whole file. `export-json-ld` writes blank nodes with their `_:`
  labels, so importing one `export-json-ld` output twice into a graph
  now gives two copies of its blank nodes instead of one. The numbers of
  the fresh labels one import makes keep growing also when `clear-graph`
  runs on the graph during the import, so the import never gives two of
  its nodes the same label. Loading one
  document into a new graph gives the same labels as before. Code that
  imports several documents which are meant to share blank nodes by
  label can pass the new keyword `:reuse-bnode-labels t` to any of these
  functions to get the old behaviour. This includes code that splits one
  document into chunks and imports them one after another:
  `(import-turtle g "<s> <p> _:n .")` followed by
  `(import-turtle g "_:n <q> 1 .")` now gives two blank nodes (`_:n` and
  `_:anon1`) unless the second call passes `:reuse-bnode-labels t`. As a
  result, `docker-entrypoint.lisp`, which loads every `/data/*.ttl` and
  `/data/*.nt` file into one graph, no longer merges blank nodes of
  separate files that use the same label.

- **Imports into one graph run one after another.** Every importer
  above holds a lock of the target graph for the whole import, so the
  documents that concurrent threads import into one graph keep their
  blank nodes apart. Before, two threads could both find a label new to
  the graph and merge their nodes. Threads importing into one graph now
  wait for each other; imports into different graphs still run in
  parallel, and `add-triple` does not take this lock. `import-ntriples`
  and `import-ntriples-file`, which add triples without the graph's
  lock, are no longer run at the same time on one graph by two threads.

- **`export-turtle` output looks different.** The output is now
  deterministic: `@prefix` lines are sorted and only the prefixes the
  output uses are declared, subjects are sorted (IRIs before blank
  nodes), `rdf:type` comes first as `a`, and the other predicates and
  the objects are sorted. A blank node that is the object of exactly one
  triple is written in place as `[ ... ]` (or `[]`), and a well-formed
  RDF collection as `( ... )`, instead of as a separate labelled subject.
  Other blank nodes keep their labels when these are valid Turtle labels.
  The SHACL namespace gets the prefix `sh`. A bare string in object
  position that starts with an IRI scheme and has no whitespace, control
  character or other character IRIREF does not allow, such as `urn:x:y`
  or `mailto:a@example.org`, is now written as an IRI (`<urn:x:y>`)
  instead of as a string literal; a bare string without a scheme, such as
  `"Alice"`, or with such a character, such as `"ID:<1>"` or
  `"C:\\temp"`, is written as a string literal, and a string starting
  with `_:` is a blank node. This changes the kind of some terms on a
  Turtle round trip: earlier versions wrote every string with `://` as
  an IRI, also with such a character, so `http://example.org/a|b` and
  `http://example.org/{x}` were written as `ex:a|b` and `ex:{x}` and read
  back as IRIs. They are not valid IRIs; they are now written as string
  literals and read back as `xsd:string` literals, while
  `export-ntriples` still writes them as IRIs with the characters
  escaped (`<http://example.org/a\u007Cb>`). A bare double float is now
  an `xsd:double` in both `export-turtle` and `export-ntriples` (it was
  an `xsd:decimal` in N-Triples), the datatype SPARQL `DATATYPE` gives
  it.

- **Literals keep a lexical form that is not the canonical one, and are
  then distinct RDF terms.** `rdf-literal` has a new slot, read with the
  new exported accessor `rdf-literal-lexical`, and `intern-literal` a new
  optional fourth argument LEXICAL: `(intern-literal value datatype
  &optional language lexical)`. LEXICAL is kept only when it differs from
  the form Ariadne prints for VALUE. The importers (Turtle, N-Triples,
  N-Quads, RDF/XML) and the SPARQL parser (typed literals and numbers in
  queries and updates, `STRDT`) pass the lexical form. A literal written
  in its canonical form (`1`, `"1"^^xsd:integer`, `1.5`, `true`,
  `"abc"`) is the same EQ object as before, with `rdf-literal-lexical`
  NIL, so `(intern-literal 1 +xsd-integer+)` still finds it with
  `get-triples`. A literal written in another form (`"01"^^xsd:integer`,
  `+1`, `1.0e0`, `1.50`, `"1"^^xsd:boolean`, or a decimal with more
  significant digits than a single float holds, such as `1234567.25`)
  has the same value as before, but it is another term: `get-triples
  :object (intern-literal 1 +xsd-integer+)` doesn't find
  `"01"^^xsd:integer`, a SPARQL pattern with `1` doesn't match it (`01`
  or `"01"^^xsd:integer` does), `sameTerm` with `1` is false,
  `DISTINCT` and `GROUP BY` keep the two apart, and joins between
  groups, OPTIONAL, MINUS, VALUES and EXISTS don't join it with `1` (see
  Fixed for joins of other literals). `=`, `<` and ORDER BY
  still compare values, so `"01"^^xsd:integer = 1` is true. A number in
  a query keeps its form the same way, so `1234567.25` in a query is the
  literal written `1234567.25`: it matches that number in Turtle data,
  but no longer a literal made from the Lisp float,
  `(intern-literal 1234567.25 +xsd-decimal+)`, which prints as
  `1234567.3` (a query with `1234567.3`, or `FILTER(?v = 1234567.25)`,
  finds it).
- **Where a literal is written out, the kept lexical form is used.**
  SPARQL `STR` and `GROUP_CONCAT`, N-Triples and Turtle export,
  `sh:pattern`, `sh:minLength` and `sh:maxLength`, and the rows of the web
  server's `/sparql` JSON give `01` for `"01"^^xsd:integer` (they gave
  `1`), and `1234567.25` for that decimal (it was `1234567.3`). The new
  exported function `(literal-lexical-form x)` returns the kept form, or
  else the form Ariadne prints for the value (also for a bare T, NIL,
  number or string). `print-object` shows a kept form as `#<rdf-literal 1
  (lexical "01")^^...>`; `princ` of a literal still prints its value.
- **Typed literals whose lexical form is not in the XSD lexical space are
  ill-typed: their value is the lexical string.** `xsd:boolean` accepts
  `true`, `false`, `1` and `0`: `"1"^^xsd:boolean` now has the value T
  (it was false) and `"0"^^xsd:boolean` the value NIL, both with the kept
  lexical form, and any other form (`"none"`, `"yes"`, `"TRUE"`) keeps
  its string as value (it was false). `xsd:decimal`, `xsd:float` and
  `xsd:double` values are read as numbers only when they have an XSD
  lexical form (digits, an optional sign, point and, for float and
  double, exponent): `"1/2"^^xsd:decimal` was the Lisp ratio 1/2 and
  `"1.5d0"^^xsd:double` a Lisp double, both are now ill-typed strings.
  RDF/XML typed literals are converted as Turtle's are: `"12abc"` as
  `xsd:integer` was 12, a boolean `TRUE` was true and `1` was false. In
  SPARQL an ill-typed boolean is not a boolean: `=` with it is a type
  error, a cast of it fails, and its effective boolean value is false, as
  when it was stored as false.
- **SHACL: the boolean parameters `sh:uniqueLang`, `sh:deactivated`,
  `sh:closed`, `sh:optional` and `sh:qualifiedValueShapesDisjoint` are on
  only for the literal `true`** (or a bare T, or a string value `"true"`,
  as before). `"1"^^xsd:boolean` has the value true, but SHACL requires
  true itself (W3C test `uniqueLang-002`), so it doesn't turn them on.
- **SPARQL: `DATATYPE` of a bare Lisp single float or ratio is
  `xsd:decimal`** (it was `xsd:double`), as arithmetic and the N-Triples
  export already took it. This is the value of a decimal written in a
  query (`2.0`) and of a Lisp float added with `add-triple`. A Lisp
  double float is still `xsd:double`.
- **SHACL: `sh:datatype` compares the datatype of a bare Lisp value
  exactly.** A value added with `add-triple` as a bare Lisp number was
  matched against the datatype IRI by substring: a datatype whose IRI
  contains `integer` (in XSD only `xsd:integer`) took any integer, and
  one whose IRI contains `decimal`, `float` or `double` took any number.
  A timestamp matched every IRI containing `dateTime`. A bare value now
  has the one datatype SPARQL `DATATYPE` gives it and the exporters
  write for it, compared exactly as for `rdf-literal`s (SHACL 4.1.2): an
  integer is `xsd:integer`, a double float `xsd:double`, a single float
  or ratio `xsd:decimal` (an infinite or NaN float `xsd:double`), T and
  NIL `xsd:boolean`, a local-time timestamp `xsd:dateTime`. This changes
  validation outcomes: a bare integer now fails `sh:datatype
  xsd:decimal`, `xsd:float` and `xsd:double` (before: passed; derived
  integer types such as `xsd:positiveInteger` failed before and still
  fail); a bare single float or ratio fails `xsd:float` and `xsd:double`
  (before: passed); a bare double float fails `xsd:decimal` and
  `xsd:float` (before: passed); a bare timestamp fails
  `xsd:dateTimeStamp` (before: passed). For numbers, these are the
  results the same data already gave after `export-ntriples` or
  `export-turtle` and re-import. To keep a value matching another
  datatype, add it as a typed literal, for example `(intern-literal 5
  "http://www.w3.org/2001/XMLSchema#positiveInteger")` or
  `(intern-literal 1.5 +xsd-double+)`.
- **SHACL: a validator query that signals an error is a failure, not a
  pass.** A SELECT or ASK validator of a custom constraint component
  whose query signalled an error (a malformed triple pattern such as
  `?x ex:p{2} ?y`, a SELECT variable that is not in GROUP BY) counted as
  passed: the SELECT gave no solutions, the ASK was taken as true, and
  the shape conformed. SHACL 3.6.1 says such an error is a failure that
  must be reported. `shacl-validate` now signals a `shacl-failure` with
  the query's error as `shacl-failure-cause`, so validation that
  returned a conforming report for such shapes now signals. An error of
  an `sh:sparql` query already signalled; it is now a `shacl-failure`
  too.
- **SHACL: `sh:flags` other than `i` are applied, and an unknown flag
  signals.** Before, a flag character other than `i` was ignored. Now
  `sh:flags "u"` (any character other than `s`, `m`, `i`, `x`, `q`)
  signals an error when the pattern is used, as SPARQL `REGEX` does,
  where the shape used to validate as if the flag were not there. See
  Fixed for the flags that now work.

- **`sparql-update` runs all of SPARQL 1.1 Update.** It used to match
  the start of the string against `INSERT DATA`, `DELETE DATA` and
  `DELETE WHERE` and signal "Unsupported SPARQL UPDATE operation" for
  anything else. It now parses the request with the SPARQL 1.1 grammar
  and runs every operation: `INSERT DATA`, `DELETE DATA`, `DELETE WHERE`,
  `DELETE` / `INSERT` ... `WHERE` (with `WITH`, `USING`, `USING NAMED`
  and `GRAPH` in templates), `LOAD`, `CLEAR`, `DROP`, `CREATE`, `ADD`,
  `MOVE` and `COPY`, with `SILENT`. A request may hold several
  operations separated by `;`, with `BASE` and `PREFIX` before any of
  them. Every triple a request removes, also by `CLEAR`, `DROP`, `COPY`
  and `MOVE`, is written to the transaction log (`start-txlog`) and fires
  the `:remove` graph events, as with `remove-triple`, and the operations
  work on a `partitioned-graph`. All removals are logged before the
  events fire, so a `:remove` callback that signals an error does not
  leave the log out of step with the graph. See
  `docs/api/sparql-update.md`.
- **`sparql-update` takes named graphs and returns them.** The new
  signature is `(sparql-update graph update-string &optional
  named-graphs)` and it returns `(values count named-graphs)`.
  NAMED-GRAPHS is an alist `(iri . graph)`, as `sparql-via-algebra`
  takes it; graphs in it are changed in place, graphs the request creates
  are added to a copy of the list, and `DROP` / `MOVE` remove entries
  (the removed graph object keeps its triples, so code that still holds
  it is not affected). `ADD`, `COPY` and `MOVE` between two names of one
  graph object (or DEFAULT and a name for it) do nothing. Callers that
  use named graphs must keep the second value. Calls with two arguments
  work as before.
- **The count `sparql-update` returns is the number of triples actually
  added plus actually removed.** It was the number of triples written in
  the request, so `INSERT DATA` of a triple that was already there, or
  `DELETE DATA` of one that wasn't, counted 1 and now counts 0. `CLEAR`,
  `DROP`, `COPY` and `MOVE` count the triples they remove and add. The
  HTTP `/update` endpoint reports this count as `mutationCount`.
- **Update data is read as in a query**, so some requests store
  different triples than before: `a` is `rdf:type` (it was stored as the
  predicate IRI `"a"`), numbers are typed literals (they were an error),
  `true` / `false` are stored as `T` / NIL as `import-turtle` stores them
  (they were the IRIs `"true"` / `"false"`), `;` and `,` lists work, and
  `GRAPH <g> { ... }` blocks write to the named graph `<g>`. A `[]` or
  `_:x` in `INSERT DATA` becomes a new blank node, one per label per
  request (the label was stored as written). Triples that are not RDF (a
  literal subject, a literal or blank node predicate) are skipped.
- **Invalid update requests signal an error before anything is
  changed.** The old matching accepted, or applied part of, requests with
  variables in `INSERT DATA` / `DELETE DATA`, blank nodes in
  `DELETE DATA`, `DELETE WHERE` or `DELETE` templates, a `GRAPH` inside a
  `GRAPH`, two operations without `;` between them, or an `INSERT DATA`
  blank node label used again in another operation. The whole request is
  now parsed first. When a later operation fails at run time (e.g.
  `DROP` of a graph that doesn't exist, without `SILENT`), the error ends
  the request and the earlier operations stay applied; there is no
  rollback.
- New exported function `parse-sparql-update`: parses an Update request
  into a list of operations without running it.
- New exported special variable `*sparql-update-load-schemes*`, the IRI
  schemes `LOAD` may read. The default is NIL, so `LOAD` stays an error
  (as it was before this release; `LOAD SILENT` does nothing) until the
  caller allows schemes, e.g. `(let ((*sparql-update-load-schemes*
  '("file" "https"))) ...)`. LOAD knows `file`, `http` and `https`. It is
  off by default because with `file` an update string can read any local
  file the process can read, and with `http(s)` make it send requests.
- New exported special variable `*sparql-update-load-timeout*`: the
  seconds an `http:` / `https:` LOAD may take to connect and then to
  download the document (default 30, NIL for no limit; the download
  limit needs SBCL). The document is decoded with the charset of its
  Content-Type (`utf8` is taken as UTF-8), or as UTF-8 without one.
- The HTTP `/update` endpoint accepts the new operations on the server's
  graph, so a client can now run e.g. `CLEAR DEFAULT` or `DROP ALL` to
  empty it, or `DELETE` / `INSERT` ... `WHERE`. The endpoint has no named
  graphs, so a request with an operation that names a graph (`GRAPH` in
  data or templates, `WITH`, `USING`, `CREATE`, `CLEAR` / `DROP GRAPH`,
  `ADD` / `COPY` / `MOVE` with a graph IRI, `LOAD ... INTO`) is refused
  as a whole, with nothing changed; otherwise e.g. `MOVE DEFAULT TO <g>`
  would empty the server's graph into a graph that is thrown away.
  `LOAD` without `SILENT` is refused too. `SERVICE` in a `WHERE` clause
  sends its query as on `/sparql`. An operation that fails while the
  request runs leaves the earlier ones applied, and the error message
  says so.
- **The SPARQL parser rejects invalid queries it used to accept**
  (grammar of SPARQL 1.1 §19): triples not separated by `.`
  (`?s ?p ?o ?s2 ?p2 ?o2`), SELECT or CONSTRUCT without a `{ }` clause,
  `FILTER ?x` without brackets, OPTIONAL / MINUS / GRAPH without `{`, a
  blank node as predicate or in an expression, `[] .` alone, and the same
  blank node label in two basic graph patterns. A query that relied on
  one of these now signals an error.
- **SPARQL `=`, `!=`, `<`, `>`, `<=`, `>=` follow the operator mapping of
  §17.3.** Numbers, strings, booleans, `xsd:dateTime` and `xsd:date` are
  compared by value; `<` on values of different kinds (e.g. a number and
  a string) is a type error, so the row is dropped (it was false, so
  `!(?x < 1)` kept it); `=` / `!=` on two different literals of a
  datatype Ariadne doesn't know is a type error; a language-tagged
  literal never equals a literal without a tag. Literals of the
  integer-derived types (`xsd:short`, `xsd:int`, ...) are numbers (they
  were compared as strings). The DSL is not affected.
- `SELECT *` from `sparql` / `sparql-via-algebra` no longer returns the
  hidden variables the parser makes for `[]`, collections and blank node
  labels.
- **SPARQL FROM / FROM NAMED now set the dataset (SPARQL 1.1 §13.2).**
  The default graph is the merge of the FROM graphs, and the named graphs
  are the FROM NAMED ones; IRIs are looked up in the named graphs passed
  to `sparql` / `sparql-via-algebra`, and one that isn't there is an
  empty graph. Before, SELECT and ASK with FROM were syntax errors, and
  `CONSTRUCT FROM <g> WHERE { ... }` added the FROM graphs to the graph
  it was called on. Queries without FROM are not affected.

- **SPARQL results: `false` is no longer NIL.** `sparql` and
  `sparql-via-algebra` return the boolean false as an `xsd:boolean`
  literal (`ariadne::*sparql-false*`, an interned `rdf-literal` whose
  value is NIL), because NIL also means "unbound" and the two couldn't be
  told apart. `true` is still `T`. Code that tested a SPARQL result with
  `(null v)` for false should test `(and (rdf-literal-p v) (null
  (rdf-literal-value v)))`. Data is not
  changed: a Turtle `false` is still stored as NIL and `get-triples`
  returns it as before; only SPARQL evaluation reads it as false. The
  s-expression DSL (`query`) is not affected by any of these changes.
- SPARQL expressions now follow SPARQL 1.1 §17 for errors: an unbound
  variable in an expression is an error, so `FILTER(?unbound > 2)` and
  `FILTER(!(?unbound > 2))` both drop the row, and `BIND(?unbound AS ?v)`
  leaves `?v` unbound (it returned the symbol `?UNBOUND`). `||` and `&&`
  use the error rules of §17.2 (`error || true` is true, `error && false`
  is false), `IF` evaluates only the chosen branch, and `COALESCE` skips
  arguments that are unbound or raise an error.
- **`sparql` now executes through `sparql-via-algebra` instead of the
  older query-DSL interpreter.** `(sparql g "SELECT ...")` is the
  documented, exported entry point for running a SPARQL query string, and
  the README/docs claim "Full W3C conformance: 328/328 tests" for it —
  but that conformance run has only ever exercised `sparql-via-algebra`,
  a separate (also exported, but undocumented as a public entry point)
  evaluator. The two had diverged: reached through the string parser,
  the old interpreter failed on any `UNION` (even a plain two-branch one)
  and on any property path inside `FILTER EXISTS` / `FILTER NOT EXISTS`,
  either erroring or silently returning wrong results. `sparql` now uses
  the evaluator that is actually tested against the W3C suite, so the
  documented W3C results apply to the function they name. (The 328/328
  figure itself was wrong; see "Conformance figures corrected" above.)

  No internal code called `sparql` (only `sparql-via-algebra`), and no
  test exercised it directly either, so this should only affect external
  callers of `(sparql g "...")` — and only by fixing previously-broken
  queries. Returned result shapes (list-of-lists, `rdf-literal` wrapper
  for typed/lang literals) are unchanged. The native s-expression query
  DSL (`(query g '(select ...))`, documented separately) is untouched.

- **SHACL: `:source-shape` of a property-shape result is the property
  shape.** SHACL 3.6.2 says `sh:sourceShape` is the shape that declares
  the constraint. Ariadne gave the node shape that refers to the property
  shape with `sh:property`, so the results of all property shapes of one
  node shape had the same `:source-shape`. Results now name the property
  shape (an IRI or a blank node); a `sh:property` nested in a property
  shape gives the nested shape. Node-level results are unchanged.
- **SHACL: `sh:severity` and `sh:message` are used.** `:result-severity`
  was always `sh:Violation`; it is now the shape's `sh:severity` (any
  IRI, `sh:Violation` when there is none). A result of any severity,
  `sh:Warning` included, makes `:conforms` NIL, as SHACL 3.6.1 says.
  Core constraints ignored `sh:message`; now `:result-message` is the
  text of the shape's first `sh:message`, and `:result-messages` lists
  all of them. Without `sh:message`, `:result-message` is Ariadne's own
  text as before. For SPARQL-based constraints the message comes from the
  `?message` binding, else the `sh:sparql` node's `sh:message`; for
  custom components from the shape, else the validator. Templates such
  as `{?value}` are not filled in.
- **SHACL: `:value` is set for node-level constraints.** SHACL says the
  value of a node-level result is the focus node; Ariadne gave NIL.
  Results of node shapes now have the focus node as `:value` (not for
  `sh:hasValue`, which has none), `sh:closed` results the object of the
  triple that isn't allowed, and `sh:sparql` results the `?value`
  binding, or the focus node for a node shape.
- **SHACL: `sh:uniqueLang` gives one result per shared language tag.**
  It gave one result per duplicate value, with that value as `:value`.
  Now each language tag that two or more values share gives one result,
  without `:value`, as the W3C tests expect.
- **SHACL: `sh:equals` gives one result per differing value.** It gave a
  single result without a value. Each value that one side has and the
  other lacks now gives a result with that `:value`. At node level,
  values of the `sh:equals` property other than the focus node now give
  results too.
- **SHACL: value nodes are a set.** A value reached twice through a path
  (e.g. a sequence path through two blank nodes that lead to the same
  node) was counted and checked twice, which affected `sh:minCount`,
  `sh:maxCount` and gave duplicate results. It is now counted and checked
  once.
- **SHACL: `sh:closed` no longer allows `rdf:type` implicitly.** Ariadne
  allowed `rdf:type` on every closed shape, so data with a type that the
  shape didn't list conformed. SHACL 4.8.1 allows only the paths of the
  shape's property shapes and `sh:ignoredProperties`. Data that relied on
  this now gives a `sh:ClosedConstraintComponent` result per `rdf:type`
  triple; add `rdf:type` to `sh:ignoredProperties` (`sh:ignoredProperties
  ( rdf:type )`) to keep the old outcome. This applies to top-level
  shapes and to shapes used in `sh:node`, `sh:or` and the like.
- **SHACL: a shape with `sh:path` is a property shape** even without
  `rdf:type sh:PropertyShape`. When such a shape has its own targets,
  only its path values are checked: node-level constraints are no longer
  also applied to the focus node, its `sh:property` shapes apply to the
  value nodes instead of the focus node, and custom constraint components
  use the property validator with `$PATH`. Custom constraint components
  on those `sh:property` shapes also run with each value node as the
  focus node; they used to run with the outer focus node.
- **SHACL: shapes without `sh:path` inside `sh:and`, `sh:or`, `sh:not`,
  `sh:xone`, `sh:node` and `sh:qualifiedValueShape` are checked like a
  top-level node shape.** Such a shape was checked with a reduced set of
  constraints: `sh:minLength`, `sh:maxLength`, `sh:languageIn`,
  `sh:equals`, `sh:disjoint` and `sh:flags` were ignored, `sh:pattern`
  skipped values that are not strings and matched blank-node labels, and
  only the first `sh:class` and `sh:node` value was checked. It now goes
  through the same checks as the focus node of a top-level node shape,
  followed by its `sh:property` shapes. More data can therefore fail a
  `sh:or`, `sh:and`, `sh:xone` or `sh:node` member than before, and fewer
  values give a `sh:not` result. `sh:sparql` constraints and custom
  constraint components in such a shape are still ignored. Like a
  top-level shape, a deactivated member shape is skipped: every value
  conforms to it (SHACL 2.1.6), so a `sh:not` of a deactivated shape now
  gives a result for each value. A deactivated `sh:xone` member counts as
  a match for every value, so a value that also conforms to another
  member now gives a result, and a value that conforms to no other member
  no longer does. Every value conforms to a deactivated
  `sh:qualifiedValueShape`, so every value counts toward
  `sh:qualifiedMinCount` and `sh:qualifiedMaxCount`, and
  `sh:qualifiedMaxCount` can now fail. Under
  `sh:qualifiedValueShapesDisjoint`, every value conforms to a deactivated
  sibling shape, so no value counts and a `sh:qualifiedMinCount` above 0
  fails. A deactivated `sh:property` shape inside a member is skipped as
  well.

### Fixed

- **`HAVING (COUNT(*))` keeps the groups it selects.** A `HAVING`
  condition that was an aggregate alone, such as `HAVING (COUNT(*))` or
  `HAVING (SUM(?x))`, or a variable or a constant, such as `HAVING
  (true)`, removed every group: the condition was wrapped in a second
  list and evaluated as a call to a function named after it, which never
  held. `HAVING COUNT(*)` without brackets, whose condition earlier
  versions ignored and this version reads, had the same fault. Such a
  condition is now filtered on its effective boolean value, as a
  `FILTER` is (SPARQL 1.1, 18.2.4.1): `HAVING (COUNT(*))` keeps every
  group with rows and `HAVING (SUM(?x))` the groups whose sum is not 0.
  Conditions with an operator, such as `HAVING (COUNT(*) > 1)`, worked
  before and are unchanged.

- **SHACL `sh:sparql` queries can use `$name` variables.** A
  `sh:sparql` query that used any `$name` other than `$this`, `$PATH`,
  `$shapesGraph` and `$currentShape`, such as `$x` for `?x` or
  `BIND(... AS $PATHX)`, signalled `shacl-failure` ("unresolved pre-bound
  variable"), also on property shapes of node shapes. In SPARQL `$x` is
  an ordinary variable and SHACL forbids only `AS ?var` for a pre-bound
  variable, so only that is rejected now, in `BIND` (also around a
  nested call such as `BIND(CONCAT(...) AS $this)`, which was not
  caught) and in SELECT expressions. Variable names are matched whole
  and case-sensitively, and `$shapesGraphX` and `$currentShapeX` are no
  longer replaced as if they were `$shapesGraph` and `$currentShape`.

- **`save-graph`/`load-graph` and the transaction log round-trip RDF
  literals.** `save-graph`, the transaction log (`start-txlog`) and
  disk-backed graphs (`open-disk-graph`, `compact-disk-graph`) wrote an
  RDF literal the way it prints, `#<rdf-literal 1 (lexical
  "01")^^http://www.w3.org/2001/XMLSchema#integer>`, which the Lisp
  reader can't read. So `load-graph`, `restore-latest-backup`,
  `replay-txlog` and `open-disk-graph` failed with "illegal sharp macro
  character" on any graph or log that held a literal, for example
  anything imported from Turtle or N-Triples. A literal is now written
  as the list of its slots, `("http://e/a" "http://e/p" 1 :DATATYPE
  "http://www.w3.org/2001/XMLSchema#integer" :LEXICAL "01")`, and read
  back with `intern-literal`, so the loaded literal is `eq` to the one
  the importers and SPARQL make: datatype, language tag and kept lexical
  form are preserved, and `has-triple-p`, SPARQL and logged removals find
  it. A NaN, such as the one SPARQL computes for `0e0/0e0`, made
  `save-graph` signal `print-not-readable`; it is now written `NIL :nan
  :double-float`. Entries of other objects are written as before, so
  files written by earlier versions load unchanged, and the
  `#<rdf-literal ...>` notation those versions wrote for literals is now
  read as the literal it stands for, so those files can be loaded as
  well. The files are still read without running code: `#.` is accepted
  only before the float infinity constants, and any other `#<` signals a
  reader error. The file format is described in
  `docs/api/persistence.md`.

- **SPARQL `ABS`, `ROUND`, `CEIL` and `FLOOR` give exact integer
  results.** The result of these functions on a decimal or double was
  stored back into the single float the argument was held as, without a
  lexical form, so an integer result with more than about seven digits
  lost digits: `FLOOR(123456789.5)` was `1.2345679e8` (the float
  123456792), `FLOOR(123456789.5) = 123456789` was false,
  `ROUND("123456789.4"^^xsd:double)` was `1.2345679e8`, and the
  exporters wrote `"1.2345679e8"^^xsd:decimal`, which is not a valid
  decimal. When the float doesn't hold the result, or writes it with an
  exponent (`1.0e7`), the result now carries its exact lexical form
  (`"123456789"`, `"10000000"`, and `1.23456789e8` for the double),
  which `STR`, the exporters and later operations use. The Lisp type of
  `rdf-literal-value` is unchanged, and a result the float writes
  exactly keeps its form (`STR(ROUND(2.5))` is still `"3.0"`). An
  `xsd:float` result is the float, as before. Of a bare Lisp double
  float added with `add-triple`, the result is now an `xsd:double`, the
  datatype `DATATYPE` gives the argument (before: `xsd:decimal`).
- **SPARQL casts to `xsd:float` and `xsd:double` beyond the float
  range.** `xsd:float(1000000000000000000000000000000000000000000)`,
  `xsd:float("1e300"^^xsd:double)` and `xsd:double` of an integer with
  401 digits had no value, because the conversion signalled an
  overflow. They are now `INF`, and `-INF` for the negative numbers, as
  XPath casting rounds. Values inside the range are cast as before.
- **SPARQL `SUBSTR` with `INF`, `-INF` or `NaN` arguments.** A `SUBSTR`
  with an infinite or NaN start or length had no value, because
  rounding the infinity signalled an error. It now follows
  `fn:substring`, which takes the characters at the positions p with
  round(start) <= p < round(start) + round(length), where every
  comparison with `NaN` is false and `-INF + INF` is `NaN`:
  `SUBSTR("abc", 1, "INF"^^xsd:double)` is `"abc"`, a `NaN` start or
  length gives `""`, a start of `-INF` with a length of `INF` gives
  `""`, and a start of `-INF` without a length gives `"abc"`. The
  language tag of the string is kept, as before.
- **SPARQL decimals beyond the double range.** A computed non-integer
  `xsd:decimal` beyond the double range (about 1.8e308), such as the
  product of two decimals written with 201 digits before the point and
  a fraction, had no value. It is now held as its exact lexical form, a
  string, which is how the importers store such a decimal in data, and
  `STR`, the exporters and later operations use its exact value. Such
  decimals in data were no numbers for SPARQL and SHACL (`isNumeric`
  was false, `?v > 1` false, `?v + 0` unbound); they now compare and
  compute with their exact value, and the same value computed and read
  from data is one term. This holds for every `xsd:decimal` literal
  whose value is its lexical string, such as one made with
  `(intern-literal "12.5" +xsd-decimal+)`, which now compares as the
  number 12.5. Literals of the types derived from `xsd:integer`
  (`xsd:short`, `xsd:nonNegativeInteger`, ...), which the importers also
  keep as strings, already compared and computed as integers, but
  `isNumeric` was false for them and `ABS`, `ROUND`, `CEIL` and `FLOOR`
  had no value. `isNumeric` is now true, and the four functions give
  an `xsd:integer`, the base type XPath gives.
- **`get-quads` and `named-graphs` after removals.** `remove-triple`
  (and so `remove-triples`, SPARQL `DELETE` and `with-transaction`
  rollbacks), `clear-graph` and SPARQL `CLEAR` (and `DROP DEFAULT` and
  `DROP ALL`) of a graph with quads left the removed triples in the
  lists of their named graphs, so `get-quads :graph` and `named-graphs`
  returned, and `export-nquads` wrote, triples the graph no longer
  had, and a graph name stayed
  listed after its last triple was removed. Now a removed triple leaves
  every named graph it was added to, also when it was added to several
  with `add-quad`, and a graph name with no triples left is no longer
  listed. A rolled back transaction puts each triple back into the named
  graphs it was in when the transaction began. Adding a triple again
  with a graph name it already has no longer scans the triples of that
  graph. A named graph of more than 16 triples holds them in a hash
  table, so removing a triple takes it out of its named graphs without
  walking their triples: removing the 50 000 quads of one named graph
  takes 0.06 s, where walking the list on each removal took 6.75 s. `get-quads :graph` returns the triples of such a
  named graph in hash table order.
- **SPARQL `CLEAR` and `DROP` on ECL.** On Lisps other than SBCL,
  Ariadne could not tell that the current thread held a graph's lock,
  so `CLEAR`, `DROP DEFAULT` and `DROP ALL`, which empty a graph with
  `clear-graph` while they hold its lock, signalled a recursive lock
  error and left the graph
  unchanged, and so did `clear-graph` in an event or trigger callback.
  ECL now asks the lock for its owner, as SBCL does, and on other Lisps
  Ariadne records the graphs whose lock the current thread took. No Lisp
  other than SBCL and ECL was available, so this last branch was only
  tested by compiling Ariadne on SBCL with `:sbcl` removed from
  `*features*`, where the named graph, reactive, graph event,
  transaction, SPARQL Update and thread safety tests pass.
- **Graphs with more than a few hundred distinct terms on ECL.** The
  tables that intern strings and literals were synchronized hash tables,
  and on ECL 21.2.1 adding to them signalled "Thread already owns this
  lock" once they grew, so `add-triple` failed after about 400 triples of
  distinct terms, and large imports, `load-graph` of large files and the
  concurrent `add-triple` tests failed too. On ECL the tables are no
  longer synchronized; every access to them already holds Ariadne's
  intern lock. SBCL is unchanged.
- **NaN entries of saved graphs and transaction logs on ECL.** Reading
  the NaN entry that `save-graph` and the transaction log write on SBCL
  computed `0/0`, which signals `floating-point-invalid-operation` on
  ECL, so such files did not load there. The NaN is now computed with
  the invalid operation trap off, as on SBCL.
- **Reactive trigger documentation.** `docs/api/reactive-triggers.md`
  and the query language guide showed `on-match` callbacks of two
  arguments, the triple and a binding environment, but the callback is
  called with the triple only, so the examples signalled an argument
  count error. The examples now take one argument and read the terms
  with `triple-subject` and `triple-object`. The cascading example,
  which added triples to its own graph from the callback and so
  signalled a recursive lock error, is replaced by examples that write
  to another graph or add the collected triples after `add-triple`
  returns.

- **`export-json-ld` and `import-json-ld` round trip literals.**
  `import-json-ld` stored the object `export-json-ld` wrote for a literal
  as a Lisp hash table, so a JSON-LD round trip turned every literal of
  an imported Turtle or N-Triples graph into a hash table, and all but
  one value per predicate was lost in the export (see Changed).
  `import-json-ld` now reads a value object with `@value` as a literal:
  with `@language` a language-tagged string, with `@type` the typed
  literal the N-Triples importer makes of that lexical form (so
  `"01"^^xsd:integer` stays apart from `1`), without either an
  `xsd:string` literal (or, for a JSON number or boolean, the bare
  value). An array value gives one triple per element, and `@type` can
  be an array. A JSON `null` gives no triple. Any other JSON object as
  a value (`{"@list": ...}`, a nested node object without `@id`) now
  signals an error instead of being stored as a hash table. Export then
  import now gives back every triple, with the same EQ literals.
- **`import-rdf-xml` accepts a `base-string`.** cxml reads a string that
  is not a character string as octets, so a document given as a
  `simple-base-string` (which `coerce` and some readers return for ASCII
  text) failed with a TYPE-ERROR "#\< is not of type INTEGER". Such a
  string is now converted to a character string first.
- **`stream-import-nquads` keeps graph names.** It called
  `stream-import-ntriples`, which ignores a fourth element, so every
  statement went into the default graph. It now reads each line as
  `import-nquads` does (both use the new internal
  `import-nquads-stream`): a statement with a graph name, an IRI or a
  blank node, is added to that named graph, and blank node graph names
  are per file like the other labels. Keeping the graph names makes it
  slower than before: 90 s instead of 76 s for the first 2 000 000
  statements of the drugbank dump (one graph name). The figures in
  `docs/query-language.md` (3.6M triples in 34 s) were measured with the
  old code and are replaced by these.
- **`import-nquads`, `stream-import-ntriples` and `stream-import-nquads`
  return the statement count.** The API docs gave `→ integer`, but they
  returned NIL. They now return the number of statements the document
  writes, counted as `import-ntriples` counts (comments and blank lines
  not counted, a triple the graph already has counted again).
- **The Thread Safety section (`docs/query-language.md`, section 19)
  said too much.** It said that several threads can safely read and
  write one graph at the same time. Reads (`get-triples`, queries,
  exporters, SHACL validation) take no lock, and the graph's hash
  tables are not synchronized, so a read while another thread writes
  the same graph can miss triples or, rarely, fail. The section now
  says what the graph lock covers (single `add-triple` and
  `remove-triple` calls, `clear-graph`, the importers, SPARQL `CLEAR`
  and `DROP`), that operations of several triples and `with-transaction`
  are neither atomic nor isolated, what the import lock does, and that
  callbacks run with the graph lock held, so a callback that writes to
  its own graph fails and two graphs whose callbacks write to each other
  can deadlock. The README feature line says the same in short.
- **SHACL: `sh:sparql` constraints and custom constraint components run
  on every shape a focus node is validated against.** They ran only on
  shapes with targets, and components also on the direct `sh:property`
  shapes of such a shape. A `sh:sparql` constraint on any `sh:property`
  shape, a component on a `sh:property` shape below the first level, and
  either of them in a shape reached through `sh:node`, `sh:not`,
  `sh:and`, `sh:or`, `sh:xone` or `sh:qualifiedValueShape` were silently
  ignored. Now each focus node is validated against a shape
  in one way at any depth (built-in constraints, `sh:sparql`, components,
  `sh:property` shapes), and conformance checking for `sh:node`, the
  logical constraints and qualified value shapes uses the same
  validation. This changes validation outcomes for shapes graphs that
  have such constraints: there can be new results (for example a
  `sh:node` result for a value that fails a `sh:sparql` of the shape it
  refers to, or a `sh:qualifiedMinCount` result because fewer values
  conform), and a `sh:not` of such a shape can give fewer results. The
  order of results in `:results` is now the order of validation: the
  results of a shape's built-in constraints, then those of its
  `sh:property` shapes, then those of its `sh:sparql` constraints and
  components.
- **SHACL: recursive shapes no longer exhaust the control stack.** A
  shape that refers to itself through `sh:node` or `sh:property`, or a
  shape such as `sh:property [ sh:path ex:knows ; sh:node ex:Person ]`
  inside `ex:Person` on data where two people know each other, made
  `shacl-validate` recurse until SBCL signalled control stack
  exhaustion. SHACL leaves recursive shapes undefined. When validation
  now reaches the same shape for the same focus node again, the focus
  node conforms to it there, so validation ends and the other
  constraints still give their results.
- **SHACL: complex paths nested in `sh:inversePath`, `sh:zeroOrMorePath`,
  `sh:oneOrMorePath` and `sh:zeroOrOnePath` are followed.** These
  operators used their operand as a predicate IRI, so the inverse of a
  sequence path such as `sh:inversePath ( ex:p ex:q )` reached no values,
  and `sh:zeroOrMorePath` of a sequence reached only the focus node. They
  now follow any path, so validation outcomes change for shapes with
  such paths. Paths with an IRI operand give the same values as before.
- **SHACL-SPARQL: `$PATH` works for every path.** `$PATH` was replaced by
  `<...>` around the path node, so for a path that is not a single IRI
  a `sh:sparql` query failed to parse (an error) and a component's
  SELECT validator gave no results. It is now replaced by the SPARQL
  property path of the `sh:path` (SHACL 2.3.1), such as
  `(<p>/<q>)`, `(^<p>)`, `(<p>|<q>)` or `(<p>*)`, nested as the path is.
  The path is rendered only for a query that uses `$PATH`: a constraint
  whose query doesn't mention it runs on a property shape whose
  `sh:path` is ill-formed (a blank node with none of the path
  properties), as the built-in constraints do, and a query that uses
  `$PATH` on such a path signals a `shacl-failure`.
- **SHACL-SPARQL: ASK validators of property shapes follow the path.**
  An ASK validator checked the objects of the triples whose predicate is
  the `sh:path` node, so for a path that is not a single IRI it checked
  no value nodes and gave no results. It now checks the value nodes of
  the path, the same ones the built-in constraints use.
- **SHACL-SPARQL: `sh:message` templates are filled in.** `{?name}` and
  `{$name}` in the `sh:message` of a `sh:sparql` constraint, of a
  component's validator or of a component (SHACL 5.3.2) were reported as
  written. They are now replaced by the value of that variable: a
  variable of the SELECT solution, `$this`, `$currentShape`,
  `$shapesGraph`, an ASK validator's `$value`, or a parameter of the
  component. An IRI or blank node is written as it is, a literal as its
  lexical form; the message keeps its language tag, and a placeholder
  without a value stays as written. A component result without
  `?message` and without `sh:message` on the shape or the validator now
  takes the component's `sh:message`, the last rule of SHACL 5.3.2. A
  shape's own `sh:message` is still copied as written (SHACL 2.1.5).
- **SHACL: every value of a one-parameter constraint is checked.** When
  a shape had two values for `sh:datatype`, `sh:nodeKind`,
  `sh:minCount`, `sh:maxCount`, `sh:minLength`, `sh:maxLength`,
  `sh:minInclusive`, `sh:maxInclusive`, `sh:minExclusive`,
  `sh:maxExclusive`, `sh:hasValue`, `sh:in`, `sh:pattern`, `sh:not`,
  `sh:and`, `sh:or`, `sh:xone`, `sh:languageIn`, `sh:equals`,
  `sh:disjoint`, `sh:lessThan`, `sh:lessThanOrEquals`, `sh:uniqueLang`
  or (on a property shape) `sh:node`, only one of the values was
  checked, whichever the store returned first. SHACL calls such a shape
  ill-formed for most of these parameters, but checking each value as a
  constraint of its own is what SHACL does for a component with one
  parameter, and it hides no violation. Each value is now checked, at
  node and at property level; `sh:pattern` uses the shape's `sh:flags`
  with each pattern. Shapes with two such values can now give more
  results than before: `sh:datatype xsd:string ; sh:datatype xsd:integer`
  on the values `"x"` and `5` gave one result and now gives two.
  `sh:qualifiedValueShape`, which has several parameters, still uses one
  value of each of its parameters, and so do custom constraint
  components.
- **SHACL and SPARQL `STR`: a bare Lisp number has its exported lexical
  form.** `sh:pattern`, `sh:minLength` and `sh:maxLength` checked a
  number added with `add-triple` as a bare Lisp value in its Lisp printed
  form: the double float 2.5d0 as `"2.5d0"`, the ratio 7/2 as `"7/2"`,
  the single float 1.0e20 as `"1.0e20"`. SPARQL `STR` gave `"7/2"` and
  `"1.0e20"` for the last two. Both now give the lexical form the
  exporters write for the value, which it also has after export and
  re-import: an integer or double float in its canonical form (`2.5`,
  `1.0e40`), a single float or ratio as an `xsd:decimal` without an
  exponent (`100000000000000000000.0`, `3.5`, and 20 digits after the
  point for a ratio without a finite decimal expansion). So
  `sh:pattern` sees the same string as a SPARQL-based constraint that
  uses `STR`. Numbers in `rdf-literal`s, which the importers make, are
  checked in their lexical form as before. SPARQL `DATATYPE` of a bare
  infinite or NaN single float is now `xsd:double`, the datatype the
  exporters write for it, instead of `xsd:decimal`.
- **SHACL: a value node that is the boolean false has a value in the
  result.** Turtle `false` is stored as a bare NIL, and a result's
  `:value` of NIL means "no value", so a result for such a value node
  had no `sh:value` in the report and could not be told apart from a
  result without a value. Its `:value` is now the interned literal
  `(intern-literal nil +xsd-boolean+)`: not NIL, with `lit-val` NIL, and
  `shacl-report-graph` writes it as `sh:value false`. This holds for the
  core constraints, at node and property level, and for ASK validators
  of constraint components. The `?value` of `sh:sparql` constraints and
  SELECT validators was already that literal, because SPARQL results
  give false as a literal. `lit-val` of the new `:value` is NIL, the
  value code that unwraps literals saw before.
- **SPARQL and SHACL compute with the exact value of decimals and
  doubles.** The importers store `xsd:decimal` and `xsd:double` values
  as single floats, which hold about seven significant digits, and
  SPARQL computed with that float: `0.1234567891 = 0.1234567890` was
  true, ORDER BY put such values in the wrong order, a sum of decimals
  lost digits (`STR(0.1234567891 + 1)` was `"1.1234568"`), two doubles
  that differ in the twelfth digit were equal, and `sh:minInclusive
  0.1234567891` accepted `0.1234567890`. Comparisons, arithmetic, ORDER
  BY, SUM, AVG, MIN, MAX, ABS, ROUND, CEIL, FLOOR, the XSD casts and the
  SHACL range constraints and `sh:lessThan` / `sh:lessThanOrEquals` now
  read a decimal as the exact rational its lexical form writes and a
  double as the double float nearest to it (ROUND(0.49999999999) is now
  0; it was 1). Numbers of two types are promoted to their common type
  before they are compared (SPARQL 17.3), so the decimal `0.1` now
  equals the double `0.1e0` (before: not equal). `rdf-literal-value` of
  imported and computed literals keeps its Lisp type: a decimal is
  still a single float (an integer when its value is an integer, a
  double float when it is too large for a single float, as the
  importers store such a decimal), a
  double in data still a single float and a computed double a double
  float. A computed decimal now carries its exact lexical form, which
  `STR` and the exporters write (`"1.1234567891"`, `"0.2469135781"` for
  the sum of the two values above; before `"0.24691358"`), and a later
  operation uses that exact value. `0.1 + 0.2` is still the same term
  as `0.3` in data. An integer or decimal beyond the float range that is
  promoted to `xsd:float` or `xsd:double` becomes an infinity of its
  sign, as XPath type promotion gives, so
  `1000000000000000000000000000000000000000000 = "INF"^^xsd:float` is
  now true (before: false, the exact values were compared) and the same
  integer times `"1"^^xsd:float` is `INF` (before: unbound, the
  conversion signalled an overflow). A quotient with no finite decimal expansion is
  rounded half up to 20 significant digits (`1 / 3` is
  `0.33333333333333333333`; before `0.33333334`). Filter expressions of
  the Query DSL (`query` with an s-expression) still compute with the
  stored values: filters see `rdf-literal-value`, and a number written
  in a filter is a Lisp single float, so comparing exact data values
  with it would make `(>= ?v 0.1)` false for the decimal `0.1` in data.
  docs/query-language.md (FILTER) explains this.
- **SHACL `sh:flags` works for `s`, `m`, `x` and `q`.** Only `i`
  was used; `sh:pattern "^a.b$" ; sh:flags "s"` did not match `"a\nb"`.
  The pattern is now compiled with its flags as SPARQL `REGEX` compiles
  them (SHACL 4.4.3): `s` lets `.` match a newline, `m` lets `^` and
  `$` match at line ends, `x` ignores whitespace in the pattern, `q`
  matches the pattern as plain text. This changes validation outcomes
  for shapes with these flags: values that match only with the flag now
  conform (before: a result), and with `q` a value that matched the
  pattern as a regular expression but does not contain it as text now
  gives a result (before: none).
- **SHACL `sh:or ()` and `sh:xone ()` with an empty list give a result
  for every value node.** They gave no result; a value node conforms to
  none of the members of an empty list, so it fails both (SHACL 4.6.3,
  4.6.4). `sh:and ()` still gives none. `sh:in ()` already gave a
  result for every value node except the IRI `rdf:nil`, which now gets
  one too; `sh:languageIn ()` is unchanged.
- **SPARQL and SHACL compute with `INF`, `-INF`, `NaN` and out-of-range
  doubles.** `"INF"^^xsd:double`, `"-INF"`, `"NaN"` (and the same for
  `xsd:float`) in data or in a query were kept as strings and were no
  numbers: comparisons with them were type errors (FILTER false,
  `sh:maxInclusive "INF"^^xsd:double` rejected every value), `isNumeric`
  was false. A double beyond the double range such as `1e400` was
  treated the same way. XSD 1.1 puts `INF`, `+INF`, `-INF` and `NaN` in
  the lexical space of both datatypes and rounds a number beyond the
  range to an infinity, so these are now the IEEE 754 infinities and NaN
  in comparisons, arithmetic, aggregates, ORDER BY, `isNumeric`, `ABS`,
  `ROUND`, `CEIL`, `FLOOR`, casts and the SHACL range constraints:
  `"INF"^^xsd:double > 1.0e308` and `"1e400"^^xsd:double =
  "INF"^^xsd:double` are true, `INF - INF` is `NaN`, a comparison with
  `NaN` is false (`NaN = NaN` was true as the same term; it is now
  false, and `NaN != NaN` true), and ORDER BY, MIN and MAX put `NaN`
  before every other number. `rdf-literal-value` of these literals is
  still the string they were written with (`"INF"`, `"1e400"`), and
  `STR` and `DATATYPE` are unchanged. A computed infinity or NaN
  (`1.0e0 / 0`) was written by `STR` and the exporters as
  `#.SB-EXT:DOUBLE-FLOAT-POSITIVE-INFINITY` or `#<DOUBLE-FLOAT quiet
  NaN>`; it is now `INF`, `-INF` or `NaN`. `xsd:double("+INF")` is now
  `INF` (it was an error), and a cast of a string beyond the range gives
  an infinity instead of an error. `(0.0e0 / 0) != (0.0e0 / 0)` is now
  true; it was false because comparing two NaN signalled a
  floating-point error inside the FILTER.

- **`import-turtle` no longer merges the blank nodes of `[ ]` and `( )`
  with other blank nodes.** It named these nodes `_:anon1`, `_:list2`, ...
  from a counter that starts again at `:bnode-counter-start` on every
  call, without looking at the labels already in use. A document that
  wrote the label `_:anon1` and also used `[ ]` got one node instead of
  two, and two `import-turtle` calls into the same graph that both used
  `[ ]` or `( )` shared `_:anon1` and merged their triples. A generated
  label now skips every number whose label the document writes or the
  graph already has as a node or graph name, and its number is greater
  than every number generated before for the graph, so numbering
  continues across imports into one graph and an import does not probe
  past the labels of earlier imports. `clear-graph` (and so a transaction
  rollback and SPARQL `CLEAR`) starts the numbering again.
  For the first import into a graph (or the first after `clear-graph`)
  and without such a clash the
  generated labels are the same as before, and `:bnode-counter-start`
  still sets the first number. Importing the same document with `[ ]` or
  `( )` twice into one graph now adds its blank nodes twice, as merging
  two RDF documents should. For labels written in the document see the
  entry on `:reuse-bnode-labels` under Changed.
- **`import-turtle :graph-name` puts every triple into the named graph.**
  The triples of a `[ ]` after a comma or inside another `[ ]`, and all
  triples of a `( )` collection, went into the default graph instead, so
  `<a> <p> <o> , [ <q> 1 ] . <b> <p> ( 1 ) .` put only 3 of its 6 triples
  into the named graph. As `export-turtle` now writes nested blank nodes
  and lists in place, reading a SHACL validation report back into a
  named graph lost most of it.
- **`import-rdf-xml` keeps the link to a nested node element.** A node
  element without `rdf:about` or `rdf:nodeID` inside a property element,
  such as `<ex:p><rdf:Description><ex:q>1</ex:q></rdf:Description></ex:p>`,
  got one blank node as the property's object and another as the subject
  of its own properties and `rdf:type`, so the two were not connected.
  It is now one node. A nested `rdf:about=""` is now resolved against
  `:base-uri` like a top-level one. The blank nodes `import-rdf-xml`
  generates (`_:rdfxmlN`) came from a counter shared by all graphs and
  could equal a label the document writes with `rdf:nodeID` or a node
  the graph already has (from another import or a graph loaded from
  disk); they now skip such labels, and the numbers count per graph.
- **`export-turtle` writes valid Turtle that reads back into the same
  graph.** It wrote every bare object string without `://` as a string
  literal, so blank-node objects became strings such as `"_:anon1"` (every
  `sh:result` and nested node of a SHACL validation report, every
  `rdf:rest` link of a list) and IRIs such as `urn:x:y` became
  `"urn:x:y"`. It wrote prefixed names without checking the local name,
  giving invalid or different names such as `ex:a/b`, `ex:x.` and
  `ex:a#b` (reading such output back failed with "Blank nodes cannot be
  predicates"), and took the first matching prefix instead of the
  longest. It wrote IRIs without escaping the characters IRIREF does not
  allow, a subject or predicate without `://` without angle brackets, and
  bare Lisp floats and ratios with PRINC (`1.5d0`, `1/3`), which are not
  Turtle. Now, for a graph whose terms are valid RDF terms,
  `import-turtle` reads the output back into an isomorphic graph: IRIs
  are written as prefixed names only when the local name needs no
  escapes, else as `<...>` with `\u` escapes for characters IRIREF does
  not allow; literals keep their lexical form, datatype and language tag,
  and use the bare number forms only when these read back as the same
  literal; control characters in strings are written as `\u` escapes;
  blank nodes are written as blank nodes with valid labels; bare floats
  and ratios are written with valid lexical forms (a ratio with no finite
  decimal expansion, such as 1/3, is rounded to 20 digits after the
  point). SHACL validation reports (`shacl-report-graph`) now survive the
  round trip for all 114 W3C SHACL tests that have one (4 did before),
  and the 209 W3C Turtle syntax test files do too (174 did before).
- **`export-ntriples` and `export-nquads` write blank nodes as blank
  nodes.** `export-ntriples` wrote a blank-node object as the IRI
  `<_:x>`, and `export-nquads` wrote blank-node subjects, objects and
  graph names that way. Both now write `_:x`, with a fresh `_:bN` when the
  label is not a valid N-Triples label. Both escape the characters
  IRIREF does not allow in IRIs and control characters in strings, and
  write bare floats and ratios with valid lexical forms (`1.5d0` was
  written `"1.5d0"^^xsd:decimal`, `1/3` as `"1/3"^^xsd:decimal`).
- **`import-turtle` reads a number that starts with a dot.** `.1` and
  `.5e1` were stored as the bare strings `".1"` and `".5e1"`, that is as
  IRIs; they are now the `xsd:decimal` and `xsd:double` literals the
  Turtle grammar defines, with their lexical forms. Found by the export
  round trip of the W3C test `turtle-syntax-number-05`.

- **SHACL: `sh:qualifiedValueShapesDisjoint` takes its sibling shapes
  as SHACL 4.7.3 defines them.** The sibling shapes of a property shape
  are now the `sh:qualifiedValueShape` values of all `sh:property`
  shapes, whatever their `sh:path`, of every shape in the graph that has
  the property shape as an `sh:property` value, minus the property
  shape's own `sh:qualifiedValueShape`. Before, only the `sh:property`
  shapes with the same `sh:path` of the one node shape being validated
  were used, and another property shape that reused the same
  `sh:qualifiedValueShape` node made that node a sibling of itself. This
  changes validation outcomes. A value that conforms to a sibling shape
  with a different path, or to a sibling shape under another parent
  shape, no longer counts toward `sh:qualifiedMinCount` and
  `sh:qualifiedMaxCount`, so shapes that conformed can now report
  `sh:QualifiedMinCountConstraintComponent` results, and
  `sh:QualifiedMaxCountConstraintComponent` results can go away. A
  value that conforms to a `sh:qualifiedValueShape` node that another
  property shape of the same parent reuses no longer excludes itself, so
  it now counts: `sh:qualifiedMinCount` results can go away there and
  `sh:qualifiedMaxCount` results can appear. Every value conforms to a
  deactivated sibling shape, so it does not count (see the Changed entry
  on shapes without `sh:path` inside `sh:and`, `sh:or` and the like); as
  siblings now come from every parent shape and every path, one
  deactivated `sh:qualifiedValueShape` stops values from counting for
  more property shapes than before, and more `sh:qualifiedMinCount`
  results can appear.
- **Turtle: relative IRIs are resolved as RFC 3986 section 5.2 says.**
  They were appended to the base IRI as text, so `<../x>` kept the dot
  segment, `<x>` with a base such as `http://example.org/data.ttl` became
  `http://example.org/data.ttlx`, a base IRI's fragment stayed in front
  of the relative part, and `</x>` was not resolved at all. `@base` /
  `BASE` IRIs and `@prefix` / `PREFIX` IRIs were taken as written instead
  of resolved against the base in scope (W3C tests `turtle-subm-01`,
  `turtle-subm-27`). Data that relied on the old text concatenation,
  e.g. `:base-uri "http://example.org/data#"` to turn `<x>` into
  `http://example.org/data#x`, now gets `http://example.org/x`; use a
  prefix for such IRIs. Without a base IRI, relative IRIs stay as
  written, as before.
- **Turtle: `\u` and `\U` escapes in IRIs were not replaced** by their
  characters (`<http://example.org/\u00E9>` stayed with the backslash).
- **Turtle: reserved character escapes in prefixed names kept their
  backslash**: `p:a\~b` was the IRI `...a\~b` instead of `...a~b`, and
  likewise `\.`, `\#`, `\-` and the others.
- **Turtle: a `#` right after a prefixed name or blank node label was
  taken as part of the name** (`p:o#comment` was the IRI `...o#comment`);
  it starts a comment.
- **N-Triples (and N-Quads) import: `\u` and `\U` escapes in IRIs and
  literals, and `\b`, `\f` and `\'` in literals, were not replaced.**
  `"\u00E9"` was imported as the five characters `u00E9`.
- **Turtle: a double too large for a single float (`1e40`) was stored as
  an IRI named after the token**; a typed literal such as
  `"1e40"^^xsd:double` became an ill-typed literal. Such numbers are now
  read as double floats (the lexical form is kept); numbers beyond the
  double range (`1e400`) are `xsd:double` literals with the token as
  their value, like other unreadable lexical forms. SPARQL queries and
  updates read numbers the same way: `1e40` in a query signalled a reader
  error, and now matches `1e40` in the data.
- **Importing Turtle, N-Triples or N-Quads could run Lisp code from the
  data.** The lexical form of an `xsd:decimal`, `xsd:float` or
  `xsd:double` literal was read with `read-from-string` while
  `*read-eval*` was on, so `"#.(...)"^^xsd:decimal` evaluated the form in
  it. The same happened for such literals in SPARQL queries and updates
  and for `STRDT` (RDF/XML import was not affected). Lexical forms are now
  checked against the XSD lexical space before they are read, and read
  with `*read-eval*` off; `"#.(...)"^^xsd:decimal` is an ill-typed
  literal. Three other places read with `*read-eval*` on and now read
  with it off, so `#.` signals a reader error instead of running code:
  the Lisp query DSL's casts `xsd:integer`, `xsd:decimal`, `xsd:float`
  and `xsd:double` of a string value (a DSL filter that cast a value from
  the data ran code in it; SPARQL's casts were not affected),
  `load-graph` and `replay-txlog`. `load-graph` and `replay-txlog` still
  read a bare float infinity (added with `add-triple`), which SBCL can
  only write as `#.SB-EXT:DOUBLE-FLOAT-POSITIVE-INFINITY`: after `#.`
  they accept the four `SB-EXT` single and double float infinity
  constants and nothing else. Both functions now also read with the
  standard Lisp readtable instead of the caller's `*readtable*`, so a
  custom readtable active at the call is no longer used for these files.
  If your saved graphs or transaction logs relied on it, for example on
  custom reader macros, they no longer read as before.
- **SPARQL: joins compared literals by value only.** Joins between
  groups, OPTIONAL, MINUS, VALUES and EXISTS joined two literals with the
  same value whatever their datatype or language tag, so
  `{ ?x :p ?v } { ?y :q ?v }` joined `"chat"@en` with `"chat"@fr` and
  `"1"^^xsd:int` with `"1"^^xsd:integer`, while the same patterns in one
  group did not. Two literals now join when they are the same RDF term
  (value, datatype, kept lexical form, and language tag compared
  case-insensitively). A bare Lisp value in the data (from `add-triple`)
  still joins a literal or bare value with the same value, as before.
- **W3C SPARQL 1.0: open-eq-01, str-1, str-2, sameTerm-simple,
  sameTerm-eq, sameTerm-not-eq, Equality 1-1 -- graph, Equality 1-2 --
  graph, Numbers: Distinct, All: Distinct and Equality with bool now
  pass** (see Changed: literals keep non-canonical lexical forms).
- **SHACL: `core/property/or-datatypes-001` passes at full compliance.**
  `"none"^^xsd:boolean` fails `sh:datatype xsd:boolean` and is the
  result's `sh:value`; it was stored as false.
- **SPARQL: a number with an exponent in a query or update (`2e0`,
  `1.0E3`) is an `xsd:double`** (grammar DOUBLE). It was read as a
  decimal, so `DATATYPE(2e0)` was `xsd:decimal` under arithmetic and a
  pattern with `1.0e0` didn't match the double `1.0e0` in Turtle data.
  `?x -1e0` is `?x - 1e0`, as `?x -1` already was.
- **SPARQL: `sameTerm(?v, 1)` was false** when `?v` is the literal
  `"1"^^xsd:integer`; a bare number in a query is the canonical literal
  of its type.
- **SPARQL: a boolean constant in a pattern matched a boolean literal in
  another lexical form** (`?s :p true` matched `"1"^^xsd:boolean`, and
  `?s :p false` matched `"none"^^xsd:boolean`, which was stored as
  false). It matches `true` and `"true"^^xsd:boolean` only.
- **N-Triples export wrote the Turtle keywords `true` and `false` as
  `<T>` and `<NIL>`**, because Turtle import stores them as bare T and
  NIL. They are written as `"true"^^xsd:boolean` and
  `"false"^^xsd:boolean`. An `xsd:boolean` literal with a string value
  was written as `"true"`; it is written with its lexical form.
- **Turtle export wrote `rdf-literal` objects as their bare value**
  (`Alice`, `30`, without quotes, language tag or datatype), so the
  output didn't parse as the same data. They are written as N-Triples
  literals with their lexical form, which is valid Turtle.

- **`sparql-update`: `DELETE WHERE` with several triple patterns matched
  and deleted each pattern on its own**, so it deleted too much. For
  example `DELETE WHERE { ?x :knows ?y . ?y :name ?n }` also deleted the
  `:knows` triples of people without a name, and every `:name` triple.
  The pattern is now matched as a whole (a join, SPARQL 1.1 Update
  §3.1.3.3), and only the triples of its solutions are deleted.
- **Turtle import: in `[ :p [ ... ] , [ ... ] , [ ... ] ]`, the blank
  nodes of an object list from the third one on were attached to the
  outer subject and predicate** instead of the enclosing blank node. Data
  imported from such Turtle had wrong triples.
- `import-rdf-xml`: `rdf:parseType="Resource"` nests (only one level
  worked, and datatypes inside it were lost). New keyword
  `:string-literals t` stores plain literals as `xsd:string` literals, as
  `import-turtle` does; by default they stay Lisp strings, as before.
- SPARQL: `sameTerm` and `isURI` were not implemented ("Disallowed filter
  operation"); `langMatches(?t, "*")` matched the empty tag; the `x` flag
  of REGEX signalled an error; the EBV of a literal of an unknown datatype
  was true (it is a type error); `LANG` returns an `xsd:string` literal;
  a blank node label in a pattern (`_:b ?p ?o`) matched only the node
  with that label (it is a variable); `SELECT REDUCED` was a syntax error.
- SPARQL: a FILTER in a group nested inside OPTIONAL
  (`OPTIONAL { { P FILTER(F) } }`) was applied as the OPTIONAL's own
  condition and saw the variables outside it.
- SPARQL syntax: collections and `[ ]` nest in subject and object
  position, `( )` is `rdf:nil`, a `[ ... ]` or `( ... )` may stand alone,
  `; FILTER(...)` after a property list, extension function calls with a
  prefixed name (`ex:f(?x)`), and `[ ... ]` in CONSTRUCT templates.
- SPARQL syntax: `$x` is the same variable as `?x` (a `$x` in a pattern
  was a constant that matched nothing); `ASK WHERE { ... }` is accepted;
  a `.` after `OPTIONAL { ... }`, `GRAPH`, `MINUS`, a `{ }` group, FILTER
  or BIND is accepted (it was "Malformed triple pattern"); `123.0.` at the
  end of a pattern is the number 123.0 then `.`; `+5` is a number in a
  triple pattern; numbers in a collection `( 1 2 )` match the typed
  literals in the data; a PREFIX IRI is resolved against BASE
  (`BASE <http://example.org/x/> PREFIX : <>`).

- SPARQL ORDER BY with several conditions, `ASC(...)` / `DESC(...)` or
  an expression sorted by the first token after `ORDER BY` only:
  `ORDER BY DESC(?x)` sorted on nothing, and in `ORDER BY ?a ?b` the `?b`
  was ignored. All conditions are now used, each in its direction. Keys
  are compared as RDF terms (SPARQL 1.1 §15.1): numbers by value (they
  were compared as printed strings in some cases), and unbound before
  blank nodes, IRIs and literals. The DSL's `(order-by ?var)` is not
  changed.
- SPARQL minus: `-` followed by anything but a digit was a syntax error
  (`?x - 1`, `3 - ?y`, `-?x`, `-STRLEN(?s)`), and `3-1` or `?x-1` gave no
  value, because `-1` is read as a number. Binary and unary minus (and
  unary plus) now work with or without spaces.

- SPARQL aggregates: SUM, AVG, MIN and MAX keep the promoted numeric
  type of their input (doubles came back as decimals, AVG as a Lisp
  ratio) and compute decimals exactly (SUM gave 11.099999 for 11.1); an
  input that raises an error, or isn't a number for SUM / AVG, makes the
  aggregate an error; MIN / MAX order mixed values like ORDER BY;
  GROUP_CONCAT returns a string literal.
- Aggregates nested inside a SELECT expression, e.g.
  `((MIN(?p) + MAX(?p)) / 2 AS ?mid)`, were not evaluated, and without
  GROUP BY such a query was not grouped at all.
- XPath casts (`xsd:string(...)`, `xsd:integer`, `xsd:decimal`,
  `xsd:float`, `xsd:double`, `xsd:boolean`, `xsd:dateTime`) follow
  SPARQL 1.1 §17.5: invalid input is an error (`xsd:integer("1.5")` gave
  1, `xsd:boolean("yes")` gave true), booleans cast to numbers, and
  numbers cast to strings in the canonical form (`xsd:string(1.0)` is
  `"1"`). Casts written with another prefix for the XSD namespace, or
  with the full IRI, are recognised.
- A SELECT expression can use the variable of an earlier one, e.g.
  `((?y + ?z) AS ?sum) ((2 * ?sum) AS ?twice)`; ?twice was unbound.
- CONSTRUCT templates accept `;`, `,` and `a`; `;` and `a` were taken as
  IRIs. Blank nodes in a template get a new blank node per solution.
- SPARQL functions (§17.4), W3C function tests 37/75 -> 75/75:
  - LCASE, UCASE, SUBSTR, STRBEFORE, STRAFTER, REPLACE and CONCAT keep
    the language tag of their argument (CONCAT: when all arguments share
    it); they returned xsd:string.
  - String functions raise a type error for arguments that aren't string
    literals, and STRBEFORE / STRAFTER / CONTAINS / STRSTARTS / STRENDS
    for incompatible language tags; STRBEFORE / STRAFTER with no match
    return the simple literal `""`.
  - SUBSTR follows fn:substring (rounded start and length).
  - REPLACE and REGEX support the flags `s m i x q`; REPLACE supports
    `$1`... in the replacement and rejects patterns that match `""`.
  - MD5 and SHA* return xsd:string literals (they returned IRIs).
  - ENCODE_FOR_URI percent-encodes the UTF-8 bytes of non-ASCII
    characters (it passed them through).
  - ROUND rounds halves up (ROUND(2.5) was 2); ROUND, FLOOR, CEIL and ABS
    keep the numeric type of their argument (they returned integers).
  - IRI() / URI() and relative `<...>` IRIs resolve against BASE.
  - BNODE(str) returns the same blank node for the same string within
    one solution.
  - TZ, TIMEZONE and SECONDS (which returned nothing or integers) follow
    the spec; STR gives `true`/`false` for booleans (it gave `T`/`NIL`).
  - STRLANG / STRDT require a simple literal; STRDT parses the value of
    the datatype it is given.
- SPARQL arithmetic: `integer / integer` is a decimal (it was an
  integer), division by zero is an error (`0/0` returned 0), operands
  that aren't numbers are an error, and the result has the promoted
  numeric type. `=` and `!=` compare numbers by value (`1 = 1.0`).
- `sparql-via-algebra`: `true` and `false` in a triple pattern or VALUES
  were read as the IRIs `<true>` and `<false>`, so `?s ex:flag false`
  never matched. They are booleans now, and a boolean in a pattern matches
  data stored either way (bare `true`/`false` in Turtle, or
  `"true"^^xsd:boolean`).
- `sparql-via-algebra`: `BIND(EXISTS { ... } AS ?b)`, and EXISTS inside
  any other expression than `!`, `&&` and `||` (e.g. in `IF`), was not
  evaluated; `?b` got an internal object.
- `sparql-via-algebra`: a `BIND` whose expression raises an error (e.g.
  `BIND(1/0 AS ?v)`, or an unbound variable in the expression) bound the
  variable to NIL instead of leaving it unbound, so a later pattern could
  not bind it: `BIND(1/0 AS ?v) ?s ex:p ?v` returned `?v` = NIL instead
  of the triple's object (SPARQL 1.1 §18.5, Extend).
- `sparql-via-algebra`: an `EXISTS` / `NOT EXISTS` containing a subquery
  with `GROUP BY`, an aggregate, `DISTINCT`, `ORDER BY`, `LIMIT` or
  `OFFSET` raised `CASE-FAILURE`. Such subqueries are now evaluated with
  the outer solution's values joined in at the subquery's `WHERE`
  level, so e.g. `FILTER EXISTS { { SELECT ?p (COUNT(?z) AS ?n) WHERE
  { ?p ex:item ?z } GROUP BY ?p } FILTER(?n > 1) }` keeps the `?p` with
  more than one item. Subqueries without these keywords give the same
  results as before. As before, and as SPARQL 1.1 §18.6 is written, an
  outer value also restricts a variable the subquery does not project;
  the SPARQL CG proposal SEP-0007 would change that.
- SHACL SPARQL constraints and constraint-component validators: a
  `sh:select` with `GROUP BY $this` (e.g. `SELECT $this WHERE { $this
  ex:tag ?t } GROUP BY $this HAVING (COUNT(?t) >= 3)`) was rejected with
  `Variable ?SHACLTHIS in SELECT is not in GROUP BY and not aggregated`.
  `$this` in `GROUP BY` is now rewritten the same way as in `SELECT`.
- SHACL SPARQL constraints: a string literal containing the word
  `SELECT` (e.g. `FILTER(CONTAINS(?t, "SELECT"))`) was mistaken for a
  nested subquery and the whole shape was rejected with
  `SHACL-SPARQL: unsupported subquery`. The subquery check now searches
  the comment/literal/IRI-stripped text, like the forbidden-keyword
  check just above it already did.
- `sparql-via-algebra`: `FILTER(EXISTS { ... })` and
  `FILTER(!EXISTS { ... })` (the expression form) silently dropped any
  `FILTER` inside the `EXISTS` group, so e.g.
  `FILTER(EXISTS { ?s ex:p ?o . FILTER(?o = "x") })` ignored the inner
  filter and matched on the triple pattern alone. The statement form
  (`FILTER EXISTS { ... }`) was not affected. Root cause was in the
  parser, not the evaluator: it discarded the inner filters instead of
  re-attaching them.
- `sparql-via-algebra`: a `UNION` of three or more branches (e.g.
  `{A} UNION {B} UNION {C}`) matched every solution of the surrounding
  pattern, as if the `UNION` were not there, instead of only the rows
  allowed by at least one branch. Two-branch unions, and binary unions
  nested inside another union's branch, were unaffected. Caused by the
  parser building a left-nested chain of binary `UNION` clauses instead
  of one flat N-ary `UNION` node.
- `sparql-via-algebra`: a property path `p*` (Kleene star) inside
  `FILTER EXISTS` / `FILTER NOT EXISTS`, with both ends already bound,
  matched even when the target was not reachable from the start — so
  `FILTER NOT EXISTS { ?s ex:p* ?o }` could be false when it should have
  been true. `p+` and `p*` outside `EXISTS` were unaffected. Caused by
  an unconditional zero-length self-pair that didn't check it was
  actually related to the bound start.
- `sparql-via-algebra`: a `FILTER EXISTS` / `FILTER NOT EXISTS` nested
  inside another `EXISTS`'s group (statement or expression form, e.g.
  `FILTER EXISTS { P . FILTER EXISTS { Q } }`) treated a variable of Q
  that was bound further out, in the main pattern, as unbound when Q was
  checked — only bindings made by P itself reached Q correctly. Caused
  by the substitution step that pushes the outer solution down into the
  outer EXISTS's own pattern not recursing into a nested EXISTS found
  inside a filter expression there.
- `sparql-via-algebra`: a `*` or `?` path with the same variable at
  both ends, joined to an earlier pattern that binds it (e.g.
  `?s ex:tag ex:root . ?s ex:p* ?s`), returned extra duplicate rows:
  the path evaluator produced pairs whose start and end differ for that
  one variable, and the join kept one row per such pair. Each `?s` is
  now returned once. This is a visible result change for such queries.
- `sparql` / `sparql-via-algebra`: a property path with the same
  variable at both ends and nothing earlier binding it (e.g.
  `?s ex:p+ ?s`, `?s ex:p* ?s`, `?s ex:p/ex:q ?s`) returned rows whose
  start and end were different nodes, bound the variable twice in one
  row (so `SELECT *` showed two columns for it), and for `+` returned
  nodes that don't lead back to themselves. Only nodes connected to
  themselves by the path are returned now, with the variable bound
  once. The s-expression DSL (`query`) was already correct.

- **SHACL `sh:class`** looked only at the first `sh:class` value and at
  direct `rdf:type` triples, so an instance of a subclass violated, and
  it skipped values that are not strings. It now checks every `sh:class` value with
  SHACL instances (an `rdf:type` that is the class or a transitive
  `rdfs:subClassOf` it), and literal values such as numbers and booleans
  violate. The same applies at node level and in `sh:node`, `sh:or` and
  the like.
- **SHACL `sh:datatype` accepted ill-formed literals and IRIs.**
  `"aldi"^^xsd:integer`, `"300"^^xsd:byte` and `"c"^^xsd:byte` conformed
  to their datatypes, an IRI or blank node matched `xsd:string` (any Lisp
  string did), and any value matched a datatype Ariadne doesn't know,
  such as `rdf:HTML`. Literals are now checked against the lexical space
  and range of the XSD integer types, `xsd:decimal`, `xsd:float`,
  `xsd:double`, `xsd:boolean`, `xsd:dateTime` and `xsd:date`, and IRIs
  and blank nodes never match a datatype. This also changes the outcome
  for values added with `add-triple` as bare Lisp values rather than as
  `rdf-literal`s (Turtle import stores literals as `rdf-literal`s,
  except the shorthand booleans `true` and `false`, which it stores as T
  and NIL; those now match only `xsd:boolean`, where they used to match
  `xsd:string` and other datatypes too). A bare Lisp string is now
  classified with the rule the SPARQL engine uses: it is a plain
  `xsd:string` literal only when it does not start with an IRI scheme
  and a colon (letters, digits, `+`, `-` or `.`, then `:`), and
  otherwise it is an IRI. Free text such as `"Note: call back"` or
  `"TODO: fix"` therefore now violates `sh:datatype xsd:string`, where
  any Lisp string used to pass; store such text as an `rdf-literal`,
  e.g. `(intern-literal "Note: call back" +xsd-string+)`. A bare Lisp
  number still matches `xsd:decimal`, `xsd:float` and `xsd:double`, and
  a Lisp integer `xsd:integer`, but a bare number now violates
  `xsd:int`, `xsd:long`, `xsd:nonNegativeInteger`, the other derived
  integer types and every other datatype it used to match by default,
  such as `xsd:string`, `xsd:date` or a non-XSD datatype. Use an
  `rdf-literal` with the derived datatype, e.g.
  `(intern-literal "5" "http://www.w3.org/2001/XMLSchema#nonNegativeInteger")`.
- **SHACL range constraints and `sh:lessThan` / `sh:lessThanOrEquals`**
  compared `xsd:dateTime` values, which the importer keeps as lexical
  strings, as strings, and compared IRIs as strings against string
  literals. `sh:minInclusive`, `sh:maxInclusive`, `sh:minExclusive`,
  `sh:maxExclusive`, `sh:lessThan` and `sh:lessThanOrEquals` now use
  SPARQL's comparison operators, and a value that can't be compared
  violates: an IRI or blank node, a string against a number, or a
  dateTime without timezone that is within 14 hours of one with a
  timezone.
- **SHACL `sh:pattern`, `sh:minLength` and `sh:maxLength`** skipped
  literals that are not strings and matched blank-node labels as strings.
  They now check the string form of every value (a number in its printed
  form, since Ariadne doesn't keep lexical forms), and blank nodes always
  violate, also in shapes used through `sh:node`, `sh:or` and the like.
  Because `xsd:decimal` values are stored as single floats, a decimal
  with more than about seven significant digits prints differently from
  its lexical form: `1234567.25` is checked as `"1234567.3"`, so it now
  violates `sh:pattern "^1234567.25$"`, where the check used to be
  skipped.
- **SHACL `sh:languageIn`** accepted IRIs and blank nodes at property
  level; they now violate. At node level it looked for an `@` in Lisp
  strings and so never matched a language-tagged focus node; it now
  reads the literal's language tag.
- **SHACL node-level `sh:disjoint`** compared all objects of the focus
  node with the values of the `sh:disjoint` property and reported
  results for unrelated values. It now checks only whether the focus
  node is one of those values (SHACL 4.5.2).
- **SHACL node-level `sh:node`** checked only the first `sh:node` value;
  it now checks every one.
- **SHACL `sh:deactivated`** was ignored on a `sh:property` nested in a
  property shape and on `sh:sparql` constraints; both are skipped now
  when deactivated. It was also ignored on shapes reached through
  `sh:node`, `sh:and`, `sh:or`, `sh:not`, `sh:xone` and
  `sh:qualifiedValueShape` and on the `sh:property` shapes inside them,
  which were checked as if active; every value now conforms to such a
  shape (SHACL 2.1.6). Custom constraint components on a deactivated
  `sh:property` shape of a shape with targets no longer run. A
  `sh:sparql` solution with `?failure` true now signals an error
  (SHACL 5.3), as it should.
- **SHACL-SPARQL result rows were read by column, not by variable
  name.** `sh:sparql` constraints took the second SELECT column as the
  result path, so `sparql/node/prefixes-001` and
  `sparql/property/sparql-001` reported a value as `:result-path`, and
  SELECT validators of custom components took the first column as the
  value, usually the projected `$this`, which gave NIL. Solutions are now
  read by name: `?path` (when it is an IRI, else the property shape's
  `sh:path`), `?value` and `?message`.

### Performance

- SPARQL and SHACL now read the exact value of an `xsd:decimal` or
  `xsd:double` literal from its lexical form (see Fixed). The value is
  read once per literal and kept in the literal, so ORDER BY and
  aggregates don't parse a lexical form again for every comparison, and
  a comparison finds the numeric type of each operand once. Measured on
  100 000 literals against the last commit before this change, each
  query run five times after a full garbage collection (the first run
  reads the lexical forms, the later ones use the kept values; figures
  are the fastest later runs of two sessions unless noted): ORDER BY over
  doubles takes 0.6 s (before 0.7 s), ORDER BY over decimals 0.6 s
  (before 2.3 s), SUM over doubles 0.47 s as before, but 0.67 s on the
  first run (before 0.5 s), and SUM over decimals 0.48 s (before
  0.30 s), as it now adds exact rationals instead of single floats.
  FILTER and arithmetic over decimals take about as long as before.

- `add-triple` with `:graph-name` (and so `add-quad`, `import-nquads`
  and `stream-import-nquads`) of a triple the graph already has with
  that graph name no longer scans the graph name's list of triples
  (`pushnew`), which took time linear in the size of that named graph
  for every repeated statement. An N-Quads file that repeats statements
  in a large named graph was quadratic: `stream-import-nquads` of
  `drugbank-500k.nq` (500 000 statements, 435 412 distinct triples, one
  graph name) took 197 s with the scan and takes 4.3 s without it.

- `sparql-via-algebra`: a group with two independent, separately
  filtered triple patterns (e.g. `?a ex:name ?x . FILTER(?x = "n0")
  ?b ex:name ?y . FILTER(?y = "n1")`) cross-joined the two patterns in
  full — O(n²) rows and memory — before either filter had a chance to
  prune anything, because every `FILTER` in a group was applied only
  after the whole group was joined. Filters are now applied as soon as
  a preceding triple, property-path triple, `BIND`, or `VALUES` in the
  same group has bound all of their variables, which can only discard
  the same rows sooner and never changes the result.
- `sparql-via-algebra`: a property path whose start or end was already
  bound by an earlier pattern in the same group (e.g. `?a ex:name "n0" .
  ?a ex:next+ ?z`) still evaluated as if that endpoint were free — a
  full scan from every node in the graph instead of the cheap indexed
  walk a bound endpoint allows — because a `Join`'s two sides were
  always evaluated independently before being combined. Worse than
  quadratic in practice; a chain of 400 nodes timed out at 20s where it
  now takes a few milliseconds. Scoped to path operators that can't
  exhibit SPARQL's zero-length-path edge case (`+` and `INV+` only —
  see the commit for why `*`/`?`/a zero-minimum `RANGE` are excluded).
- `sparql-via-algebra`: the same bound-endpoint evaluation now also
  covers `*` and `?` paths (e.g. `?a ex:name "n0" . ?a ex:next* ?z`,
  which timed out at 20 s on a 400-node chain and now takes about 1 ms;
  about 170 ms on 5,000 nodes). Their zero-length step is evaluated as
  SPARQL 1.1 §18.4 defines it: when both endpoints are variables it
  only matches nodes of the graph, so e.g. `VALUES ?v { 1 } ?v ex:p? ?v`
  still returns nothing on a graph that doesn't contain `1`. Paths whose
  operator can wrap a zero-length step deeper inside (`|`, `/`, `^`,
  `!`, `{n,m}`) are still evaluated as before. Path results are cached
  per endpoint value, so many left rows sharing one endpoint (e.g.
  instances of one class, `?x a ?c . ?c rdfs:subClassOf* ?s`) walk the
  path once.
- `sparql-via-algebra`: a `FILTER EXISTS` / `FILTER NOT EXISTS` is now
  evaluated once per distinct combination of values of the variables
  used in its group, instead of once per row. For example
  `?p ex:type ex:P . ?p ex:item ?i . FILTER NOT EXISTS { ?p ex:child+ ?x
  . ... }` evaluated the path once per `?i` row (O(n²) over n items) and
  now evaluates it once. An `EXISTS` whose group calls `RAND()`,
  `UUID()`, `STRUUID()` or `BNODE()` is still evaluated per row.
- `sparql-via-algebra`: a `Join` whose left side has no solutions no
  longer evaluates its right side (e.g. `?a ex:name "none" .
  ?a ex:next+ ?z` evaluated the path over the whole graph and then
  joined it with nothing). Side effect: an error that evaluating the
  right side would have signalled, such as a failing `SERVICE` call, is
  no longer signalled in that case.
- Regression in the filter-pushdown fix above: pushing a filter down
  split a chain of triples that share variables across the split point
  into two independently-evaluated `Join` operands, losing whatever an
  earlier triple in the chain had already pinned down for a later one
  (e.g. `?p ex:kind ex:Wanted . ?p ex:child ?k . ?k ex:sym ?ks .
  FILTER(...) ?p ex:child ?v . ...` — `?v` lost `?p`'s binding to one
  specific node and matched every child of every node instead). A
  filter is now only pushed to a point that doesn't cut a variable off
  from something still needed later in the same group; a fully-chained
  group falls back to applying it at the end, exactly as before
  pushdown existed.
- Regression in the filter-pushdown fix above: a FILTER after
  `VALUES ?v { UNDEF }` was applied before a later pattern that binds
  `?v`, so it saw `?v` unbound (e.g. `VALUES ?v { UNDEF }
  FILTER(BOUND(?v)) ?s ex:p ?v` returned no rows instead of one).
  Pushdown now only counts variables bound by triple patterns and
  property paths; VALUES and BIND can leave a variable unbound.

## [0.1.0] — 2026-04-15

First tagged release. See `git log v0.1.0` for history up to this point,
and `ROADMAP.md` for the status snapshot at the time.
