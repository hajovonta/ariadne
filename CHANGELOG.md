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
  470/481. The 11 failures need lexical forms, which Ariadne doesn't keep
  (`"01"^^xsd:integer` is `1`; `"1"^^xsd:boolean` is stored as false).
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
- SHACL: the runners check only that `sh:conforms` is correct, which the
  W3C SHACL test suite calls partial compliance. The docs now say so
  instead of "100% conformance". Full validation reports are not
  compared yet. Turtle: the W3C syntax tests are run (209/209 positive,
  82/82 negative); evaluation results are not compared yet.

### Changed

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

### Fixed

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

### Performance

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
