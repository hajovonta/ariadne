# Ariadne Roadmap

## Current Status (after v0.1.0, unreleased)

- **Unit tests**: 63 fiveam suites, all passing (`(ariadne/tests:run-all-tests)`)
- **W3C SPARQL 1.1 Query**: 328/328 in 13 categories with full results compared (until 2026-12-31 a runner that compared only row counts reported 328/328 while 262 passed; see [docs/conformance.md](docs/conformance.md))
- **W3C SPARQL 1.0 Query**: 470/481 (the 11 failures need literal lexical forms, which Ariadne doesn't keep)
- **W3C SPARQL 1.1 Update**: 157/157 (94 evaluation, 63 syntax); graph existence, errors and LOAD of real documents are checked by fiveam tests, not by the W3C tests (see [docs/conformance.md](docs/conformance.md#sparql-11-update))
- **W3C SHACL Core**: full validation report matches on 97/98 (full compliance; the failing test needs an ill-formed `xsd:boolean` literal kept), `sh:conforms` correct on 98/98 (partial compliance)
- **W3C SHACL-SPARQL**: full validation report matches on 23/23, `sh:conforms` correct on 23/23
- **W3C Turtle**: 209/209 positive and 82/82 negative syntax tests
- Import throughput: ~500K triples/sec (Turtle), ~100K triples/sec (N-Quads streaming)
- Scale: 3.6M triples in 34 seconds (drugbank full)
- Published at [github.com/hajovonta/ariadne](https://github.com/hajovonta/ariadne) (moved from Sourcehut)
- SHACL EARL report submitted to W3C: [data-shapes#854](https://github.com/w3c/data-shapes/pull/854)

## Distribution

- [ ] CI pipeline — the builds.sr.ht pipeline (`.build.yml`) no longer runs since the move to GitHub; a GitHub Actions workflow is needed
- [x] SHACL EARL report submitted to W3C
- [ ] Quicklisp submission — [requested](https://github.com/quicklisp/quicklisp-projects/issues/2572), waiting
- [ ] Documentation site with tutorials

## Future Directions

### Performance & Scale
- [ ] Lazy/streaming query evaluation — avoid materializing full result sets
- [ ] Index compression — reduce memory footprint for large graphs
- [ ] Parallel query execution — leverage multiple cores for independent BGPs
- [ ] Disk-backed B-tree indexes — handle graphs larger than RAM without full materialization

### Standards & Interoperability
- [x] SPARQL 1.1 Update: all operations, including INSERT/DELETE with WHERE patterns, LOAD and graph management (W3C Update tests 157/157)
- [ ] SPARQL 1.1 Graph Store HTTP Protocol
- [ ] RDF-star / SPARQL-star — quoted triples for statement-level metadata
- [ ] OWL 2 RL profile — extended reasoning beyond current RDFS/OWL subset
- [ ] TriG import/export

### Usability
- [ ] SPARQL query explain/plan — show execution strategy
- [ ] Interactive REPL with tab completion for predicates/subjects
- [ ] Graph diff visualization
- [ ] Import progress reporting for large files

### Ecosystem
- [ ] Portability testing — verify on CCL, ABCL (SBCL and ECL confirmed working)
- [ ] Benchmark suite — reproducible comparisons with other triplestores
- [ ] Example applications — knowledge graph construction, data validation pipelines

## Completed Phases

### Phase 1 — Core & Polish ✓
Triple store, query DSL, pattern matching, Gremlin traversal, property graph layer, inference rules, Turtle/N-Triples/N-Quads import/export, DOT export, transactions, persistence, REPL formatting, error handling.

### Phase 2 — W3C Turtle Conformance ✓
209/209 positive, 82/82 negative tests. Full URI/string/number/blank node/keyword validation.

### Phase 3 — Performance ✓
Streaming import, string interning, compact indexes, query planner, thread safety. 3.6M triples tested.

### Phase 4 — SPARQL Features ✓
Subqueries, sequence paths, GROUP_CONCAT, SAMPLE, named graphs, GRAPH clause.

### Phase 5 — Differentiation ✓
Reactive triggers, graph analytics (PageRank, connected components, degree centrality, clustering), SPARQL string parser, Graphviz visualization.

### Phase 6 — Web & Visualization ✓
Hunchentoot server, Cytoscape.js frontend, JSON endpoints, layout options, predicate filtering, search.

### Phase 7 — Export & Operations ✓
merge/diff/copy graphs, N-Quads/JSON-LD/Cytoscape JSON export.

### Phase 8 — Validation ✓
Schema validation, cardinality constraints, duplicate detection.

### Phase 9 — Interoperability ✓
SPARQL HTTP endpoint, OWL/RDFS reasoning, RDF/XML import, JSON-LD import.

### Phase 10 — Scale & Operations ✓
Disk-backed persistence, transaction log, graph partitioning, profiling, backup/restore, pagination.

### Phase 11 — Query Completeness ✓
SPARQL UPDATE, CONSTRUCT, GROUP BY/HAVING, OPTIONAL/UNION/BIND, property paths, DELETE WHERE, DESCRIBE, SERVICE federation.

### Phase 12 — SHACL ✓
W3C SHACL Core 97/98 and SHACL-SPARQL 23/23 at full compliance (validation report), 98/98 and 23/23 at partial compliance (`sh:conforms`). Custom constraint components, pre-binding per B.3.4.2, ASK/SELECT validators.

### Phase 13 — Full SPARQL 1.1 Conformance ✓
Algebra-based evaluator, FROM clause, CONSTRUCT collections, GROUP BY expression scope, RDF collections in WHERE. W3C query tests: 328/328 in 13 categories with full results compared (the 328/328 reported before 2026-12-31 compared only row counts; 262 passed then).
