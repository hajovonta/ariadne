# Ariadne

A **graph database** in Common Lisp with SPARQL 1.1 queries, SHACL validation, Gremlin-style traversal, RDF import/export, property graph support, inference rules, graph analytics, and Graphviz visualization. W3C test results: [docs/conformance.md](docs/conformance.md).

## Key Features

### Storage & Indexing
- **Triple Store** — Compact flat indexes (7 hash tables) for O(1) lookups. Tested to 3.6M triples.
- **Thread Safety** — A lock per graph for writes (`add-triple`, `remove-triple`, `clear-graph`, imports); reads take no lock, so readers and writers of one graph need their own coordination ([details](docs/query-language.md#19-thread-safety))
- **Disk-Backed Persistence** — Append-only txlog backing store with auto-persist on every mutation
- **Graph Partitioning** — Hash-based subject partitioning across N stores with fan-out queries
- **Named Graphs** — Quad store with GRAPH clause for multi-graph queries

### Query & Pattern Matching
- **W3C SPARQL 1.1** — SELECT, ASK, CONSTRUCT, DESCRIBE, WHERE, FILTER, OPTIONAL, UNION, NOT EXISTS, MINUS, BIND, VALUES, GRAPH, subqueries, FROM. W3C SPARQL 1.1 query test suite, 13 evaluation and syntax categories: 328/328 with full results compared; W3C SPARQL 1.0 query suite: 481/481 ([what is and isn't covered](docs/conformance.md))
- **SPARQL String Parser** — Execute standard SPARQL query strings directly, including `DESCRIBE`
- **SPARQL 1.1 Update** — All operations: `INSERT DATA`, `DELETE DATA`, `DELETE WHERE`, `DELETE`/`INSERT ... WHERE` with `WITH`, `USING`, `USING NAMED` and `GRAPH`, `LOAD`, `CLEAR`, `DROP`, `CREATE`, `ADD`, `MOVE`, `COPY`, `SILENT`, on a default graph plus named graphs, via `sparql-update` (`LOAD` only for the IRI schemes the caller allows) and the HTTP endpoint (default graph only, no `LOAD`). W3C SPARQL 1.1 Update tests: 157/157 ([what is and isn't checked](docs/conformance.md#sparql-11-update))
- **SPARQL SERVICE** — Federated queries to remote SPARQL endpoints via Drakma
- **Aggregation** — `GROUP BY` with `HAVING`, `COUNT`, `SUM`, `AVG`, `MIN`, `MAX`, `GROUP_CONCAT`, `SAMPLE`
- **Property Paths** — Transitive (`+`), Kleene star (`*`), zero-or-one (`?`), inverse, alternative, bounded, sequence
- **Full-Text Search** — Inverted index over literals with case-insensitive multi-word AND matching

### Graph Models
- **Property Graph Layer** — Nodes with labels and properties, typed edges, neighbor queries
- **Gremlin-style Traversal** — Chainable steps: `out`, `in`, `both`, `has`, `values`, path tracking, shortest path

### Reasoning & Validation
- **Inference Rules** — Forward-chaining rule engine with fixed-point evaluation
- **OWL/RDFS Reasoning** — subClassOf, subPropertyOf, domain/range, inverseOf, transitiveProperty, symmetricProperty, sameAs
- **Schema Validation** — Class/property type and cardinality constraints
- **SHACL Validation** — W3C Shapes Constraint Language, with validation results as plists or as a `sh:ValidationReport` graph: the full validation report matches on 98/98 core and 23/23 SPARQL tests, and `sh:conforms` is correct on 98/98 and 23/23 ([details](docs/conformance.md#shacl))
- **Duplicate Detection** — Jaccard bigram similarity for near-duplicate entities

### Import & Export
- **RDF Import** — N-Triples, Turtle (W3C tests: 209/209 positive syntax, 82/82 negative syntax, 132/132 evaluation), N-Quads, RDF/XML, JSON-LD
- **RDF Export** — N-Triples, Turtle, N-Quads, JSON-LD, Cytoscape JSON, DOT/Graphviz
- **Streaming Import** — Line-by-line import for large files (~100K triples/sec)
- **Blank Node Skolemization** — Replace blank nodes with stable `/.well-known/genid/` URIs

### Visualization & Web
- **Graphviz Rendering** — dot/neato/fdp/circo/twopi/sfdp engines with predicate filtering
- **Web Explorer** — Interactive Cytoscape.js graph viewer with type-colored nodes, predicate/type filtering, node details panel, right-click context menu (expand/collapse/hide/pin), SPARQL query panel, live CONSTRUCT display, PNG/SVG export, shareable URLs, dark/light theme, keyboard shortcuts, multiple layouts with spacing control
- **SPARQL Endpoint** — HTTP server at `/sparql` and `/update` (Hunchentoot)

### Operations & Durability
- **Transactions** — Snapshot-based rollback with `with-transaction` macro
- **Persistence** — Save/load graphs with full type preservation
- **Transaction Log** — Append-only log for incremental persistence and crash recovery
- **Backup/Restore** — Timestamped versioned snapshots
- **Graph Versioning** — Named checkpoints with temporal queries via `query-at-version`
- **Graph Events/Webhooks** — Callbacks and HTTP POST notifications on graph mutations (Drakma)
- **Query Pagination** — Cursor-based iteration over large result sets
- **Profiling** — Query timing, graph statistics, memory usage reporting
- **Graph Analytics** — PageRank, connected components, degree centrality, clustering coefficient
- **Prefix Registry** — Register short prefixes for use across all operations

## Quick Start

```lisp
(ql:quickload :ariadne)
(use-package :ariadne)

;; Create a graph and add some data
(defparameter *g* (make-graph :name "social"))

(add-triple *g* "alice" "knows" "bob")
(add-triple *g* "bob" "knows" "charlie")
(add-triple *g* "alice" "age" 30)
(add-triple *g* "bob" "age" 25)
(add-triple *g* "charlie" "age" 35)

;; Query: who does alice know?
(query *g* '(select (?who)
             (where ("alice" "knows" ?who))))
;; => (("bob") ("charlie"))

;; Query: friends of friends with age > 30
(query *g* '(select (?fof ?age)
             (where ("alice" "knows" ?friend)
                    (?friend "knows" ?fof)
                    (?fof "age" ?age))
             (filter (> ?age 30))))
;; => (("charlie" 35))

;; Transitive closure: all reachable people
(query *g* '(select (?person)
             (where ("alice" (+ "knows") ?person))))
;; => (("bob") ("charlie"))

;; Inference: derive new knowledge
(defrule *g* :symmetric-knows
  :when '((?a "knows" ?b))
  :then '((?b "knows" ?a)))
(apply-rules *g*)
;; Now: (has-triple-p *g* "bob" "knows" "alice") => T

;; Graphviz export
(export-dot *g* :file #p"social.dot")
```

## Installation

```bash
cd ~/quicklisp/local-projects/
git clone https://github.com/hajovonta/ariadne.git ariadne
```

```lisp
(ql:quickload :ariadne)
```

Tested on SBCL and ECL.

## Dependencies

- **cl-ppcre** — Regular expressions (SPARQL REGEX, Turtle parsing, SHACL pattern matching)
- **bordeaux-threads** — Thread-safe concurrent access
- **hunchentoot** — SPARQL HTTP endpoint
- **drakma** — SPARQL SERVICE federation, graph event webhooks
- **com.inuoe.jzon** — JSON-LD import/export, SPARQL JSON results
- **local-time** — xsd:dateTime handling in SHACL and typed literals
- **ironclad** — Cryptographic hash functions (MD5, SHA1, SHA256, SHA384, SHA512)
- **babel** — Portable string-to-octets encoding for hash digest inputs
- **cxml-stp** — RDF/XML parsing

## Running Tests

```lisp
(ql:quickload :ariadne-tests)
(ariadne/tests:run-all-tests)

;; Run a specific suite
(ariadne/tests:run-suite :triple-store)
(ariadne/tests:run-suite :query-dsl)
(ariadne/tests:run-suite :traversal)
(ariadne/tests:run-suite :inference)
```

### Test Suites

| Suite | Description |
|-------|-------------|
| `:triple-store` | Core add/remove/query operations, deduplication, enumeration |
| `:indexing` | SPO/POS/OSP index consistency and lookups |
| `:property-graph` | Nodes, edges, labels, properties, neighbors |
| `:query-dsl` | SELECT/WHERE/FILTER/OPTIONAL/UNION/ORDER BY/LIMIT |
| `:query-advanced` | GROUP BY, HAVING, ASK, CONSTRUCT, BIND, NOT EXISTS, MINUS, property paths |
| `:query-extended` | Inverse paths, Kleene star, DESCRIBE, REGEX |
| `:subqueries` | VALUES inline data, subqueries in WHERE and FILTER |
| `:sparql-patterns` | Pattern matching, multi-pattern joins, unification |
| `:traversal` | Graph walking, path tracking, shortest path, cycle detection |
| `:transactions` | Commit, rollback, snapshot isolation |
| `:inference` | Forward-chaining rules, RDFS subclass, symmetric, transitive, fixed-point |
| `:graph-export` | DOT/Graphviz export, predicate filter, subgraph, file output |
| `:import-export` | N-Triples, Turtle, N-Quads parsing and serialization |
| `:turtle-real-world` | Real-world Turtle: 'a' shorthand, booleans, long literals, comments |
| `:turtle-export` | Proper Turtle export with prefixes, semicolons, commas |
| `:w3c-turtle` | W3C Turtle tests: syntax (209/209 positive, 82/82 negative) and evaluation (132/132 parsed graphs isomorphic to the expected N-Triples) |
| `:streaming-import` | Line-by-line N-Triples/N-Quads import for large files |
| `:repl-formatting` | Pretty-print query results as aligned tables |
| `:error-handling` | Graceful errors for malformed input, bad queries, persistence |
| `:examples` | Example datasets and queries |
| `:graph-analytics` | PageRank, connected components, degree centrality, clustering |
| `:remaining-sparql` | Sequence paths, GROUP_CONCAT, SAMPLE |
| `:reactive` | Reactive triggers on pattern match |
| `:persistence` | Save/load with type preservation |
| `:edge-cases` | Unicode, emoji, empty graphs, stress tests, mixed types |
| `:named-graphs` | Named graphs: quads, GRAPH clause |
| `:sparql-parser` | SPARQL string parser |
| `:sparql-parser-extended` | CONSTRUCT, OPTIONAL, UNION, GROUP BY, HAVING, OFFSET |
| `:sparql-parser-paths` | Property paths and BIND in SPARQL parser |
| `:sparql-filter-extended` | FILTER: boolean operators, NOT, BOUND, isLiteral, true/false |
| `:sparql-evaluation` | Algebra evaluator: EXISTS with inner FILTERs, nested EXISTS, N-ary UNION, property paths in joins and EXISTS, zero-length paths, evaluation cost |
| `:sparql-update` | SPARQL UPDATE: INSERT DATA, DELETE DATA |
| `:sparql-update-11` | SPARQL 1.1 Update: request parser, named graphs, DELETE/INSERT WHERE, graph management, LOAD, counts, errors and SILENT |
| `:sparql-endpoint` | SPARQL HTTP endpoint |
| `:compact-index` | Compact index correctness |
| `:thread-safety` | Concurrent reads and writes |
| `:visualization` | Graph visualization via Graphviz |
| `:graph-operations` | Merge, diff, copy, export formats |
| `:web-server` | Web visualization server |
| `:owl-reasoning` | OWL/RDFS entailment rules |
| `:schema-validation` | Schema validation and constraints |
| `:export-formats` | JSON-LD and Cytoscape JSON export |
| `:rdf-xml` | RDF/XML import |
| `:json-ld-import` | JSON-LD import |
| `:profiling` | Query profiling and graph statistics |
| `:incremental-persistence` | Append-only transaction log |
| `:pagination` | Query result pagination |
| `:backup` | Backup/restore with versioning |
| `:prefix-registry` | Prefix registry for short URIs |
| `:memory-usage` | Memory usage reporting, intern tables release strings of dead graphs |
| `:skolemization` | Blank node skolemization |
| `:delete-where` | DELETE WHERE and SPARQL DESCRIBE |
| `:full-text-search` | Full-text search over literals |
| `:graph-versioning` | Graph versioning and temporal queries |

### W3C Conformance

| Standard | What is compared | Result |
|----------|------------------|--------|
| SPARQL 1.1 Query (13 categories) | Full results, including ORDER BY order | 328/328 |
| SPARQL 1.0 Query | Full results, including ORDER BY order | 481/481 |
| SPARQL 1.1 Update (13 categories) | Default and named graphs after each request up to isomorphism; syntax tests parse / reject | 157/157 |
| Turtle | Syntax tests parse / reject; evaluation tests: parsed graph isomorphic to the expected N-Triples, literals compared by lexical form | 209/209 positive, 82/82 negative, 132/132 evaluation |
| SHACL Core | Full validation report (full compliance); `sh:conforms` (partial compliance) | full 98/98; partial 98/98 |
| SHACL-SPARQL | Full validation report (full compliance); `sh:conforms` (partial compliance) | full 23/23; partial 23/23 |

What each runner checks, what is not run, and the known causes of the
failures: [docs/conformance.md](docs/conformance.md).

## Architecture

### Storage Model

Everything is stored as triples. The property graph layer uses reserved predicates (`:ariadne/type`, `:ariadne/label`, `:ariadne/prop/*`, etc.) to represent nodes, edges, and properties within the same triple store.

### Indexing

Three hash-table indexes provide O(1) lookups:

```
SPO: subject → predicate → object → triple    (find by subject)
POS: predicate → object → subject → triple     (find by predicate)
OSP: object → subject → predicate → triple     (find by object)
```

Any combination of bound/unbound positions is efficiently served by choosing the appropriate index.

### Query Execution

```
Query DSL expression
  → Parse clauses (where, filter, optional, union, bind, values, ...)
  → Expand property paths
  → Pattern matching with index-backed triple lookup
  → Logic variable unification and join
  → Subquery evaluation
  → NOT EXISTS / MINUS exclusion
  → BIND computed variables
  → Filter evaluation (safe, whitelisted)
  → GROUP BY + aggregation + HAVING
  → Projection, ordering, pagination
  → Results
```

### Module Structure

| File | Description |
|------|-------------|
| `ariadne.lisp` | Core triple store, indexes, graph operations |
| `pattern.lisp` | Logic variables, unification, pattern matching |
| `query.lisp` | SPARQL-like query DSL, property paths, subqueries, aggregation |
| `property-graph.lisp` | Node/edge/property layer |
| `traversal.lisp` | Gremlin-style traversal, shortest path |
| `transactions.lisp` | Snapshot-based transactions |
| `inference.lisp` | Forward-chaining rule engine |
| `graph-export.lisp` | DOT/Graphviz export |
| `analytics.lisp` | PageRank, connected components, degree centrality, clustering |
| `reactive.lisp` | Reactive triggers on pattern match |
| `import-export.lisp` | N-Triples, Turtle import/export, N-Quads |
| `streaming.lisp` | Line-by-line streaming import for large files |
| `repl.lisp` | REPL result formatting |
| `persistence.lisp` | Save/load to disk |
| `sparql-parser.lisp` | SPARQL 1.1 query string parsing (`sparql`, `parse-sparql`) |
| `sparql-algebra.lisp` | SPARQL 1.1 algebra evaluator (`sparql-via-algebra`) — what `sparql` runs on, and what the W3C conformance numbers above are measured against |

## Documentation

- **[Ariadne Query Language Reference](docs/query-language.md)** — Comprehensive guide to all query interfaces, with examples and complete API reference
- **[Changelog](CHANGELOG.md)** — Notable changes, including behavior changes to public functions

## License

MIT
