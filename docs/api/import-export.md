# Import / Export

Functions for reading and writing RDF serialization formats.

[← Back to API Reference](../api-reference.md)

---

## import-ntriples

```lisp
(import-ntriples g string &key reuse-bnode-labels) → integer
```

Import N-Triples from a string. Returns the number of triples the document writes, comments and blank lines not counted; a triple the graph already has, or one the document writes twice, is counted each time. Supports URIs, typed literals, language-tagged strings, and blank nodes. Each triple new to the graph fires its `on-match` triggers and `:add` graph events and is written to its transaction log, as with `add-triple`; this holds for every importer.

Blank nodes: a label the document writes (`_:b0`) names one node throughout the document. The blank nodes of two documents are different nodes, as RDF defines: when G does not have a node `_:b0` yet, the label is kept as written; when G already has one (from an earlier import, say), the document's `_:b0` names a fresh `_:anonN` instead, one that is not a label the document wrote before and not a node of G. So importing two N-Triples dumps that both use `_:b0` into one graph gives two blank nodes, `_:b0` and `_:anon1`. With `:reuse-bnode-labels t` a written label is always kept, so it names the node G already has (the behaviour of earlier versions, for documents that are meant to share nodes, such as one document imported in chunks). `import-ntriples-file`, `import-nquads`, `stream-import-ntriples` and `stream-import-nquads` follow the same rule, with one mapping for the whole string or file.

Imports into one graph run one after another: every importer (`import-ntriples`, `import-ntriples-file`, `import-nquads`, the `stream-import-` functions, `import-turtle`, `import-rdf-xml` and `import-json-ld`) holds an import lock of the graph for the whole import, so the documents that concurrent threads import into one graph keep their blank nodes apart. Imports into different graphs run in parallel, and `add-triple` does not take the import lock. What is and is not safe when threads share a graph is in [Thread Safety](../query-language.md#19-thread-safety).

```lisp
(import-ntriples g
  "<http://example.org/alice> <http://xmlns.com/foaf/0.1/knows> <http://example.org/bob> .
   <http://example.org/alice> <http://xmlns.com/foaf/0.1/age> \"30\"^^<http://www.w3.org/2001/XMLSchema#integer> .")

;; Typed literals are parsed: "30"^^xsd:integer becomes an rdf-literal
;; whose value is the CL integer 30
(triple-object (first (get-triples g :predicate "http://xmlns.com/foaf/0.1/age")))
;; => #<rdf-literal 30^^http://www.w3.org/2001/XMLSchema#integer>
(rdf-literal-value *)
;; => 30
```

A literal is an interned `rdf-literal` with a value, a datatype and a language tag. When its lexical form is not the one Ariadne prints for its value (`"030"^^xsd:integer`, `"1.0e0"^^xsd:double`, `"1"^^xsd:boolean`), the literal also keeps that form (`rdf-literal-lexical`), and it is a different term from the literal written in the canonical form: `"030"` and `"30"` are two triples, both with the value 30. `(literal-lexical-form lit)` returns the lexical form either way, and the exporters write it. An `xsd:integer`, `xsd:decimal`, `xsd:float`, `xsd:double` or `xsd:boolean` literal whose lexical form is not valid for its datatype (`"none"^^xsd:boolean`, `"1/2"^^xsd:decimal`) is ill-typed: its value is the lexical string.

Numbers: the value of an `xsd:integer` literal is a Lisp integer; the value of an `xsd:decimal`, `xsd:float` or `xsd:double` literal is a single float (a double float when the number is too large for a single float, such as `1e40`), so `rdf-literal-value` of `"0.1234567891"^^xsd:decimal` is `0.12345679`. This stays so for compatibility. The lexical form keeps every digit (`literal-lexical-form` gives `"0.1234567891"`), and SPARQL and SHACL compute with it: a decimal as the exact rational it writes, a double as the nearest double float (see [Numbers in SPARQL](sparql-parser.md#numbers)). An `xsd:double` or `xsd:float` literal written `INF`, `+INF`, `-INF`, `NaN` or beyond the float range (`1e400`) keeps that string as its value; SPARQL and SHACL compute with it as the float infinity or NaN. An `xsd:decimal` beyond the double range (about 1.8e308) written with digits after the decimal point keeps its lexical form, a string, as its value; SPARQL and SHACL compute with its exact value.

```lisp
(import-ntriples g "<http://example.org/bob> <http://xmlns.com/foaf/0.1/age> \"030\"^^<http://www.w3.org/2001/XMLSchema#integer> .")
(let ((lit (triple-object (first (get-triples g :subject "http://example.org/bob")))))
  (list (rdf-literal-value lit) (rdf-literal-lexical lit) (literal-lexical-form lit)))
;; => (30 "030" "030")
(rdf-literal-lexical (intern-literal 30 +xsd-integer+))
;; => NIL
```

---

## import-ntriples-file

```lisp
(import-ntriples-file g path &key reuse-bnode-labels) → integer
```

Import N-Triples from a file path, reading it line by line. Returns the number of triples the file writes, counted as for [`import-ntriples`](#import-ntriples). Blank node labels are per file as for `import-ntriples`.

```lisp
(import-ntriples-file g #p"/data/dbpedia-cities.nt")
```

---

## export-ntriples

```lisp
(export-ntriples g) → string
```

Export all triples as an N-Triples format string, one triple per line.

- A string starting with `_:` is a blank node, written with its label when that is a valid N-Triples label, else with a fresh `_:bN` that no other node uses. Any other string is an IRI, in object position too (Ariadne stores IRIs as strings), so `(add-triple g s p "Al")` writes `<Al>`; use `intern-literal` for string literals.
- IRIs are written as `<...>`, with the characters IRIREF does not allow (spaces, control characters, `<`, `>`, `"`, `{`, `}`, `|`, `^`, `` ` `` and backslash) as `\uXXXX` escapes. Such a string is not a valid IRI. `import-ntriples` reads the escapes back as the characters; `import-turtle` rejects the escapes for a space, `<` and `>` and reads the others back, and other parsers may reject all of them.
- Literals keep their lexical form, datatype and language tag. Bare Lisp values are literals: `T` and `NIL` are `xsd:boolean` true and false, an integer an `xsd:integer`, a double float an `xsd:double` (`1.5d0` is `"1.5"^^xsd:double`), a single float or a ratio an `xsd:decimal` in decimal notation (`1/4` is `"0.25"`, `1.0e20` is `"100000000000000000000.0"`; a ratio with no finite decimal expansion, such as `1/3`, is rounded to 20 digits after the point). These are the datatypes SPARQL `DATATYPE` gives such values. A float infinity or NaN is the `xsd:double` `INF`, `-INF` or `NaN`. Strings are escaped: `\\`, `\"`, `\n`, `\r`, `\t`, and other control characters as `\uXXXX`.

`import-ntriples` reads the output back into an isomorphic graph (checked for the 209 W3C Turtle syntax test files).

```lisp
(add-triple g "http://example.org/alice" "http://example.org/knows" "http://example.org/bob")
(export-ntriples g)
;; => "<http://example.org/alice> <http://example.org/knows> <http://example.org/bob> .\n"
```

---

## import-turtle

```lisp
(import-turtle g string &key base-uri graph-name bnode-counter-start reuse-bnode-labels)
```

Import Turtle format from a string. Supports `@prefix` / `PREFIX`, `@base` / `BASE`, semicolons, commas, `a` shorthand, quoted strings, numbers, blank nodes, collections and long literals. W3C Turtle test suite: 209/209 positive and 82/82 negative syntax tests, 132/132 evaluation tests (see [conformance](../conformance.md#turtle)). The return value is not a triple count (it is NIL); use `triple-count` on G.

Relative IRIs are resolved against `:base-uri`, then against the `@base` / `BASE` in scope, as RFC 3986 section 5.2 says (`<../x>`, `</x>` and `<#x>` work; the fragment of a base IRI is dropped, so `<x>` with base `http://example.org/data#` is `http://example.org/x`). Prefix IRIs are resolved the same way. Without any base IRI a relative IRI stays as it is written. `\u` / `\U` escapes in IRIs and reserved character escapes in prefixed names (`ex:a\~b`) stand for the character; an escape for a space, `<` or `>` (`\u0020`, `\u003C`, `\u003E`) is an error.

With `:graph-name` every triple of the document goes into that named graph, including the triples of `[ ... ]` and `( ... )` at any depth.

Blank nodes are strings starting with `_:`:

- A blank node label written in the document (`_:x`) names one node throughout the document. The blank nodes of two documents are different nodes, as RDF defines: when G does not have a node `_:x` yet, the label is kept as written; when G already has one (from an earlier import, say), the document's `_:x` names a fresh `_:anonN` instead. So importing `_:x ex:p 1 .` and then `_:x ex:p 2 .` into one graph gives two blank nodes, `_:x` and `_:anon1`. With `:reuse-bnode-labels t` a written label is always kept, so it names the node G already has (the behaviour of earlier versions, for documents that are meant to share nodes).
- A `[ ... ]` node gets a generated label `_:anonN` and each node of a `( ... )` collection a label `_:listN`. For the first import into a graph the first number is `:bnode-counter-start` plus one (the default 0 gives `_:anon1` or `_:list1`, `:bnode-counter-start 10` gives `_:anon11`), and each further generated label takes the next number. Numbering continues across imports into the same graph: each number is also greater than every number import-turtle generated for G before (per kind, `anon` or `list`), so an import does not have to probe past the labels earlier imports made. A generated label never equals a label written anywhere in the same document, a blank node already in G (as subject, predicate, object or named graph) or the `:graph-name`; such a number is skipped. So two imports into one graph that both use `[ ]` get two blank nodes (`_:anon1` and `_:anon2`). `clear-graph` (and so a transaction rollback and SPARQL `CLEAR`) starts the numbering of G again, so the labels of the first import into a graph, or the first after `clear-graph`, are the same as in earlier versions.
- Imports into one graph run one after another (see [`import-ntriples`](#import-ntriples)), so the documents that concurrent threads import into one graph keep their blank nodes apart.

```lisp
(import-turtle g
  "@prefix foaf: <http://xmlns.com/foaf/0.1/> .
   @prefix ex: <http://example.org/> .
   ex:alice foaf:name \"Alice\" ;
            foaf:knows ex:bob , ex:charlie .")
;; Imports 3 triples
```

---

## export-turtle

```lisp
(export-turtle g) → string
```

Export all triples as Turtle. For a graph whose terms are valid RDF terms, `import-turtle` reads the output back into an isomorphic graph: the same IRIs, literals with the same lexical form, datatype and language tag, and blank nodes up to renaming. This is checked for the 209 W3C Turtle syntax test files and for the validation reports of the W3C SHACL tests (see [conformance](../conformance.md#turtle)).

How terms are written:

- A string starting with `_:` is a blank node. Any other string is an IRI in subject and predicate position. In object position a string is an IRI only when it starts with a scheme (letters, digits, `+`, `-` or `.` after a first letter, then `:`, as in `http:`, `urn:`, `mailto:`) and contains no character IRIREF does not allow (whitespace and other characters up to U+0020, `<`, `>`, `"`, `{`, `}`, `|`, `^`, `` ` ``, backslash) and no other control character (U+007F to U+009F); otherwise it is written as a plain string literal, so `(add-triple g s p "Al")` writes `"Al"`, the string `ID:<1>` is written as `"ID:<1>"`, and both read back as `xsd:string` literals. `export-ntriples` writes every such string as an IRI.
- Literals keep their lexical form (`"01"^^xsd:integer` and `"none"^^xsd:boolean` stay as they are), language tag and datatype; `xsd:string` literals have no `^^`. The bare forms `1`, `1.5` and `1e3` are used only when the lexical form is a Turtle integer, decimal or double of exactly that datatype, so `"1.5"^^xsd:double` stays quoted. Bare Lisp values are written as `export-ntriples` writes them (`T` and `NIL` as `true` and `false`, a double float as an `xsd:double`, a single float or a ratio as an `xsd:decimal`). Strings are escaped as in `export-ntriples`.
- IRIs are written as prefixed names or as `<...>`. `@prefix` lines are declared for IRI bases (up to the last `/` or `#`) that occur at least twice, datatype IRIs included, with well-known labels (`rdf`, `rdfs`, `owl`, `xsd`, `sh`, `foaf`, `dct`, `dc`, `schema`, `ex`) or `ns1`, `ns2`, ...; only the prefixes the output uses are declared. An IRI is written with the longest matching prefix when the rest is a local name that needs no escapes (a letter, digit or `_` first, then letters, digits, `_`, `-`, `.` or `·`, not ending in `.`); an IRI whose rest contains `/`, `#`, `%`, `~`, `:` or a trailing `.` is written in full. Characters IRIREF does not allow are written as `\uXXXX` escapes, as in `export-ntriples`. Only a subject or predicate can need this (an object string with such characters is a string literal, see above). Such a string is not a valid IRI; `import-turtle` rejects the escapes for a space, `<` and `>` (`\u0020`, `\u003C`, `\u003E`) and reads the others (such as `\u005C`, `\u007C`, `\u0022`) back as the characters.
- A blank node that is the object of exactly one triple, is not a predicate and is not on a cycle of such nodes is written in place: as `( ... )` when it starts a well-formed collection (every node has exactly one `rdf:first` and one `rdf:rest` and nothing else, every rest node is such a node too, the last rest is `rdf:nil`), else as `[ ... ]`, or `[]` when it has no triples of its own. Other blank nodes are written with a label: their own when it is a valid Turtle label, else a fresh `_:bN`. A kept label such as `_:anon1` does not clash on import with the labels `import-turtle` generates for `[ ]` and `( )`, which skip every label the document writes.

The output is deterministic: prefixes are sorted by label, subjects IRIs first then blank nodes, each in sorted order, with `rdf:type` (written `a`) first, then the other predicates and the objects sorted. Predicates of one subject are separated by `;` and objects of one predicate by `,`.

```lisp
(import-turtle g "@prefix ex: <http://example.org/> .
@prefix foaf: <http://xmlns.com/foaf/0.1/> .
ex:alice a foaf:Person ;
  foaf:name \"Alice\"@en ;
  foaf:knows ex:bob , <urn:isbn:0451450523> ;
  ex:address [ ex:city \"Paris\" ] ;
  ex:tags ( \"a\" \"b\" ) ;
  ex:page <http://example.org/a/b> .")
(add-triple g "http://example.org/alice" "http://example.org/age" 30)
(add-triple g "http://example.org/alice" "http://example.org/score" 1.5d0)
(add-triple g "http://example.org/alice" "http://example.org/nick" "Al")
(export-turtle g)
;; => "@prefix ex: <http://example.org/> .
;;     @prefix foaf: <http://xmlns.com/foaf/0.1/> .
;;     @prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
;;
;;     ex:alice a foaf:Person ;
;;         ex:address [ ex:city \"Paris\" ] ;
;;         ex:age 30 ;
;;         ex:nick \"Al\" ;
;;         ex:page <http://example.org/a/b> ;
;;         ex:score \"1.5\"^^xsd:double ;
;;         ex:tags ( \"a\" \"b\" ) ;
;;         foaf:knows ex:bob, <urn:isbn:0451450523> ;
;;         foaf:name \"Alice\"@en .
;;     "
```

---

## import-nquads

```lisp
(import-nquads g string &key reuse-bnode-labels) → integer
```

Import N-Quads from a string. Like N-Triples but with an optional fourth element specifying the graph name, an IRI or a blank node. Returns the number of statements the document writes, counted as for [`import-ntriples`](#import-ntriples). Blank node labels, also those of graph names, are per document as for `import-ntriples`.

```lisp
(import-nquads g
  "<http://ex.org/a> <http://ex.org/knows> <http://ex.org/b> <http://ex.org/g1> .")
(named-graphs g)  ; => ("http://ex.org/g1")
```

---

## export-nquads

```lisp
(export-nquads g) → string
```

Export all triples as N-Quads format. Triples with graph names include the fourth element; triples without graph names are exported as plain N-Triples lines. Terms are written as `export-ntriples` writes them: subjects, predicates and graph names are IRIs or blank nodes (`_:label`), objects IRIs, blank nodes or literals.

```lisp
(add-quad g "a" "b" "c" "http://example.org/g1")
(export-nquads g)
;; => "<a> <b> <c> <http://example.org/g1> .\n"

(add-quad g2 "_:s" "http://example.org/p" "_:o" "http://example.org/g1")
(export-nquads g2)
;; => "_:s <http://example.org/p> _:o <http://example.org/g1> .\n"
```

---

## stream-import-ntriples

```lisp
(stream-import-ntriples g path &key reuse-bnode-labels) → integer
```

Stream N-Triples from a file line by line. Memory-efficient for large files that don't fit as strings: besides the graph, it keeps only a table of the blank node labels the file writes. Returns the number of triples the file writes, counted as for [`import-ntriples`](#import-ntriples). Blank node labels are per file as for `import-ntriples`, with one mapping for the whole file. It adds each triple with `add-triple`, so graph events and triggers fire, as they do for `import-ntriples-file`.

```lisp
(stream-import-ntriples g #p"/data/large-dataset.nt")
;; Processes millions of lines without loading entire file into memory
```

---

## stream-import-nquads

```lisp
(stream-import-nquads g path &key reuse-bnode-labels) → integer
```

Stream N-Quads from a file line by line, as [`import-nquads`](#import-nquads) reads a string: a statement with a fourth element goes into that named graph (an IRI or a blank node). Returns the number of statements the file writes, counted as for [`import-ntriples`](#import-ntriples). Blank node labels, also those of graph names, are per file, with one mapping for the whole file.

```lisp
(stream-import-nquads g #p"/data/drugbank-full.nq")
```
