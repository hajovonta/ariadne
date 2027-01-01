# Export Formats

Additional export formats beyond N-Triples and Turtle.

## `export-json-ld`

```lisp
(export-json-ld graph)
```

Export graph as a JSON-LD string. Groups triples by subject into JSON objects with `@id`.

### Example

```lisp
(let ((g (make-graph :name "jld")))
  (add-triple g "http://ex.org/alice" "http://ex.org/name" "Alice")
  (export-json-ld g))
;; => "[{\"@id\":\"http://ex.org/alice\",\"http://ex.org/name\":\"Alice\"}]"
```

## `export-cytoscape-json`

```lisp
(export-cytoscape-json graph &key predicates center depth)
```

Export graph as Cytoscape.js compatible JSON elements array. Optionally filter by predicates, center on a node, or limit traversal depth.

## `export-nquads`

```lisp
(export-nquads graph)
```

Export graph as N-Quads string, including named graph information.

## `import-rdf-xml`

```lisp
(import-rdf-xml graph string &key base-uri string-literals reuse-bnode-labels)
```

Import RDF/XML data from a string (parsed with cxml-stp). A plain literal is stored as a Lisp string, or with `:string-literals t` as an `xsd:string` literal as `import-turtle` stores it. `:base-uri` is used for `rdf:about=""` and `rdf:resource=""`.

Blank nodes:

- `rdf:nodeID="x"` names the blank node `_:x` throughout the document. When the graph already has a node `_:x` (from an earlier import, say), the document's `x` names a fresh `_:rdfxmlN` instead, as the blank nodes of two documents are different nodes. With `:reuse-bnode-labels t` it is always `_:x`, the node the graph may already have.
- A node element without `rdf:about` or `rdf:nodeID`, and the object of a property element with `rdf:parseType="Resource"`, is a new blank node `_:rdfxmlN`. A node element nested in a property element is one node: the property's object and the subject of its own properties and type. The numbers count per graph (`clear-graph` starts them again) and skip labels the document writes with `rdf:nodeID` and nodes the graph already has.
- Imports into one graph run one after another, as for [`import-ntriples`](import-export.md#import-ntriples), so the documents that concurrent threads import into one graph keep their blank nodes apart.

## `import-json-ld`

```lisp
(import-json-ld graph string &key reuse-bnode-labels)
```

Import JSON-LD data from a string. Supports roundtrip with `export-json-ld`.

Blank nodes: `export-json-ld` writes a blank node as a `"_:x"` string, as the `@id` of its object and as a bare string value where it is an object. On import, a `"_:x"` string as an `@id`, an `{"@id": "_:x"}` value, an `@type` or a bare string value names one node throughout the document. When the graph already has a node `_:x` (from an earlier import, say), the document's `_:x` names a fresh `_:anonN` instead, as for [`import-ntriples`](import-export.md#import-ntriples), so importing one `export-json-ld` output twice into a graph gives two copies of its blank nodes. With `:reuse-bnode-labels t` it is always `_:x`, the node the graph may already have. Imports into one graph run one after another, so the documents that concurrent threads import into one graph keep their blank nodes apart.
