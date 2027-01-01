# Export Formats

Additional export formats beyond N-Triples and Turtle.

## `export-json-ld`

```lisp
(export-json-ld graph)
```

Export graph as a JSON-LD string: an array with one node object per subject, with `@id` the subject.

- `rdf:type` objects that are IRIs or blank nodes are the `@type` of the node object (an `rdf:type` literal is written under the `rdf:type` IRI as a key).
- Every other predicate is a key. A key with one value has that value, a key with several values (`ex:a ex:p 1, 2`) has an array of them, and so has `@type` with several types.
- An `rdf-literal` is a JSON-LD value object with its lexical form: `{"@value": "hi", "@language": "en"}` for a language-tagged literal, `{"@value": "s"}` for an `xsd:string` literal and `{"@value": "01", "@type": "http://www.w3.org/2001/XMLSchema#integer"}` for any other datatype, so a non-canonical lexical form stays as it is.
- A blank node is `{"@id": "_:x"}`, a string containing `://` is `{"@id": ...}`, and other bare Lisp values are JSON values as before: a string is a JSON string, a number a JSON number, `T` and `NIL` `true` and `false`.

`import-json-ld` reads the output back into the same triples (blank nodes up to renaming when the target graph already has the labels). The exception is a bare Lisp number that is not an integer or a double float: it is written as a JSON number, which reads back as a double float (`1.5` as `1.5d0`, `1/3` as `0.3333333333333333d0`).

### Example

```lisp
(let ((g (make-graph :name "jld")))
  (add-triple g "http://ex.org/alice" "http://ex.org/name" "Alice")
  (export-json-ld g))
;; => "[{\"@id\":\"http://ex.org/alice\",\"http://ex.org/name\":\"Alice\"}]"

(let ((g (make-graph)))
  (import-turtle g "<http://ex.org/a> <http://ex.org/p> \"hi\"@en, 42 .")
  (export-json-ld g))
;; => "[{\"@id\":\"http://ex.org/a\",\"http://ex.org/p\":[{\"@value\":\"hi\",\"@language\":\"en\"},{\"@value\":\"42\",\"@type\":\"http://www.w3.org/2001/XMLSchema#integer\"}]}]"
;;    (the order of values and keys follows the graph's index order)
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

Import RDF/XML data from a string of any string type (a `base-string` too). The document is parsed with cxml-stp. A plain literal is stored as a Lisp string, or with `:string-literals t` as an `xsd:string` literal as `import-turtle` stores it. `:base-uri` is used for `rdf:about=""` and `rdf:resource=""`.

Blank nodes:

- `rdf:nodeID="x"` names the blank node `_:x` throughout the document. When the graph already has a node `_:x` (from an earlier import, say), the document's `x` names a fresh `_:rdfxmlN` instead, as the blank nodes of two documents are different nodes. With `:reuse-bnode-labels t` it is always `_:x`, the node the graph may already have.
- A node element without `rdf:about` or `rdf:nodeID`, and the object of a property element with `rdf:parseType="Resource"`, is a new blank node `_:rdfxmlN`. A node element nested in a property element is one node: the property's object and the subject of its own properties and type. The numbers count per graph (`clear-graph` starts them again) and skip labels the document writes with `rdf:nodeID` and nodes the graph already has.
- Imports into one graph run one after another, as for [`import-ntriples`](import-export.md#import-ntriples), so the documents that concurrent threads import into one graph keep their blank nodes apart.

## `import-json-ld`

```lisp
(import-json-ld graph string &key reuse-bnode-labels)
```

Import JSON-LD data from a string: an array of node objects, as `export-json-ld` writes them. For every node object with an `@id`:

- `@type` is a string or an array of strings, one `rdf:type` triple each.
- Every other key gives one triple per value: the value itself, or each element of an array.
- A value object is a literal. `{"@value": "hi", "@language": "EN"}` is the language-tagged literal `"hi"@en` (tags in lower case, as the other importers store them). `{"@value": "01", "@type": D}` is the typed literal with that lexical form, read as `import-ntriples` reads `"01"^^<D>` (so it has the value 1 and keeps the form `"01"`); a JSON number or boolean as `@value` with an `@type` gives its lexical form first. `{"@value": "s"}` is an `xsd:string` literal, and `{"@value": 5}` or `{"@value": true}` without `@type` the bare Lisp value.
- `{"@id": x}` is the IRI or blank node `x`. A JSON string is a bare Lisp string (a `"_:x"` string a blank node), a JSON number or boolean the Lisp value, as in earlier versions.
- A JSON `null`, or `{"@value": null}`, gives no triple. Any other JSON object (such as `{"@list": ...}` or a nested node object without `@id`) and an array inside an array signal an error.

Blank nodes: `export-json-ld` writes a blank node as a `"_:x"` string as the `@id` of its node object and as `{"@id": "_:x"}` where it is an object. On import, a `"_:x"` string as an `@id`, an `{"@id": "_:x"}` value, an `@type` or a bare string value names one node throughout the document. When the graph already has a node `_:x` (from an earlier import, say), the document's `_:x` names a fresh `_:anonN` instead, as for [`import-ntriples`](import-export.md#import-ntriples), so importing one `export-json-ld` output twice into a graph gives two copies of its blank nodes. With `:reuse-bnode-labels t` it is always `_:x`, the node the graph may already have. Imports into one graph run one after another, so the documents that concurrent threads import into one graph keep their blank nodes apart.
