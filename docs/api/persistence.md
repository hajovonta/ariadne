# Persistence

Save and load graphs to disk using CL's print/read for full type preservation.

[← Back to API Reference](../api-reference.md)

---

## save-graph

```lisp
(save-graph g path) → pathname
```

Save the entire graph to a file. Uses CL's `print` for serialization: strings, numbers, symbols, keywords and lists survive the roundtrip, and so do RDF literals (datatype, language tag and lexical form). The graph name is preserved. The named graphs triples were added to (the `:graph-name` of `add-triple`) are not saved.

```lisp
;; Save to file
(save-graph g #p"~/data/social.ariadne")

;; Overwrite existing
(save-graph g #p"~/data/social.ariadne")

;; Use with transactions for safe saves
(with-transaction (g)
  (add-triple g "new" "data" "here")
  (save-graph g #p"~/data/social.ariadne"))
```

---

## load-graph

```lisp
(load-graph path) → graph
```

Load a graph from a file previously saved with `save-graph`. Returns a new graph object with the triples and the graph name restored. RDF literals are read back as the same interned (`eq`) literals that the importers and SPARQL make, so `has-triple-p` and SPARQL queries find them.

The file is read with `*read-eval*` off and the standard readtable, so it can't run code: after `#.` only the four SBCL float infinity constants (`SB-EXT:DOUBLE-FLOAT-POSITIVE-INFINITY` and the like) are accepted, and anything else signals a reader error.

```lisp
;; Load and use
(defparameter *g* (load-graph #p"~/data/social.ariadne"))
(graph-name *g*)     ; => "social"
(triple-count *g*)   ; => 1551

;; Roundtrip verification
(save-graph g #p"/tmp/test.ariadne")
(let ((g2 (load-graph #p"/tmp/test.ariadne")))
  (= (triple-count g) (triple-count g2)))  ; => T
```

---

## File format

`save-graph` writes one Lisp form, `(:name NAME :triples ENTRIES)`. The transaction log (`start-txlog`, [txlog.md](txlog.md)) and disk-backed graphs (`open-disk-graph`) write one form per change, `(OP . ENTRY)`, where OP is `:add` or `:remove`. Each ENTRY is one of:

- `(SUBJECT PREDICATE OBJECT)` for an object that prints readably: a string (an IRI, a blank node label such as `"_:b1"`, or a plain string), a number, a symbol, `T`, `NIL` or a list.
- `(SUBJECT PREDICATE VALUE :datatype DATATYPE :language LANGUAGE :lexical LEXICAL)` for an RDF literal. These are the slots of the `rdf-literal`; `:language` and `:lexical` are left out when they are `NIL`. For example, `"01"^^xsd:integer` is written `("http://e/a" "http://e/p" 1 :DATATYPE "http://www.w3.org/2001/XMLSchema#integer" :LEXICAL "01")`.
- A NaN has no readable Lisp notation, so its VALUE (or OBJECT) is written `NIL` followed by `:nan :double-float` or `:nan :single-float`.

A list object is written as the third element of a three-element entry, so it is never taken for a literal.

Files written by earlier versions load unchanged. Those versions wrote an RDF literal as `#<rdf-literal ...>`, the way the literal prints, which `load-graph` and `replay-txlog` could not read. They now read that notation (and the `#<DOUBLE-FLOAT quiet NaN>` an earlier transaction log could contain) as the literal it stands for, and signal a reader error for any other `#<`.

The other way round, earlier versions don't read literal entries correctly. Their `load-graph` loads a file this version wrote without an error but keeps only the VALUE of each literal entry (`"01"^^xsd:integer` becomes the integer 1, `"chat"@fr` the plain string `"chat"`, a NaN `NIL`), and their `replay-txlog` signals an error on a log with literal entries. Open files with literals only with this version or a later one.
