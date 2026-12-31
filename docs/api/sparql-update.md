# SPARQL UPDATE

Run SPARQL 1.1 Update requests against a graph and its named graphs.

All operations of [SPARQL 1.1 Update](https://www.w3.org/TR/sparql11-update/)
are implemented: `INSERT DATA`, `DELETE DATA`, `DELETE WHERE`,
`DELETE` / `INSERT` ... `WHERE` (with `WITH`, `USING`, `USING NAMED` and
`GRAPH` in templates), `LOAD`, `CLEAR`, `DROP`, `CREATE`, `ADD`, `MOVE`
and `COPY`, each with `SILENT` where the grammar allows it. A request may
hold several operations separated by `;`, with `BASE` and `PREFIX`
before any of them. W3C test results: [conformance](../conformance.md#sparql-11-update).

## `sparql-update`

```lisp
(sparql-update graph update-string &optional named-graphs)
;; => count, named-graphs
```

Execute the SPARQL 1.1 Update request UPDATE-STRING. Returns two values:
the number of triples changed and the updated list of named graphs.
Called with two arguments it works as before: the request changes GRAPH
and the first value is the count.

### Graph store

The request works on a graph store made of:

- the **default graph**: GRAPH, changed in place;
- the **named graphs**: NAMED-GRAPHS, an alist `(iri . graph)` of
  separate graph objects. This is the same shape `sparql-via-algebra`
  takes for FROM / FROM NAMED and `GRAPH`, so the same list can be used
  for queries and updates.

A named graph exists when it has an entry in the alist, even if the graph
is empty. Graphs already in the list are changed in place. Graphs the
request creates (`CREATE`, `INSERT` or `LOAD` into a new graph, `ADD` /
`COPY` / `MOVE` to a new graph) are added to a copy of the list, and
`DROP` and `MOVE` remove entries. The list passed in is not modified, so
a caller that uses named graphs must keep the second return value.
`DROP` and `MOVE` only remove the entry: the graph object keeps its
triples, so code that still holds it (or the same object passed as GRAPH
too) is not affected. `MOVE DEFAULT TO <g>` empties GRAPH, since the
default graph can't be removed. `ADD`, `COPY` and `MOVE` between two
names of one graph object, or between DEFAULT and a name for GRAPH
itself, do nothing, as for the same name.

Every triple an operation removes, also by `CLEAR`, `DROP DEFAULT` /
`ALL`, `COPY` and `MOVE`, is removed as `remove-triple` removes it: it is
written to the graph's transaction log (`start-txlog`) and fires its
`:remove` [graph events](graph-events.md). For a whole graph the events
come after the graph is empty. A `partitioned-graph` works as GRAPH and
as a named graph.

These named graphs are not the quad index of `add-triple :graph-name`
([named graphs](named-graphs.md)); `sparql-update` does not read or
change that index.

### Count

The first value is the number of triples actually added plus the number
actually removed, over all operations of the request. Inserting a triple
that is already there, or deleting one that isn't, counts 0. `CLEAR`,
`DROP`, `COPY` and `MOVE` count the triples they remove and add (`COPY` of
a 1-triple graph onto a 2-triple graph counts 3: 2 removed, 1 added); the
triples of a graph that `DROP` or `MOVE` removes from the store count as
removed.

### Errors and SILENT

The whole request is parsed (`parse-sparql-update`) before anything is
changed, so a syntax error leaves the store as it was. Besides the
grammar, the parser enforces the restrictions of SPARQL 1.1 §19.8:

- no variables in `INSERT DATA` / `DELETE DATA`;
- no blank nodes in `DELETE DATA`, `DELETE WHERE` or `DELETE` templates;
- no `GRAPH` inside `GRAPH`;
- a blank node label used in `INSERT DATA` may not occur in another
  operation of the same request.

The `WHERE` part of `DELETE` / `INSERT` goes through the same checks as a
query.

The operations then run in order. An operation that fails signals an
error and ends the request: `CREATE` of a graph that exists, `CLEAR` /
`DROP` of a graph that doesn't, `ADD` / `COPY` / `MOVE` from a graph that
doesn't, or a `LOAD` that can't read or parse its document. **Changes
made by the earlier operations of the request stay**; there is no
rollback. For all or nothing on the default graph, wrap the call in
`(with-transaction (g) ...)`; it does not restore the named graphs,
which are separate graph objects.

With `SILENT`, an error in that operation is ignored: the operation does
nothing and the request goes on.

### LOAD

LOAD is off by default: it reads only the IRI schemes listed in
`*sparql-update-load-schemes*` (exported), which is NIL. Allow the
schemes you need around the call:

```lisp
(let ((*sparql-update-load-schemes* '("file" "http" "https")))
  (sparql-update g "LOAD <file:///data/people.ttl>"))
```

Without that, `LOAD` signals an error (`LOAD SILENT` does nothing), so an
update string can't make the process read local files or send HTTP
requests unless the caller allows it. Allow `file` only for update
strings you trust: it reads any file the process can read.

`LOAD <iri>` adds the triples of the document to the default graph;
`LOAD <iri> INTO GRAPH <g>` adds them to the named graph `<g>` (created
if missing). Blank nodes of the document get new labels, so they never
merge with blank nodes already in the store.

- `file:` IRIs (`file:///path`, `file://localhost/path`, `file:/path`;
  `%XX` escapes are decoded as UTF-8) are read from the local disk.
- `http:` and `https:` IRIs are fetched with Drakma, asking for Turtle,
  N-Triples or RDF/XML. A status other than 2xx is an error. The body is
  decoded with the `charset` of its Content-Type (`utf8` is read as
  UTF-8), or as UTF-8 without one; an unknown charset is an error.
  `*sparql-update-load-timeout*`
  (exported, default 30) is the number of seconds the connection, and
  then the whole download, may take before the LOAD fails; NIL means no
  limit. The download limit needs SBCL.
- RDF/XML is parsed with `import-rdf-xml` when the Content-Type is
  `application/rdf+xml`, `application/xml` or `text/xml`, or, without a
  known Content-Type, when the path ends in `.rdf`, `.owl` or `.xml`.
  Everything else is parsed as Turtle (which covers N-Triples), with the
  document IRI as base.

A scheme other than `file`, `http` and `https` is an error even when it
is in the list. The HTTP `/update` endpoint of the web server binds the
variable to NIL and refuses `LOAD` (see [HTTP endpoint](#http-endpoint)).

### Examples

#### INSERT DATA and DELETE DATA

```lisp
(defparameter *g* (make-graph))

(sparql-update *g* "PREFIX ex: <http://ex.org/>
INSERT DATA { ex:alice ex:knows ex:bob . ex:bob ex:age 25 }")
;; => 2, NIL

;; Already there: nothing added
(sparql-update *g* "INSERT DATA { <http://ex.org/alice> <http://ex.org/knows> <http://ex.org/bob> }")
;; => 0, NIL

(sparql-update *g* "DELETE DATA { <http://ex.org/alice> <http://ex.org/knows> <http://ex.org/bob> }")
;; => 1, NIL
```

Data is read as in a query: `;` and `,` lists, `a` for `rdf:type`,
numbers, `true` / `false` (stored as `T` / NIL, as `import-turtle` stores
them), language tags and datatypes. A `[]` or `_:x` in `INSERT DATA`
becomes a new blank node, one per label per request.

#### DELETE WHERE

The pattern is matched as a whole (a join), and the triples of every
solution are deleted:

```lisp
(defparameter *g2* (make-graph))
(sparql-update *g2* "PREFIX ex: <http://ex.org/>
INSERT DATA { ex:alice ex:knows ex:bob , ex:carol . ex:bob ex:name \"Bob\" }")
;; => 3, NIL

(sparql-update *g2* "PREFIX ex: <http://ex.org/>
DELETE WHERE { ?x ex:knows ?y . ?y ex:name ?n }")
;; => 2, NIL
;; Deleted: alice knows bob, bob name "Bob".
;; Kept: alice knows carol (carol has no name, so no solution).
```

#### Working with named graphs

The examples below share one store. The helper keeps the returned
named-graph list:

```lisp
(defparameter *store* (make-graph))
(defparameter *named* nil)

(defun update (request)
  (multiple-value-bind (count named) (sparql-update *store* request *named*)
    (setf *named* named)
    count))

(update "PREFIX ex: <http://ex.org/>
INSERT DATA { GRAPH ex:people { ex:carol ex:age 40 . ex:dave ex:age 30 } }")
;; => 2
(mapcar #'car *named*)
;; => ("http://ex.org/people")
```

#### DELETE / INSERT ... WHERE with WITH

`WITH` sets the graph that the `WHERE` pattern reads and that the
templates without `GRAPH` write to. `WHERE` is evaluated once, then all
deletions are made, then all insertions:

```lisp
(update "PREFIX ex: <http://ex.org/>
WITH ex:people
DELETE { ?p ex:age ?a }
INSERT { ?p ex:age ?b }
WHERE  { ?p ex:age ?a BIND(?a + 1 AS ?b) }")
;; => 4   (2 removed, 2 added; carol is 41, dave 31)
```

A template triple whose terms are unbound in a solution, or not valid in
their position (a literal subject, a predicate that isn't an IRI), is
skipped. Blank nodes in an `INSERT` template become a new blank node for
each solution.

#### USING

`USING` and `USING NAMED` set the dataset of `WHERE`, like `FROM` and
`FROM NAMED` in a query. The templates still write to the default graph
(or the `WITH` graph):

```lisp
(update "PREFIX ex: <http://ex.org/>
INSERT { ?p a ex:Person }
USING ex:people
WHERE { ?p ex:age ?a }")
;; => 2   (into the default graph)
```

#### GRAPH in templates

```lisp
(update "PREFIX ex: <http://ex.org/>
INSERT { GRAPH ex:seniors { ?p ex:age ?a } }
WHERE  { GRAPH ex:people { ?p ex:age ?a FILTER(?a >= 35) } }")
;; => 1   (creates ex:seniors with carol's age)
```

#### CREATE, CLEAR, DROP

```lisp
(update "PREFIX ex: <http://ex.org/>
CREATE GRAPH ex:archive ;
CLEAR GRAPH ex:seniors ;
DROP SILENT GRAPH ex:missing")
;; => 1   (ex:archive exists and is empty, ex:seniors is empty,
;;         the DROP of a missing graph is ignored)

(update "DROP GRAPH <http://ex.org/missing>")
;; error: SPARQL Update: DROP: graph <http://ex.org/missing> does not exist
(update "CREATE GRAPH <http://ex.org/archive>")
;; error: SPARQL Update: CREATE: graph <http://ex.org/archive> already exists
```

`CLEAR` empties graphs and keeps their entries; `DROP` removes them.
Both take `GRAPH <iri>`, `DEFAULT`, `NAMED` (all named graphs) or `ALL`.
The default graph always exists: `DROP DEFAULT` empties it.

#### ADD, COPY, MOVE

```lisp
(update "PREFIX ex: <http://ex.org/>
COPY DEFAULT TO ex:archive ;
MOVE ex:people TO ex:staff ;
ADD ex:staff TO DEFAULT")
;; => 8
```

`ADD` adds the triples of the source graph to the destination. `COPY`
empties the destination first. `MOVE` is `COPY` followed by dropping the
source (for `MOVE DEFAULT TO <g>`, the default graph is emptied). The
destination is created if missing; a missing source is an error unless
`SILENT`. When source and destination are the same graph (the same
name, or two names for one graph object), nothing happens and the count
is 0. Above, `COPY` added 2 triples, `MOVE` added 2 to ex:staff and
removed ex:people and its 2 triples from the store, and `ADD` added 2.

#### LOAD

```lisp
;; /tmp/data.ttl contains: <http://ex.org/erin> <http://ex.org/age> 22 .
(update "LOAD <file:///tmp/data.ttl>")
;; error: SPARQL Update: LOAD of <file:///tmp/data.ttl> is not allowed:
;;        file is not in *SPARQL-UPDATE-LOAD-SCHEMES*

(let ((*sparql-update-load-schemes* '("file")))
  (update "LOAD <file:///tmp/data.ttl> INTO GRAPH <http://ex.org/loaded>"))
;; => 1

(update "LOAD SILENT <ftp://example.org/data.ttl>")
;; => 0
(update "LOAD <ftp://example.org/data.ttl>")
;; error: SPARQL Update: LOAD can't read <ftp://example.org/data.ttl>: scheme not supported
```

#### An error in the middle of a request

```lisp
(update "PREFIX ex: <http://ex.org/>
INSERT DATA { ex:x ex:y ex:z } ;
DROP GRAPH ex:missing")
;; error: SPARQL Update: DROP: graph <http://ex.org/missing> does not exist
(has-triple-p *store* "http://ex.org/x" "http://ex.org/y" "http://ex.org/z")
;; => T   (the INSERT DATA before the error was applied)

(update "INSERT DATA { ?s <http://ex.org/p> 1 }")
;; error: SPARQL Update: variable ?S in INSERT DATA   (nothing changed)
```

## `parse-sparql-update`

```lisp
(parse-sparql-update update-string)
;; => list of operations
```

Parse a SPARQL 1.1 Update request without running it. Returns the
operations in request order, or NIL for an empty request. Signals an error
for a syntax error or one of the restrictions listed under
[Errors and SILENT](#errors-and-silent). Use it to check a request before
running it.

```lisp
(parse-sparql-update "PREFIX ex: <http://ex.org/>
INSERT DATA { ex:a ex:p 1 } ;
DROP SILENT GRAPH ex:g ;
COPY DEFAULT TO ex:g")
;; => ((:INSERT-DATA (("http://ex.org/a" "http://ex.org/p" #<rdf-literal 1^^...#integer> NIL)))
;;     (:DROP :SILENT T :TARGET (:GRAPH "http://ex.org/g"))
;;     (:COPY :SILENT NIL :FROM :DEFAULT :TO "http://ex.org/g"))

(parse-sparql-update "DELETE DATA { _:b <http://ex.org/p> 1 }")
;; error: SPARQL Update: blank node in DELETE DATA
```

The operations are:

| Operation | Form |
|-----------|------|
| INSERT DATA | `(:insert-data quads)` |
| DELETE DATA | `(:delete-data quads)` |
| DELETE WHERE | `(:delete-where quads)` |
| DELETE / INSERT ... WHERE | `(:modify :with iri :delete quads :insert quads :using iris :using-named iris :where query)` |
| LOAD | `(:load :silent b :source iri :into iri-or-nil)` |
| CLEAR, DROP | `(:clear :silent b :target target)`, `(:drop ...)`; target is `(:graph iri)`, `:default`, `:named` or `:all` |
| CREATE | `(:create :silent b :graph iri)` |
| ADD, MOVE, COPY | `(:add :silent b :from g :to g)`, `(:move ...)`, `(:copy ...)`; g is `:default` or an IRI |

A quad is `(subject predicate object graph)`, where graph is NIL for the
default graph, else the IRI or variable of the enclosing `GRAPH` block.
Terms are as the query parser makes them: IRIs are strings, variables are
symbols such as `?S`, literals are interned `rdf-literal` objects, `true`
is `T` and `false` is `ariadne::*sparql-false*`; `_:x` labels stay
strings, and `[]` and collection cells are variables named `?_ANON...` /
`?_COLL...`. The `:where` query is what `parse-sparql` gives for
`SELECT * WHERE { ... }`:

```lisp
(parse-sparql-update "PREFIX ex: <http://ex.org/>
WITH ex:g DELETE { ?s ex:p ?o } WHERE { ?s ex:p ?o }")
;; => ((:MODIFY :WITH "http://ex.org/g" :DELETE ((?S "http://ex.org/p" ?O NIL))
;;      :INSERT NIL :USING NIL :USING-NAMED NIL
;;      :WHERE (SELECT ("*") (WHERE (?S "http://ex.org/p" ?O)))))
```

## HTTP endpoint

The web server's `/update` endpoint runs the request in the `update`
parameter on the server's graph and returns `{"success": true,
"mutationCount": count}` or `{"error": message}`.

The endpoint has only that graph and no named graphs. The whole request
is parsed and checked first, and it is refused, with nothing changed, if
an operation names a graph or writes to one: `GRAPH` in `INSERT DATA`,
`DELETE DATA`, `DELETE WHERE` or a template, `WITH`, `USING`,
`USING NAMED`, `CREATE`, `CLEAR` / `DROP GRAPH <g>`, `ADD` / `COPY` /
`MOVE` with a graph IRI, and `LOAD ... INTO`. Allowed are operations on
the default graph, the `DEFAULT`, `NAMED` and `ALL` targets (`NAMED`
matches no graph), and `GRAPH` in a `WHERE` pattern, which matches
nothing, as on `/sparql`.

`LOAD` without `SILENT` is refused too, and `LOAD SILENT` does nothing,
so a client can't make the server read its local files or fetch a
document. `SERVICE` in a `WHERE` clause works as on `/sparql`: the server
sends the query to that URL.

An operation that fails while the request runs (for example a `SERVICE`
call without `SILENT` that fails) ends the request, and the operations
before it stay applied. For a request with several operations the error
message ends with "(any operations of the request before the failing
one were applied)".
