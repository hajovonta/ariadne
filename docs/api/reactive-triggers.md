# Reactive Triggers

Register callbacks that fire when triples matching a pattern are added to the graph.

[← Back to API Reference](../api-reference.md)

---

## on-match

```lisp
(on-match g name &key pattern callback) → name
```

Register a trigger. When a triple that matches `pattern` is added to the graph, `callback` is called with one argument, the triple; read its terms with `triple-subject`, `triple-predicate` and `triple-object`. The pattern is a list `(subject predicate object)` in which a `?variable` matches any term and any other value matches that term exactly. Triggers fire for triples that `add-triple`, `add-quad`, SPARQL `INSERT` and the importers add, not for a triple the graph already has.

The callback runs inside `add-triple` while it holds the graph's lock, which is not recursive, so the callback must not add triples to, or remove triples from, its own graph (see [Thread Safety](../query-language.md#19-thread-safety)). It can read the graph and write to another graph. To derive triples for the same graph, collect them in the callback and add them after the `add-triple` call returns.

```lisp
;; Alert on new people
(on-match g :new-person
  :pattern '(?person "type" "person")
  :callback (lambda (triple)
              (format t "New person: ~A~%" (triple-subject triple))))
(add-triple g "alice" "type" "person")
;; prints: New person: alice

;; Log all new triples with a specific predicate
(on-match g :audit-knows
  :pattern '(?a "knows" ?b)
  :callback (lambda (triple)
              (format t "~A now knows ~A~%"
                      (triple-subject triple) (triple-object triple))))

;; Derived triples written to another graph
(let ((inferred (make-graph)))
  (on-match g :symmetric-friends
    :pattern '(?a "friendOf" ?b)
    :callback (lambda (triple)
                (add-triple inferred (triple-object triple) "friendOf"
                            (triple-subject triple))))
  (add-triple g "alice" "friendOf" "bob")
  (has-triple-p inferred "bob" "friendOf" "alice"))  ; => T

;; Derived triples for the same graph: collect, then add
(let ((pending nil))
  (on-match g :symmetric
    :pattern '(?a "friendOf" ?b)
    :callback (lambda (triple) (push triple pending)))
  (add-triple g "carol" "friendOf" "dave")
  (loop while pending
        do (let ((tr (pop pending)))
             ;; add-triple fires the trigger again for a new triple
             (add-triple g (triple-object tr) "friendOf" (triple-subject tr))))
  (has-triple-p g "dave" "friendOf" "carol"))  ; => T
```

---

## remove-trigger

```lisp
(remove-trigger g name) → boolean
```

Remove a trigger by name.

```lisp
(on-match g :my-trigger
  :pattern '(?s ?p ?o)
  :callback (lambda (triple) (declare (ignore triple))))
(remove-trigger g :my-trigger)
```

---

## graph-triggers

```lisp
(graph-triggers g) → list
```

Return a list of all triggers defined on the graph.

```lisp
(on-match g :t1 :pattern '(?s "p" ?o) :callback #'identity)
(on-match g :t2 :pattern '(?s "q" ?o) :callback #'identity)
(length (graph-triggers g))  ; => 2
```
