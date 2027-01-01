;;;; tests/suite-named-graphs.lisp
;;;; Named graphs: quads, GRAPH clause, multi-graph queries

(in-package #:ariadne/tests)
(in-suite :named-graphs)

;; =============================================================================
;; Quad Store (subject, predicate, object, graph)
;; =============================================================================

(test add-quad
  "Add a triple to a named graph"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (is (= 1 (triple-count g)))))

(test add-quad-different-graphs
  "Same triple in different graphs is tracked in both"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-quad g "alice" "knows" "bob" "http://example.org/g2")
    ;; One triple, but two graph associations
    (is (= 1 (triple-count g)))
    (is (= 2 (length (named-graphs g))))
    (is (= 1 (length (get-quads g :graph "http://example.org/g1"))))
    (is (= 1 (length (get-quads g :graph "http://example.org/g2"))))))

(test add-quad-repeated
  "Adding a quad again lists the triple once in its graph, also after it
was added to a second graph or without a graph name"
  (let ((g (make-graph)))
    (dotimes (i 3)
      (add-quad g "alice" "knows" "bob" "http://example.org/g1")
      (add-quad g "alice" "knows" "bob" "http://example.org/g2")
      (add-triple g "alice" "knows" "bob"))
    (is (= 1 (triple-count g)))
    (is (= 1 (length (get-quads g :graph "http://example.org/g1"))))
    (is (= 1 (length (get-quads g :graph "http://example.org/g2"))))))

(test get-quads-by-graph
  "Query triples by graph name"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-quad g "charlie" "knows" "dave" "http://example.org/g2")
    (add-triple g "eve" "knows" "frank")
    (let ((g1-triples (get-quads g :graph "http://example.org/g1")))
      (is (= 1 (length g1-triples))))))

(test list-named-graphs
  "List all named graphs"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-quad g "charlie" "knows" "dave" "http://example.org/g2")
    (let ((graphs (named-graphs g)))
      (is (= 2 (length graphs))))))

;; =============================================================================
;; Named graphs after removal
;; =============================================================================

(test remove-triple-leaves-named-graph
  "A removed quad is no longer in its graph, and a graph with no triple
left is no longer a named graph"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-quad g "carol" "knows" "dave" "http://example.org/g2")
    (remove-triple g "alice" "knows" "bob")
    (is (null (get-quads g :graph "http://example.org/g1")))
    (is (equal '("http://example.org/g2") (named-graphs g)))
    (is (= 1 (length (get-quads g :graph "http://example.org/g2"))))
    (remove-triples g :subject "carol")
    (is (null (get-quads g :graph "http://example.org/g2")))
    (is (null (named-graphs g)))))

(test remove-triple-in-several-named-graphs
  "A triple added to several graphs, first with or without a graph name,
leaves all of them when it is removed"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-quad g "alice" "knows" "bob" "http://example.org/g2")
    (add-quad g "carol" "knows" "dave" "http://example.org/g2")
    (add-triple g "eve" "knows" "frank")
    (add-quad g "eve" "knows" "frank" "http://example.org/g3")
    (remove-triple g "alice" "knows" "bob")
    (remove-triple g "eve" "knows" "frank")
    (is (null (get-quads g :graph "http://example.org/g1")))
    (is (null (get-quads g :graph "http://example.org/g3")))
    (is (equal '("carol") (mapcar #'triple-subject
                                  (get-quads g :graph "http://example.org/g2"))))
    (is (equal '("http://example.org/g2") (named-graphs g)))
    ;; Added again, the triple is only in the graph it is added with now
    (add-quad g "alice" "knows" "bob" "http://example.org/g2")
    (is (null (get-quads g :graph "http://example.org/g1")))
    (is (= 2 (length (get-quads g :graph "http://example.org/g2"))))
    (is (not (search "g1" (export-nquads g))))))

(test clear-graph-empties-named-graphs
  "clear-graph removes the named graphs with the triples"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-quad g "alice" "knows" "bob" "http://example.org/g2")
    (clear-graph g)
    (is (null (get-quads g :graph "http://example.org/g1")))
    (is (null (get-quads g :graph "http://example.org/g2")))
    (is (null (named-graphs g)))
    (is (string= "" (export-nquads g)))
    (add-quad g "carol" "knows" "dave" "http://example.org/g2")
    (is (equal '("http://example.org/g2") (named-graphs g)))
    (is (= 1 (length (get-quads g :graph "http://example.org/g2"))))))

(test sparql-clear-empties-named-graphs
  "SPARQL CLEAR DEFAULT on a graph with quads removes its named graphs"
  (let ((g (make-graph)))
    (add-quad g "http://e/a" "http://e/p" "http://e/b" "http://example.org/g1")
    (add-triple g "http://e/c" "http://e/p" "http://e/d")
    (is (= 2 (sparql-update g "CLEAR DEFAULT")))
    (is (= 0 (triple-count g)))
    (is (null (get-quads g :graph "http://example.org/g1")))
    (is (null (named-graphs g)))))

(test rollback-restores-named-graphs
  "A rolled back transaction leaves each triple in the named graphs it
was in when the transaction began"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-triple g "carol" "knows" "dave")
    (add-quad g "carol" "knows" "dave" "http://example.org/g1")
    (handler-case
        (with-transaction (g)
          (add-quad g "eve" "knows" "frank" "http://example.org/g2")
          (add-quad g "alice" "knows" "bob" "http://example.org/g3")
          (error "force rollback"))
      (error () nil))
    (is (= 2 (triple-count g)))
    (is (equal '("http://example.org/g1") (named-graphs g)))
    (is (equal '("alice" "carol")
               (sort (mapcar #'triple-subject (get-quads g :graph "http://example.org/g1"))
                     #'string<)))
    ;; carol was added without a graph name first, as before
    (is (null (triple-graph (first (get-triples g :subject "carol")))))
    (is (equal "http://example.org/g1"
               (triple-graph (first (get-triples g :subject "alice")))))))

(test large-named-graphs-after-removal
  "get-quads, named-graphs, export-nquads and rollback are right for
named graphs larger than the ones held in a list, with triples in
several of them"
  (let ((g (make-graph)) (n 100))
    (dotimes (i n)
      (add-quad g (format nil "http://e/s~D" i) "http://e/p" "http://e/o" "http://e/big")
      (when (evenp i)
        (add-quad g (format nil "http://e/s~D" i) "http://e/p" "http://e/o" "http://e/even")))
    (add-quad g "http://e/x" "http://e/p" "http://e/o" "http://e/small")
    (is (= n (length (get-quads g :graph "http://e/big"))))
    (is (= (/ n 2) (length (get-quads g :graph "http://e/even"))))
    (is (= 1 (length (get-quads g :graph "http://e/big" :subject "http://e/s7"))))
    (dotimes (i (/ n 2))
      (remove-triple g (format nil "http://e/s~D" i) "http://e/p" "http://e/o"))
    (is (equal (loop for i from (/ n 2) below n collect (format nil "http://e/s~D" i))
               (sort (mapcar #'triple-subject (get-quads g :graph "http://e/big")) #'<
                     :key (lambda (s) (parse-integer s :start 10)))))
    (is (= (/ n 4) (length (get-quads g :graph "http://e/even"))))
    (is (= (+ (/ n 2) (/ n 4) 1) (count #\Newline (export-nquads g))))
    (handler-case
        (with-transaction (g)
          (dotimes (i n)
            (remove-triple g (format nil "http://e/s~D" i) "http://e/p" "http://e/o"))
          (error "force rollback"))
      (error () nil))
    (is (= (/ n 2) (length (get-quads g :graph "http://e/big"))))
    (is (= (/ n 4) (length (get-quads g :graph "http://e/even"))))
    (loop for i from (/ n 2) below n
          do (remove-triple g (format nil "http://e/s~D" i) "http://e/p" "http://e/o"))
    (is (null (get-quads g :graph "http://e/big")))
    (is (null (get-quads g :graph "http://e/even")))
    (is (equal '("http://e/small") (named-graphs g)))))

(test remove-quads-of-large-named-graph-time
  "Removing the triples of a large named graph takes about as long as
removing triples without a graph name. Each removal walked the list of
its named graph before: 40 000 quads of one graph took about 4 s, the
same triples without a graph name 0.05 s"
  (let ((n 40000))
    (flet ((removal-seconds (graph-name)
             (let ((g (make-graph)) (keys nil))
               (dotimes (i n)
                 (let ((s (format nil "http://e/s~D" i)) (p (format nil "http://e/p~D" i))
                       (o (format nil "http://e/o~D" i)))
                   (add-triple g s p o :graph-name graph-name)
                   (push (list s p o) keys)))
               ;; Oldest first: the end of the list a named graph had
               (let ((start (get-internal-real-time)))
                 (dolist (k (nreverse keys)) (remove-triple g (first k) (second k) (third k)))
                 (is (= 0 (triple-count g)))
                 (/ (- (get-internal-real-time) start) internal-time-units-per-second)))))
      (let ((plain (removal-seconds nil))
            (quads (removal-seconds "http://e/g")))
        (is (< quads (+ 0.5 (* 4 plain)))
            "removing ~D quads took ~,2F s, the same triples without a graph name ~,2F s"
            n quads plain)))))

;; =============================================================================
;; GRAPH Clause in Queries
;; =============================================================================

(test query-graph-clause
  "Query within a specific named graph"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-quad g "charlie" "knows" "dave" "http://example.org/g2")
    (let ((results (query g '(select (?s ?o)
                              (graph "http://example.org/g1")
                              (where (?s "knows" ?o))))))
      (is (= 1 (length results)))
      (is (equal "alice" (first (first results)))))))

(test query-without-graph-searches-all
  "Query without GRAPH clause searches all graphs"
  (let ((g (make-graph)))
    (add-quad g "alice" "knows" "bob" "http://example.org/g1")
    (add-quad g "charlie" "knows" "dave" "http://example.org/g2")
    (let ((results (query g '(select (?s) (where (?s "knows" ?o))))))
      (is (= 2 (length results))))))

;; =============================================================================
;; N-Quads Import with Graph Names
;; =============================================================================

(test import-nquads-preserves-graph
  "N-Quads import preserves graph names"
  (let ((g (make-graph)))
    (import-nquads g "<http://example.org/a> <http://example.org/b> <http://example.org/c> <http://example.org/g1> .")
    (let ((graphs (named-graphs g)))
      (is (= 1 (length graphs)))
      (is (equal "http://example.org/g1" (first graphs))))))
