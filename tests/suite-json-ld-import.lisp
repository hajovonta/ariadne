;;;; tests/suite-json-ld-import.lisp
;;;; JSON-LD import

(in-package #:ariadne/tests)
(in-suite :json-ld-import)

(test json-ld-import-basic
  "Import basic JSON-LD"
  (let ((g (make-graph)))
    (import-json-ld g "[{\"@id\":\"http://ex.org/alice\",\"http://ex.org/knows\":{\"@id\":\"http://ex.org/bob\"}}]")
    (is (= 1 (triple-count g)))
    (is-true (has-triple-p g "http://ex.org/alice" "http://ex.org/knows" "http://ex.org/bob"))))

(test json-ld-import-literal
  "Import JSON-LD with literal values"
  (let ((g (make-graph)))
    (import-json-ld g "[{\"@id\":\"http://ex.org/alice\",\"http://ex.org/name\":\"Alice\"}]")
    (is (= 1 (triple-count g)))
    (is-true (has-triple-p g "http://ex.org/alice" "http://ex.org/name" "Alice"))))

(test json-ld-import-type
  "Import JSON-LD with @type"
  (let ((g (make-graph)))
    (import-json-ld g "[{\"@id\":\"http://ex.org/alice\",\"@type\":\"http://ex.org/Person\"}]")
    (is (= 1 (triple-count g)))
    (is-true (has-triple-p g "http://ex.org/alice"
                             "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
                             "http://ex.org/Person"))))

(test json-ld-import-number
  "Import JSON-LD with numeric value"
  (let ((g (make-graph)))
    (import-json-ld g "[{\"@id\":\"http://ex.org/alice\",\"http://ex.org/age\":30}]")
    (is (= 1 (triple-count g)))
    (is-true (has-triple-p g "http://ex.org/alice" "http://ex.org/age" 30))))

(test json-ld-roundtrip
  "Export then import preserves triples"
  (let ((g1 (make-graph))
        (g2 (make-graph)))
    (add-triple g1 "http://ex.org/alice" "http://ex.org/knows" "http://ex.org/bob")
    (add-triple g1 "http://ex.org/alice" "http://ex.org/name" "Alice")
    (import-json-ld g2 (export-json-ld g1))
    (is (= (triple-count g1) (triple-count g2)))))

(test json-ld-import-blank-nodes-per-document
  "A blank node label a JSON-LD document writes names one node in that
document; the same label in a second import into the graph names another
node, unless :reuse-bnode-labels is true"
  (let ((g (make-graph)) (h (make-graph)))
    ;; Bare string objects: export-json-ld writes an rdf-literal as a JSON
    ;; object that import-json-ld does not read back as the literal
    (add-triple g "http://e/a" "http://e/p" "_:anon1")
    (add-triple g "_:anon1" "http://e/q" "v")
    (let ((doc (export-json-ld g)))
      (import-json-ld h doc)
      (is (equal '("_:anon1") (graph-blank-nodes h)) "a new label is kept as written")
      (import-json-ld h doc)
      (is (= 4 (triple-count h)))
      (let ((nodes (objects-of h "http://e/a" "http://e/p")))
        (is (= 2 (length (remove-duplicates nodes :test #'equal))))
        (is (equal (graph-blank-nodes h) (sort (copy-list nodes) #'string<))
            "a bare _: string value and the @id it refers to name one node")
        (dolist (n nodes)
          (is (= 1 (length (get-triples h :subject n :predicate "http://e/q"))))))
      (import-json-ld h doc :reuse-bnode-labels t)
      (is (= 4 (triple-count h)) ":reuse-bnode-labels keeps the shared node")))
  (let ((g (make-graph)))
    (import-json-ld g "[{\"@id\":\"_:b\",\"http://e/p\":{\"@id\":\"_:c\"},\"@type\":\"_:t\"}]")
    (import-json-ld g "[{\"@id\":\"_:b\",\"http://e/p\":{\"@id\":\"_:c\"},\"@type\":\"_:t\"},
{\"@id\":\"_:c\",\"http://e/q\":\"1\"}]")
    (is (= 5 (triple-count g)))
    (is (= 6 (length (graph-blank-nodes g))))
    (let* ((b (first (remove "_:b" (mapcar #'triple-subject
                                          (get-triples g :predicate "http://e/p"))
                             :test #'equal)))
           (c (first (objects-of g b "http://e/p"))))
      (is (not (equal "_:c" c)))
      (is (equal '("1") (objects-of g c "http://e/q"))
          "an {\"@id\": ...} value and a later @id name one node")
      (is (not (equal "_:t" (first (objects-of g b "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"))))
          "an @type label is per document too"))))
