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
            "an {\"@id\": \"_:x\"} value and the @id it refers to name one node")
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

(defun json-ld-triple-set (g)
  "The triples of G as (subject predicate object) lists, sorted; interned
literals compare EQ under EQUAL."
  (sort (mapcar (lambda (tr) (list (triple-subject tr) (triple-predicate tr) (triple-object tr)))
                (get-triples g))
        #'string< :key #'prin1-to-string))

(test json-ld-roundtrip-literals-and-multiple-values
  "export-json-ld then import-json-ld gives back every triple: language
tagged, typed (also with a non-canonical lexical form) and xsd:string
literals, IRIs, blank nodes, several values for one predicate and
several rdf:types"
  (let ((g (make-graph)) (h (make-graph)))
    (import-turtle g "@prefix ex: <http://ex.org/> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
ex:a a ex:T1, ex:T2 ;
  ex:p \"hi\"@en, \"hallo\"@de-AT, 42, \"01\"^^xsd:integer, \"2020-01-01\"^^xsd:date,
       \"s\", ex:b, _:n ;
  ex:q 1.5, 1e3, true, \"x\"^^ex:custom, \"none\"^^xsd:boolean .
_:n ex:r \"v\" ; a ex:T1 .")
    (import-json-ld h (export-json-ld g))
    (is (= (triple-count g) (triple-count h)))
    (is (equal (json-ld-triple-set g) (json-ld-triple-set h)))
    (dolist (tr (get-triples h))
      (is (not (hash-table-p (triple-object tr))) "a hash table was stored as an object"))))

(test json-ld-export-value-shapes
  "export-json-ld writes an rdf-literal as a JSON-LD value object, a key
with several values as an array, and bare Lisp values as before"
  (let ((g (make-graph)))
    (add-triple g "http://e/a" "http://e/name" "Alice")
    (add-triple g "http://e/a" "http://e/age" 30)
    (add-triple g "http://e/a" "http://e/knows" "http://e/b")
    (add-triple g "http://e/a" "http://e/label" (intern-literal "hi" +rdf-langstring+ "en"))
    (add-triple g "http://e/a" "http://e/n" (intern-literal 1 +xsd-integer+ nil "01"))
    (add-triple g "http://e/a" "http://e/s" (intern-literal "x" +xsd-string+))
    (add-triple g "http://e/a" "http://e/m" "m1")
    (add-triple g "http://e/a" "http://e/m" "m2")
    (let* ((node (aref (com.inuoe.jzon:parse (export-json-ld g)) 0))
           (get (lambda (k) (gethash k node))))
      (is (equal "Alice" (funcall get "http://e/name")))
      (is (eql 30 (funcall get "http://e/age")))
      (is (equal "http://e/b" (gethash "@id" (funcall get "http://e/knows"))))
      (let ((v (funcall get "http://e/label")))
        (is (equal '("hi" "en" nil)
                   (list (gethash "@value" v) (gethash "@language" v) (gethash "@type" v)))))
      (let ((v (funcall get "http://e/n")))
        (is (equal (list "01" +xsd-integer+) (list (gethash "@value" v) (gethash "@type" v)))))
      (let ((v (funcall get "http://e/s")))
        (is (equal '("x" nil) (list (gethash "@value" v) (gethash "@type" v)))))
      (let ((v (funcall get "http://e/m")))
        (is (vectorp v))
        (is (equal '("m1" "m2") (sort (coerce v 'list) #'string<)))))))

(test json-ld-import-value-forms
  "import-json-ld reads value objects as literals, arrays as one triple
per element, @type arrays, a bare \"_:x\" string as a blank node, skips
null values and rejects a JSON object it cannot read as a term"
  (let ((g (make-graph)))
    (import-json-ld g "[{\"@id\":\"http://e/a\",\"@type\":[\"http://e/T1\",\"http://e/T2\"],
\"http://e/l\":{\"@value\":\"hi\",\"@language\":\"EN\"},
\"http://e/i\":[{\"@value\":\"01\",\"@type\":\"http://www.w3.org/2001/XMLSchema#integer\"},
                {\"@value\":5,\"@type\":\"http://www.w3.org/2001/XMLSchema#integer\"}],
\"http://e/s\":{\"@value\":\"x\"},
\"http://e/n\":{\"@value\":7},
\"http://e/z\":null,
\"http://e/b\":\"_:x\"},
{\"@id\":\"_:x\",\"http://e/q\":\"v\"}]")
    (is (= 9 (triple-count g)))
    (is (= 2 (length (objects-of g "http://e/a" "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"))))
    (is (eq (intern-literal "hi" +rdf-langstring+ "en")
            (first (objects-of g "http://e/a" "http://e/l"))))
    (is (equal (list (intern-literal 1 +xsd-integer+ nil "01") (intern-literal 5 +xsd-integer+))
               (sort (objects-of g "http://e/a" "http://e/i") #'<
                     :key #'rdf-literal-value)))
    (is (eq (intern-literal "x" +xsd-string+) (first (objects-of g "http://e/a" "http://e/s"))))
    (is (eql 7 (first (objects-of g "http://e/a" "http://e/n"))))
    (is (null (get-triples g :predicate "http://e/z")))
    (is (equal '("v") (objects-of g (first (objects-of g "http://e/a" "http://e/b")) "http://e/q"))
        "a bare \"_:x\" string value and the @id \"_:x\" name one node"))
  (signals error
    (import-json-ld (make-graph) "[{\"@id\":\"http://e/a\",\"http://e/p\":{\"@list\":[1]}}]")))
