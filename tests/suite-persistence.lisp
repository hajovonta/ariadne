;;;; tests/suite-persistence.lisp
;;;; Save/load graph to/from disk

(in-package #:ariadne/tests)
(in-suite :persistence)

;; =============================================================================
;; Save and Load
;; =============================================================================

(test save-and-load-basic
  "Save a graph to disk and load it back"
  (let ((g (make-graph))
        (path (merge-pathnames "test-data/test-save.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (add-triple g "alice" "knows" "bob")
    (add-triple g "alice" "age" 30)
    (save-graph g path)
    (let ((g2 (load-graph path)))
      (is (= 2 (triple-count g2)))
      (is-true (has-triple-p g2 "alice" "knows" "bob"))
      (is-true (has-triple-p g2 "alice" "age" 30)))
    ;; Cleanup
    (when (probe-file path) (delete-file path))))

(test save-and-load-empty-graph
  "Save and load an empty graph"
  (let ((g (make-graph))
        (path (merge-pathnames "test-data/test-empty.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (save-graph g path)
    (let ((g2 (load-graph path)))
      (is (= 0 (triple-count g2))))
    (when (probe-file path) (delete-file path))))

(test save-and-load-preserves-types
  "Save/load preserves data types (strings, numbers, symbols)"
  (let ((g (make-graph))
        (path (merge-pathnames "test-data/test-types.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (add-triple g "alice" "name" "Alice Smith")
    (add-triple g "alice" "age" 30)
    (add-triple g "alice" "height" 1.65)
    (add-triple g :alice :type :person)
    (save-graph g path)
    (let ((g2 (load-graph path)))
      (is (= 4 (triple-count g2)))
      ;; Check types are preserved
      (let ((age-triples (get-triples g2 :subject "alice" :predicate "age")))
        (is (integerp (triple-object (first age-triples)))))
      (let ((height-triples (get-triples g2 :subject "alice" :predicate "height")))
        (is (floatp (triple-object (first height-triples))))))
    (when (probe-file path) (delete-file path))))

(test save-and-load-large-graph
  "Save and load a graph with many triples"
  (let ((g (make-graph))
        (path (merge-pathnames "test-data/test-large.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (dotimes (i 1000)
      (add-triple g (format nil "node-~A" i)
                    "connects"
                    (format nil "node-~A" (1+ i))))
    (save-graph g path)
    (let ((g2 (load-graph path)))
      (is (= 1000 (triple-count g2))))
    (when (probe-file path) (delete-file path))))

;; =============================================================================
;; Named Graph Persistence
;; =============================================================================

(test save-preserves-graph-name
  "Graph name is preserved across save/load"
  (let ((g (make-graph :name "my-knowledge-base"))
        (path (merge-pathnames "test-data/test-named.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (add-triple g "alice" "knows" "bob")
    (save-graph g path)
    (let ((g2 (load-graph path)))
      (is (string= "my-knowledge-base" (graph-name g2))))
    (when (probe-file path) (delete-file path))))

;; =============================================================================
;; Persistence with Property Graph Data
;; =============================================================================

(test save-and-load-property-graph
  "Save/load preserves property graph nodes and edges"
  (let ((g (make-graph))
        (path (merge-pathnames "test-data/test-pg.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (add-node g "alice" :properties '((:name . "Alice")) :labels '(:person))
    (add-node g "bob" :labels '(:person))
    (add-edge g "alice" "bob" :knows)
    (save-graph g path)
    (let ((g2 (load-graph path)))
      (is-true (get-node g2 "alice"))
      (is (equal "Alice" (node-property g2 "alice" :name)))
      (is-true (member :person (node-labels g2 "alice")))
      (is (> (length (get-edges g2 :from "alice")) 0)))
    (when (probe-file path) (delete-file path))))

(test load-graph-does-not-evaluate
  "load-graph reads the file without *read-eval*: #. doesn't run code"
  (let ((path (merge-pathnames "test-data/test-read-eval.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (unwind-protect
         (progn
           (with-open-file (s path :direction :output :if-exists :supersede)
             (write-string "(:name \"x\" :triples ((\"a\" \"b\" #.(+ 40 2))))" s))
           (signals reader-error (load-graph path)))
      (when (probe-file path) (delete-file path)))))

(test save-and-load-float-infinities
  "save-graph writes a bare float infinity as #.SB-EXT:...-INFINITY and
load-graph reads it back; #. with any other symbol is refused"
  #-sbcl (fiveam:skip "float infinity constants are SBCL's")
  #+sbcl
  (let ((g (make-graph))
        (path (merge-pathnames "test-data/test-infinity.ariadne"
                               (asdf:system-source-directory :ariadne-tests)))
        (values (list sb-ext:double-float-positive-infinity
                      sb-ext:double-float-negative-infinity
                      sb-ext:single-float-positive-infinity
                      sb-ext:single-float-negative-infinity)))
    (unwind-protect
         (progn
           (loop for v in values for i from 0
                 do (add-triple g (format nil "s~D" i) "p" v))
           (save-graph g path)
           (let ((g2 (load-graph path)))
             (is (= 4 (triple-count g2)))
             (loop for v in values for i from 0
                   do (is (eql v (triple-object
                                  (first (get-triples g2 :subject (format nil "s~D" i))))))))
           (with-open-file (s path :direction :output :if-exists :supersede)
             (write-string "(:name \"x\" :triples ((\"a\" \"b\" #.cl:*package*)))" s))
           (signals reader-error (load-graph path)))
      (when (probe-file path) (delete-file path)))))

;; =============================================================================
;; RDF literals
;; =============================================================================

(defparameter *persist-xsd* "http://www.w3.org/2001/XMLSchema#")

(defun persist-literal-graph ()
  "A graph with each kind of object save-graph and the transaction log
write: typed and language-tagged literals, literals with a kept lexical
form, decimals beyond the double range (their value is the lexical
string; one imported and, on SBCL, one computed), on SBCL computed INF
and NaN doubles and bare INF and NaN, a blank node, bare numbers, T, NIL
and a list"
  (let ((g (make-graph :name "literals"))
        (e200 (format nil "1~A" (make-string 200 :initial-element #\0))))
    (import-turtle g (format nil "@prefix e: <http://e/> . @prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
e:a e:typed \"x\"^^e:dt ; e:lang \"chat\"@fr ; e:int \"01\"^^xsd:integer ;
    e:dec 1.50 ; e:dbl \"1e0\"^^xsd:double ; e:inf \"INF\"^^xsd:double ;
    e:bool true ; e:str \"a>b \\\"q\\\" ^^ @x\" ; e:bnode _:b1 ;
    e:bigdec2 ~A~A.5 ." e200 e200))
    ;; SPARQL signals a floating point overflow for such decimals on ECL
    #+sbcl
    (sparql-update g (format nil "INSERT { <http://e/a> <http://e/bigdec> ?b } WHERE { BIND(~A.5 * ~A.5 AS ?b) }"
                             e200 e200))
    #+sbcl
    (progn
      (sparql-update g "INSERT { <http://e/a> <http://e/nan> ?n . <http://e/a> <http://e/neginf> ?i }
                        WHERE { BIND(0e0/0e0 AS ?n) BIND(-1e0/0e0 AS ?i) }")
      (add-triple g "http://e/a" "http://e/bare" sb-ext:double-float-positive-infinity)
      (add-triple g "http://e/a" "http://e/bare"
                  (rdf-literal-value (triple-object (first (get-triples g :predicate "http://e/nan"))))))
    (add-triple g "http://e/a" "http://e/bare" 42)
    (add-triple g "http://e/a" "http://e/bare" 1.5d0)
    (add-triple g "http://e/a" "http://e/true" t)
    (add-triple g "http://e/a" "http://e/false" nil)
    (add-triple g "http://e/a" "http://e/list" '("x" :datatype "http://e/dt"))
    g))

(defun persist-object (g predicate)
  (triple-object (first (get-triples g :subject "http://e/a" :predicate predicate))))

(test save-and-load-literals
  "save-graph writes RDF literals so that load-graph reads them back as
the same EQ terms, with their lexical forms, datatypes and language
tags. Before, save-graph wrote #<rdf-literal ...>, which load-graph
could not read"
  (let ((g (persist-literal-graph))
        (path (merge-pathnames "test-data/test-literals.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (unwind-protect
         (progn
           (save-graph g path)
           (is-false (search "#<" (uiop:read-file-string path)))
           (let ((g2 (load-graph path)))
             (is (= (triple-count g) (triple-count g2)))
             (dolist (tr (get-triples g))
               (is-true (has-triple-p g2 (triple-subject tr) (triple-predicate tr) (triple-object tr))
                        "~S is loaded" (triple-object tr)))
             (is (eq (intern-literal 1 (format nil "~Ainteger" *persist-xsd*) nil "01")
                     (persist-object g2 "http://e/int")))
             (is (equal "01" (literal-lexical-form (persist-object g2 "http://e/int"))))
             (is (equal "1.50" (literal-lexical-form (persist-object g2 "http://e/dec"))))
             (is (equal "1e0" (literal-lexical-form (persist-object g2 "http://e/dbl"))))
             (is (equal "http://e/dt" (rdf-literal-datatype (persist-object g2 "http://e/typed"))))
             (is (equal "fr" (rdf-literal-language (persist-object g2 "http://e/lang"))))
             (dolist (p '(#+sbcl "http://e/bigdec" "http://e/bigdec2"))
               (is (equal (literal-lexical-form (persist-object g p))
                          (literal-lexical-form (persist-object g2 p)))))
             (is (equal '("x" :datatype "http://e/dt") (persist-object g2 "http://e/list"))
                 "a list object is not taken for a literal")
             (is (equal "_:b1" (persist-object g2 "http://e/bnode")))
             ;; SPARQL on the loaded graph
             (is (= 1 (length (sparql g2 "SELECT ?o WHERE { <http://e/a> <http://e/int> ?o FILTER(STR(?o) = \"01\") }"))))
             (is (= 1 (length (sparql g2 "SELECT ?o WHERE { <http://e/a> <http://e/lang> ?o FILTER(LANG(?o) = \"fr\") }"))))
             #+sbcl
             (is (= 1 (length (sparql g2 "SELECT ?o WHERE { <http://e/a> <http://e/bigdec> ?o FILTER(?o > 1) }"))))
             #+sbcl
             (let ((nan (rdf-literal-value (persist-object g2 "http://e/nan"))))
               (is (and (floatp nan) (sb-ext:float-nan-p nan))))))
      (when (probe-file path) (delete-file path)))))

(test load-graph-reads-plain-files-of-earlier-versions
  "A file save-graph wrote before literals had their own entries (every
triple a list of three terms) loads as before"
  (let ((path (merge-pathnames "test-data/test-old-plain.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (unwind-protect
         (progn
           (with-open-file (s path :direction :output :if-exists :supersede)
             (write-string "(:NAME \"old\" :TRIPLES ((\"alice\" \"knows\" \"bob\") (\"alice\" \"age\" 30)
  (:ALICE :TYPE :PERSON) (\"alice\" \"tags\" (1 2 3)) (\"alice\" \"h\" 1.5d0) (\"alice\" \"x\" NIL)))" s))
           (let ((g (load-graph path)))
             (is (equal "old" (graph-name g)))
             (is (= 6 (triple-count g)))
             (is-true (has-triple-p g "alice" "knows" "bob"))
             (is-true (has-triple-p g "alice" "age" 30))
             (is-true (has-triple-p g :alice :type :person))
             (is (equal '(1 2 3) (triple-object (first (get-triples g :predicate "tags")))))
             (is-true (has-triple-p g "alice" "h" 1.5d0))
             (is-true (has-triple-p g "alice" "x" nil))))
      (when (probe-file path) (delete-file path)))))

(test load-graph-reads-literals-of-earlier-versions
  "load-graph reads the #<rdf-literal ...> notation earlier versions of
save-graph wrote for literals, which could not be loaded, as the
interned literals; any other #< and #. in it are refused"
  (let ((path (merge-pathnames "test-data/test-old-literals.ariadne"
                               (asdf:system-source-directory :ariadne-tests)))
        (xsd *persist-xsd*))
    (flet ((write-file (text)
             (with-open-file (s path :direction :output :if-exists :supersede)
               (write-string text s))))
      (unwind-protect
           (progn
             (write-file (format nil "(:NAME \"old\" :TRIPLES
 ((\"http://e/a\" \"http://e/typed\" #<rdf-literal \"x\"^^http://e/dt>)
  (\"http://e/a\" \"http://e/lang\" #<rdf-literal \"chat\"@fr>)
  (\"http://e/a\" \"http://e/int\"
   #<rdf-literal 1 (lexical \"01\")^^~0@*~Ainteger>)
  (\"http://e/a\" \"http://e/dec\"
   #<rdf-literal 1.5 (lexical \"1.50\")^^~0@*~Adecimal>)
  (\"http://e/a\" \"http://e/dbl\" #<rdf-literal 2.5d0^^~0@*~Adouble>)
  (\"http://e/a\" \"http://e/bool\" #<rdf-literal T^^~0@*~Aboolean>)
  (\"http://e/a\" \"http://e/str\" #<rdf-literal \"a>b \\\"q\\\" ^^ @x\"^^~0@*~Astring>)
  (\"http://e/a\" \"http://e/nodt\" #<rdf-literal \"y\"^^NIL>)
  (\"http://e/a\" \"http://e/plain\" \"http://e/b\")))" xsd))
             (let ((g (load-graph path)))
               (is (= 9 (triple-count g)))
               (is (eq (intern-literal "x" "http://e/dt") (persist-object g "http://e/typed")))
               (is (eq (intern-literal "chat" "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" "fr")
                       (persist-object g "http://e/lang")))
               (is (eq (intern-literal 1 (format nil "~Ainteger" xsd) nil "01") (persist-object g "http://e/int")))
               (is (eq (intern-literal 1.5 (format nil "~Adecimal" xsd) nil "1.50") (persist-object g "http://e/dec")))
               (is (eq (intern-literal 2.5d0 (format nil "~Adouble" xsd)) (persist-object g "http://e/dbl")))
               (is (eq (intern-literal t (format nil "~Aboolean" xsd)) (persist-object g "http://e/bool")))
               (is (eq (intern-literal "a>b \"q\" ^^ @x" (format nil "~Astring" xsd)) (persist-object g "http://e/str")))
               (is (eq (intern-literal "y" nil) (persist-object g "http://e/nodt")))
               (is (equal "http://e/b" (persist-object g "http://e/plain"))))
             (write-file "(:name \"x\" :triples ((\"a\" \"b\" #<hash-table {100}>)))")
             (signals reader-error (load-graph path))
             (write-file "(:name \"x\" :triples ((\"a\" \"b\" #<rdf-literal #.*package*^^http://e/dt>)))")
             (signals ariadne::persisted-read-eval-error (load-graph path)))
        (when (probe-file path) (delete-file path))))))

(test load-graph-literal-entries-do-not-evaluate
  "#. in a literal entry is refused as anywhere else in a saved file,
and a malformed literal entry signals an error"
  (let ((path (merge-pathnames "test-data/test-literal-eval.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (flet ((load-text (text)
             (with-open-file (s path :direction :output :if-exists :supersede)
               (write-string text s))
             (load-graph path)))
      (unwind-protect
           (progn
             (signals ariadne::persisted-read-eval-error
               (load-text "(:name \"x\" :triples ((\"a\" \"b\" #.(progn (error \"ran\")) :datatype \"http://e/dt\")))"))
             (signals ariadne::persisted-read-eval-error
               (load-text "(:name \"x\" :triples ((\"a\" \"b\" \"x\" :datatype #.(progn \"http://e/dt\"))))"))
             (signals error (load-text "(:name \"x\" :triples ((\"a\" \"b\" \"x\" :datatype)))"))
             (signals error (load-text "(:name \"x\" :triples ((\"a\" \"b\" \"x\" :colour \"red\")))"))
             (signals error (load-text "(:name \"x\" :triples ((\"a\" \"b\" nil :nan :long-float)))")))
        (when (probe-file path) (delete-file path))))))

(test load-graph-reads-nan-entries
  "A NaN entry, which save-graph writes for a NaN double on SBCL, loads
as a NaN of its float type also on ECL, where computing the NaN
signalled FLOATING-POINT-INVALID-OPERATION"
  (let ((path (merge-pathnames "test-data/test-nan.ariadne"
                               (asdf:system-source-directory :ariadne-tests))))
    (unwind-protect
         (progn
           (with-open-file (s path :direction :output :if-exists :supersede)
             (format s "(:name \"x\" :triples ((\"http://e/a\" \"http://e/nan\" nil :datatype \"~Adouble\" :nan :double-float)
  (\"http://e/a\" \"http://e/bare\" nil :nan :single-float)))" *persist-xsd*))
           (let* ((g (load-graph path))
                  (lit (persist-object g "http://e/nan"))
                  (bare (persist-object g "http://e/bare")))
             (is (= 2 (triple-count g)))
             (is (equal (format nil "~Adouble" *persist-xsd*) (rdf-literal-datatype lit)))
             (is (typep (rdf-literal-value lit) 'double-float))
             (is-true (ariadne::persisted-nan-p (rdf-literal-value lit)))
             (is (typep bare 'single-float))
             (is-true (ariadne::persisted-nan-p bare))))
      (when (probe-file path) (delete-file path)))))
