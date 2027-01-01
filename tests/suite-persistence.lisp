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
