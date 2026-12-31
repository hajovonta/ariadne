;;;; tests/suite-sparql-update-11.lisp
;;;; SPARQL 1.1 Update: the request parser (parse-sparql-update) and the
;;;; graph store API of sparql-update

(in-package #:ariadne/tests)
(in-suite :sparql-update-11)

(defparameter *su-ns* "http://ex.org/")

(defun su-iri (local)
  (concatenate 'string *su-ns* local))

(defun su-named (iri named)
  (cdr (assoc iri named :test #'equal)))

;;; Parser

(test update-parse-operation-list
  "Operations separated by ';' come back in order, with PREFIX between them"
  (let ((ops (parse-sparql-update
              "PREFIX ex: <http://ex.org/>
               INSERT DATA { ex:a ex:p ex:b } ;
               PREFIX ex2: <http://ex2.org/>
               DELETE WHERE { ?s ex2:q ?o } ;
               CLEAR SILENT GRAPH ex:g ;
               DROP ALL ;
               CREATE GRAPH <http://ex.org/g2> ;
               LOAD <http://ex.org/doc> INTO GRAPH ex:g ;
               COPY DEFAULT TO ex:g ;
               WITH ex:g DELETE { ?s ?p ?o } INSERT { ?s ?p ex:new } USING NAMED ex:n WHERE { ?s ?p ?o } ;")))
    (is (equal '(:insert-data :delete-where :clear :drop :create :load :copy :modify)
               (mapcar #'first ops)))
    (is (equal (list (list (su-iri "a") (su-iri "p") (su-iri "b") nil)) (second (first ops))))
    (is (equal "http://ex2.org/q" (second (first (second (second ops))))))
    (is (equal (list :clear :silent t :target (list :graph (su-iri "g"))) (third ops)))
    (is (equal '(:drop :silent nil :target :all) (fourth ops)))
    (is (equal (list :load :silent nil :source (su-iri "doc") :into (su-iri "g")) (sixth ops)))
    (is (equal (list :copy :silent nil :from :default :to (su-iri "g")) (seventh ops)))
    (let ((modify (eighth ops)))
      (is (equal (su-iri "g") (getf (rest modify) :with)))
      (is (equal (list (su-iri "n")) (getf (rest modify) :using-named)))
      (is (= 1 (length (getf (rest modify) :insert))))
      (is (eq 'ariadne::select (first (getf (rest modify) :where)))))))

(test update-parse-empty-request
  "An empty request, or only a prologue, has no operations"
  (is (null (parse-sparql-update "")))
  (is (null (parse-sparql-update "# nothing")))
  (is (null (parse-sparql-update "BASE <http://ex.org/> PREFIX : <http://ex.org/>"))))

(test update-parse-quad-shapes
  "; , a and GRAPH blocks give one quad per triple"
  (let ((quads (second (first (parse-sparql-update
                                "PREFIX : <http://ex.org/>
                                 INSERT DATA { :s a :C ; :p 1, 2 . GRAPH :g { :s :q :o } }")))))
    (is (= 4 (length quads)))
    (is (member (list (su-iri "s") "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" (su-iri "C") nil)
                quads :test #'equal))
    (is (member (list (su-iri "s") (su-iri "q") (su-iri "o") (su-iri "g")) quads :test #'equal))))

(test update-parse-negative-syntax
  "Static restrictions of the Update grammar signal errors"
  ;; variable in INSERT DATA / DELETE DATA
  (signals error (parse-sparql-update "INSERT DATA { ?s <http://ex.org/p> <http://ex.org/o> }"))
  (signals error (parse-sparql-update "INSERT DATA { GRAPH ?g { <http://ex.org/s> <http://ex.org/p> 1 } }"))
  ;; blank nodes in DELETE DATA, DELETE WHERE, DELETE templates
  (signals error (parse-sparql-update "DELETE DATA { _:a <http://ex.org/p> <http://ex.org/o> }"))
  (signals error (parse-sparql-update "DELETE WHERE { [] <http://ex.org/p> ?o }"))
  (signals error (parse-sparql-update "DELETE { ?s <http://ex.org/p> [] } WHERE { ?s ?p ?o }"))
  ;; a blank node label of INSERT DATA in another operation
  (signals error (parse-sparql-update
                  "INSERT DATA { _:b <http://ex.org/p> 1 } ; INSERT DATA { _:b <http://ex.org/p> 2 }"))
  ;; nested GRAPH, missing template, separators
  (signals error (parse-sparql-update
                  "INSERT DATA { GRAPH <http://ex.org/g> { GRAPH <http://ex.org/h> { <http://ex.org/s> <http://ex.org/p> 1 } } }"))
  (signals error (parse-sparql-update "INSERT WHERE { ?s ?p ?o }"))
  (signals error (parse-sparql-update "CREATE GRAPH <http://ex.org/g> CREATE GRAPH <http://ex.org/h>"))
  (signals error (parse-sparql-update "CREATE GRAPH <http://ex.org/g> ;;"))
  ;; query-level errors in a WHERE clause
  (signals error (parse-sparql-update
                  "INSERT { ?s ?p ?o } WHERE { ?s ?p ?o BIND (1 AS ?o) }")))

(test update-parse-allowed-bnode-reuse
  "The same label in two GRAPH blocks of one INSERT DATA, or in the
templates of two operations, is allowed"
  (finishes (parse-sparql-update
             "INSERT DATA { GRAPH <http://ex.org/g1> { _:b <http://ex.org/p> 1 }
                            GRAPH <http://ex.org/g2> { _:b <http://ex.org/p> 1 } }"))
  (finishes (parse-sparql-update
             "INSERT { _:b <http://ex.org/p> 1 } WHERE {} ; INSERT { _:b <http://ex.org/p> 2 } WHERE {}")))

;;; Evaluation

(test update-several-operations
  "Several operations run in order; PREFIX declarations accumulate"
  (let ((g (make-graph)))
    (multiple-value-bind (count named)
        (sparql-update g "PREFIX ex: <http://ex.org/>
                          INSERT DATA { ex:a ex:p ex:b } ;
                          PREFIX ex2: <http://ex2.org/>
                          INSERT DATA { ex:a ex2:q 1 } ;
                          DELETE DATA { ex:a ex:p ex:b }")
      (is (= 3 count))
      (is (null named))
      (is (= 1 (triple-count g)))
      (is-true (has-triple-p g (su-iri "a") "http://ex2.org/q"
                             (ariadne::intern-literal 1 ariadne::+xsd-integer+))))))

(test update-insert-data-named-graphs
  "INSERT DATA with GRAPH blocks creates named graphs and returns the new alist"
  (let ((g (make-graph)))
    (multiple-value-bind (count named)
        (sparql-update g (format nil "INSERT DATA { <~A> <~A> <~A> GRAPH <~A> { <~A> <~A> <~A> } }"
                                 (su-iri "s") (su-iri "p") (su-iri "o")
                                 (su-iri "g1") (su-iri "s") (su-iri "p") (su-iri "o2")))
      (is (= 2 count))
      (is (= 1 (triple-count g)))
      (is (= 1 (length named)))
      (let ((g1 (su-named (su-iri "g1") named)))
        (is-true g1)
        (is-true (has-triple-p g1 (su-iri "s") (su-iri "p") (su-iri "o2")))
        ;; An existing named graph is modified in place
        (multiple-value-bind (count2 named2)
            (sparql-update g (format nil "INSERT DATA { GRAPH <~A> { <~A> <~A> <~A> } }"
                                     (su-iri "g1") (su-iri "s") (su-iri "p") (su-iri "o3"))
                           named)
          (is (= 1 count2))
          (is (eq g1 (su-named (su-iri "g1") named2)))
          (is (= 2 (triple-count g1))))))))

(test update-insert-data-same-bnode
  "One blank node label is one new node, also across GRAPH blocks"
  (let ((g (make-graph)))
    (add-triple g "_:b" (su-iri "p") (su-iri "old"))
    (multiple-value-bind (count named)
        (sparql-update g (format nil "INSERT DATA { _:b <~A> 1 . GRAPH <~A> { _:b <~A> 2 } }"
                                 (su-iri "p") (su-iri "g") (su-iri "p")))
      (is (= 2 count))
      (let* ((new (find (su-iri "old") (get-triples g :predicate (su-iri "p"))
                        :key #'triple-object :test-not #'equal))
             (other (first (get-triples (su-named (su-iri "g") named)))))
        (is-true (ariadne::blank-node-p (triple-subject new)))
        ;; a fresh node, not the _:b already in the store
        (is (not (equal "_:b" (triple-subject new))))
        (is (equal (triple-subject new) (triple-subject other)))))))

(test update-delete-where-join
  "DELETE WHERE is one group pattern: only triples of joined solutions go"
  (let ((g (make-graph)))
    (add-triple g (su-iri "a") (su-iri "knows") (su-iri "b"))
    (add-triple g (su-iri "b") (su-iri "name") (ariadne::intern-literal "B" ariadne::+xsd-string+))
    (add-triple g (su-iri "c") (su-iri "knows") (su-iri "d"))
    (add-triple g (su-iri "e") (su-iri "name") (ariadne::intern-literal "E" ariadne::+xsd-string+))
    (let ((count (sparql-update g (format nil "DELETE WHERE { ?x <~A> ?y . ?y <~A> ?n }"
                                          (su-iri "knows") (su-iri "name")))))
      (is (= 2 count))
      (is (= 2 (triple-count g)))
      (is-false (has-triple-p g (su-iri "a") (su-iri "knows") (su-iri "b")))
      (is-true (has-triple-p g (su-iri "c") (su-iri "knows") (su-iri "d")))
      (is (= 1 (length (get-triples g :subject (su-iri "e"))))))))

(test update-delete-where-graph
  "DELETE WHERE with GRAPH ?g deletes from the named graphs"
  (let ((g (make-graph)) (g1 (make-graph)) (g2 (make-graph)))
    (add-triple g (su-iri "s") (su-iri "p") (su-iri "o"))
    (add-triple g1 (su-iri "s") (su-iri "p") (su-iri "o"))
    (add-triple g2 (su-iri "s") (su-iri "q") (su-iri "o"))
    (let ((named (list (cons (su-iri "g1") g1) (cons (su-iri "g2") g2))))
      (multiple-value-bind (count named2)
          (sparql-update g (format nil "DELETE WHERE { GRAPH ?g { ?s <~A> ?o } }" (su-iri "p")) named)
        (is (= 1 count))
        (is (equal named named2))
        (is (= 0 (triple-count g1)))
        (is (= 1 (triple-count g2)))
        (is (= 1 (triple-count g)))))))

(test update-counts
  "The count is the number of triples actually added or removed"
  (let ((g (make-graph)))
    (is (= 1 (sparql-update g "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o> }")))
    (is (= 0 (sparql-update g "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o> }")))
    (is (= 0 (sparql-update g "DELETE DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/x> }")))
    (is (= 1 (sparql-update g "DELETE DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o> }")))
    (is (= 0 (triple-count g)))))

(test update-syntax-error-changes-nothing
  "The whole request is parsed before any operation runs"
  (let ((g (make-graph)))
    (signals error (sparql-update g "INSERT DATA { <http://ex.org/s> <http://ex.org/p> 1 } ;
                                     DELETE DATA { ?s <http://ex.org/p> 1 }"))
    (is (= 0 (triple-count g)))))

(test update-boolean-false-stored-as-nil
  "false is stored as NIL, as the Turtle importer stores it, and DELETE DATA finds it"
  (let ((g (make-graph)))
    (sparql-update g "INSERT DATA { <http://ex.org/s> <http://ex.org/p> false , true }")
    (is-true (has-triple-p g "http://ex.org/s" "http://ex.org/p" nil))
    (is-true (has-triple-p g "http://ex.org/s" "http://ex.org/p" t))
    (is (= 2 (sparql-update g "DELETE DATA { <http://ex.org/s> <http://ex.org/p> false, true }")))
    (is (= 0 (triple-count g)))))
