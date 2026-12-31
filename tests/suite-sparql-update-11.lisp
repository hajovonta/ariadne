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

;;; DELETE / INSERT ... WHERE

(defun su-graph (&rest triples)
  "A new graph with TRIPLES, each a list of local names under *SU-NS*."
  (let ((g (make-graph)))
    (dolist (tr triples g)
      (apply #'add-triple g (mapcar #'su-iri tr)))))

(defun su-has (g s p o)
  (has-triple-p g (su-iri s) (su-iri p) (su-iri o)))

(test update-modify-join-one-evaluation
  "DELETE / INSERT ... WHERE: the WHERE join is evaluated once, before the
deletions, and both templates use its solutions"
  (let ((g (su-graph '("a" "p" "x") '("a" "type" "T") '("b" "p" "y"))))
    (multiple-value-bind (count named)
        (sparql-update g "PREFIX : <http://ex.org/>
                          DELETE { ?s :p ?o } INSERT { ?s :q ?o }
                          WHERE { ?s :p ?o . ?s :type :T }")
      (is (= 2 count))
      (is (null named))
      (is-false (su-has g "a" "p" "x"))
      (is-true (su-has g "a" "q" "x"))
      ;; b has no type, so the join leaves it alone
      (is-true (su-has g "b" "p" "y"))
      (is-false (su-has g "b" "q" "y"))
      (is (= 3 (triple-count g))))))

(test update-modify-with-graph-template
  "WITH sets the graph of the WHERE and of templates without GRAPH; a
GRAPH template writes into (and creates) a named graph"
  (let* ((g (su-graph '("d" "p" "o")))
         (src (su-graph '("s" "p" "o")))
         (named (list (cons (su-iri "src") src))))
    (multiple-value-bind (count named2)
        (sparql-update g "PREFIX : <http://ex.org/>
                          WITH :src DELETE { ?s :p ?o } INSERT { GRAPH :dst { ?s :p ?o } }
                          WHERE { ?s :p ?o }"
                       named)
      (is (= 2 count))
      (is (= 0 (triple-count src)))
      (is-true (su-has (su-named (su-iri "dst") named2) "s" "p" "o"))
      ;; the default graph was neither matched nor changed
      (is (= 1 (triple-count g)))
      (is-true (su-has g "d" "p" "o")))))

(test update-modify-using
  "USING makes the merge of its graphs the default graph of the WHERE,
USING NAMED gives the only named graphs it sees"
  (let* ((g (su-graph '("d" "p" "o")))
         (g1 (su-graph '("s1" "p" "o")))
         (g2 (su-graph '("s2" "p" "o")))
         (named (list (cons (su-iri "g1") g1) (cons (su-iri "g2") g2))))
    (sparql-update g "PREFIX : <http://ex.org/>
                      INSERT { ?s :seen :using } USING :g1 WHERE { ?s :p ?o }"
                   named)
    (is-true (su-has g "s1" "seen" "using"))
    (is-false (su-has g "d" "seen" "using"))
    (sparql-update g "PREFIX : <http://ex.org/>
                      INSERT { ?s :seen ?g } USING NAMED :g2 WHERE { GRAPH ?g { ?s :p ?o } }"
                   named)
    (is-true (su-has g "s2" "seen" "g2"))
    (is-false (su-has g "s1" "seen" "g1"))
    ;; with USING NAMED alone the default graph of the WHERE is empty
    (is (= 0 (sparql-update g "PREFIX : <http://ex.org/>
                               INSERT { ?s :seen :default } USING NAMED :g2 WHERE { ?s :p ?o }"
                            named)))))

(test update-modify-fresh-bnode-per-solution
  "Blank nodes of an INSERT template are new for each solution"
  (let ((g (su-graph '("a" "p" "x") '("b" "p" "y"))))
    (is (= 4 (sparql-update g "PREFIX : <http://ex.org/>
                               INSERT { ?s :has [ :v ?o ] } WHERE { ?s :p ?o }")))
    (let ((nodes (mapcar #'triple-object (get-triples g :predicate (su-iri "has")))))
      (is (= 2 (length nodes)))
      (is (every #'ariadne::blank-node-p nodes))
      (is (not (equal (first nodes) (second nodes))))
      (is (= 2 (length (get-triples g :predicate (su-iri "v"))))))))

;;; Graph management

(test update-create-drop-clear
  "CREATE, CLEAR and DROP; errors for an existing / missing graph unless SILENT"
  (let* ((g (su-graph '("d" "p" "o")))
         (named (nth-value 1 (sparql-update g "CREATE GRAPH <http://ex.org/g>"))))
    (is (= 1 (length named)))
    (is (= 0 (triple-count (su-named (su-iri "g") named))))
    (signals error (sparql-update g "CREATE GRAPH <http://ex.org/g>" named))
    (is (equal named (nth-value 1 (sparql-update g "CREATE SILENT GRAPH <http://ex.org/g>" named))))
    (setf named (nth-value 1 (sparql-update g "INSERT DATA { GRAPH <http://ex.org/g> { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o> } }" named)))
    ;; CLEAR keeps the graph, DROP removes it
    (is (= 1 (sparql-update g "CLEAR GRAPH <http://ex.org/g>" named)))
    (is (= 1 (length named)))
    (is (= 0 (triple-count (su-named (su-iri "g") named))))
    (is (null (nth-value 1 (sparql-update g "DROP GRAPH <http://ex.org/g>" named))))
    (signals error (sparql-update g "DROP GRAPH <http://ex.org/missing>" named))
    (signals error (sparql-update g "CLEAR GRAPH <http://ex.org/missing>" named))
    (is (= 0 (sparql-update g "DROP SILENT GRAPH <http://ex.org/missing>" named)))
    (is (= 0 (sparql-update g "CLEAR SILENT GRAPH <http://ex.org/missing>" named)))
    (is (= 1 (triple-count g)))
    (is (= 1 (sparql-update g "DROP DEFAULT")))
    (is (= 0 (triple-count g)))))

(test update-drop-clear-named-all
  "NAMED and ALL targets"
  (let ((g (su-graph '("d" "p" "o")))
        (named (list (cons (su-iri "g1") (su-graph '("s" "p" "o")))
                     (cons (su-iri "g2") (su-graph '("s" "p" "o2"))))))
    (multiple-value-bind (count named2) (sparql-update g "CLEAR NAMED" named)
      (is (= 2 count))
      (is (= 2 (length named2)))
      (is (= 1 (triple-count g))))
    (multiple-value-bind (count named2) (sparql-update g "DROP ALL" named)
      (is (= 1 count))
      (is (null named2))
      (is (= 0 (triple-count g))))))

(test update-add-copy-move
  "ADD, COPY and MOVE between named graphs and DEFAULT"
  (let ((g (su-graph '("d" "p" "o")))
        (named (list (cons (su-iri "g1") (su-graph '("s" "p" "o1")))
                     (cons (su-iri "g2") (su-graph '("s" "p" "old"))))))
    ;; ADD keeps what the destination has
    (is (= 1 (sparql-update g "ADD <http://ex.org/g1> TO <http://ex.org/g2>" named)))
    (is (= 2 (triple-count (su-named (su-iri "g2") named))))
    ;; COPY replaces it: 2 removed, 1 added
    (is (= 3 (sparql-update g "COPY <http://ex.org/g1> TO <http://ex.org/g2>" named)))
    (is-true (su-has (su-named (su-iri "g2") named) "s" "p" "o1"))
    (is (= 1 (triple-count (su-named (su-iri "g2") named))))
    ;; COPY DEFAULT to a new graph creates it
    (multiple-value-bind (count named2) (sparql-update g "COPY DEFAULT TO <http://ex.org/g3>" named)
      (is (= 1 count))
      (is-true (su-has (su-named (su-iri "g3") named2) "d" "p" "o"))
      (is (= 1 (triple-count g)))
      (setf named named2))
    ;; MOVE to DEFAULT empties the default graph first and drops the source
    (multiple-value-bind (count named2) (sparql-update g "MOVE <http://ex.org/g1> TO DEFAULT" named)
      (is (= 3 count))
      (is (null (su-named (su-iri "g1") named2)))
      (is (= 1 (triple-count g)))
      (is-true (su-has g "s" "p" "o1"))
      (setf named named2))
    ;; the same graph as source and destination: nothing happens
    (is (= 0 (sparql-update g "MOVE <http://ex.org/g2> TO <http://ex.org/g2>" named)))
    (is (= 1 (triple-count (su-named (su-iri "g2") named))))
    ;; a missing source is an error unless SILENT
    (signals error (sparql-update g "ADD <http://ex.org/missing> TO DEFAULT" named))
    (is (= 0 (sparql-update g "COPY SILENT <http://ex.org/missing> TO DEFAULT" named)))
    (is (= 1 (triple-count g)))))

;;; LOAD

(defun su-file-iri (path)
  (concatenate 'string "file://" (namestring path)))

(test update-load-file
  "LOAD of a file: IRI into the default graph and INTO a new graph; the
document's blank nodes are new nodes"
  (uiop:with-temporary-file (:pathname path :type "ttl")
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string "@prefix : <http://ex.org/> . :s :p :o . _:b :p :o2 ." out))
    (let ((g (make-graph)))
      (add-triple g "_:b" (su-iri "q") (su-iri "x"))
      (is (= 2 (sparql-update g (format nil "LOAD <~A>" (su-file-iri path)))))
      (is-true (su-has g "s" "p" "o"))
      (let ((b (triple-subject (first (get-triples g :object (su-iri "o2"))))))
        (is-true (ariadne::blank-node-p b))
        (is (not (equal "_:b" b))))
      (multiple-value-bind (count named)
          (sparql-update g (format nil "LOAD <~A> INTO GRAPH <http://ex.org/g>" (su-file-iri path)))
        (is (= 2 count))
        (is (= 2 (triple-count (su-named (su-iri "g") named))))))))

(test update-load-rdf-xml-file
  "LOAD reads a .rdf file as RDF/XML"
  (uiop:with-temporary-file (:pathname path :type "rdf")
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string "<?xml version=\"1.0\"?>
<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" xmlns:ex=\"http://ex.org/\">
  <rdf:Description rdf:about=\"http://ex.org/s\"><ex:p rdf:resource=\"http://ex.org/o\"/></rdf:Description>
</rdf:RDF>" out))
    (let ((g (make-graph)))
      (is (= 1 (sparql-update g (format nil "LOAD <~A>" (su-file-iri path)))))
      (is-true (su-has g "s" "p" "o")))))

(test update-load-errors-and-silent
  "LOAD of an unknown scheme or a missing file is an error, a no-op with SILENT"
  (let ((g (make-graph)))
    (signals error (sparql-update g "LOAD <somescheme://ex.org/doc>"))
    (signals error (sparql-update g "LOAD <file:///nonexistent/ariadne-test-doc.ttl>"))
    (multiple-value-bind (count named)
        (sparql-update g "LOAD SILENT <somescheme://ex.org/doc> INTO GRAPH <http://ex.org/g> ;
                          INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o> }")
      ;; the request goes on after the silent failure
      (is (= 1 count))
      (is (null named)))))

(test update-web-server-refuses-load
  "The /update handler of the web server does not LOAD files"
  (uiop:with-temporary-file (:pathname path :type "ttl")
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string "<http://ex.org/s> <http://ex.org/p> <http://ex.org/o> ." out))
    (let ((g (make-graph)))
      (is (search "error" (ariadne::sparql-update-json g (format nil "LOAD <~A>" (su-file-iri path)))))
      (is (= 0 (triple-count g))))))
