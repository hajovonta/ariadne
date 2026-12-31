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
    (let ((g (make-graph))
          (*sparql-update-load-schemes* '("file")))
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
    (let ((g (make-graph))
          (*sparql-update-load-schemes* '("file")))
      (is (= 1 (sparql-update g (format nil "LOAD <~A>" (su-file-iri path)))))
      (is-true (su-has g "s" "p" "o")))))

(test update-load-errors-and-silent
  "LOAD of an unknown scheme or a missing file is an error, a no-op with SILENT"
  (let ((g (make-graph))
        (*sparql-update-load-schemes* '("file" "http" "https" "somescheme")))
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

;;; Review v1: LOAD off by default, http LOAD, DROP / MOVE leave graph
;;; objects alone, the /update endpoint and named graphs

(test update-load-off-by-default
  "LOAD reads nothing unless *sparql-update-load-schemes* allows the scheme"
  (is (null *sparql-update-load-schemes*))
  (uiop:with-temporary-file (:pathname path :type "ttl")
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string "<http://ex.org/s> <http://ex.org/p> <http://ex.org/o> ." out))
    (let ((g (make-graph))
          (load (format nil "LOAD <~A>" (su-file-iri path))))
      (signals error (sparql-update g load))
      (is (= 0 (sparql-update g (format nil "LOAD SILENT <~A>" (su-file-iri path)))))
      (is (= 0 (triple-count g)))
      ;; allowing http does not allow file
      (let ((*sparql-update-load-schemes* '("http" "https")))
        (signals error (sparql-update g load)))
      (let ((*sparql-update-load-schemes* '("file")))
        (is (= 1 (sparql-update g load)))))))

(test update-load-decode-body
  "An http LOAD body is decoded with the charset of its Content-Type, else as UTF-8"
  (let ((latin1 (babel:string-to-octets "café" :encoding :latin-1))
        (utf8 (babel:string-to-octets "é" :encoding :utf-8)))
    (is (string= "café" (ariadne::sparql-update-decode-body latin1 "text/turtle; charset=ISO-8859-1")))
    (is (string= "café" (ariadne::sparql-update-decode-body latin1 "text/turtle;charset=\"iso-8859-1\"")))
    (is (string= "é" (ariadne::sparql-update-decode-body utf8 "application/n-triples")))
    (is (string= "é" (ariadne::sparql-update-decode-body utf8 nil)))
    (is (string= "é" (ariadne::sparql-update-decode-body utf8 "text/turtle; charset=utf8")))
    (is (string= "é" (ariadne::sparql-update-decode-body utf8 "text/turtle; charset=UTF-8")))
    (signals error (ariadne::sparql-update-decode-body utf8 "text/turtle; charset=no-such-charset"))
    ;; the charset name of a server is not interned
    (signals error (ariadne::sparql-update-decode-body utf8 "text/turtle; charset=su-unknown-cs-4711"))
    (is (null (find-symbol "SU-UNKNOWN-CS-4711" :keyword)))))

(defun su-serve-once (socket response)
  "Accept one connection on the usocket SOCKET, read the request head and
answer with the octets RESPONSE."
  (let* ((conn (usocket:socket-accept socket :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream conn)))
    (unwind-protect
         (let ((last nil))
           ;; read up to the empty line that ends the request head
           (loop for b = (read-byte stream nil)
                 while b
                 do (push b last)
                    (when (and (>= (length last) 4)
                               (equal (subseq last 0 4) '(10 13 10 13)))
                      (return)))
           (write-sequence response stream)
           (finish-output stream))
      (usocket:socket-close conn))))

(defun su-http-response (content-type body)
  "The octets of an HTTP 200 response with the octets BODY."
  (let ((crlf (format nil "~C~C" #\Return #\Newline)))
    (concatenate '(vector (unsigned-byte 8))
                 (babel:string-to-octets
                  (format nil "HTTP/1.1 200 OK~AContent-Type: ~A~AContent-Length: ~D~AConnection: close~A~A"
                          crlf content-type crlf (length body) crlf crlf crlf)
                  :encoding :latin-1)
                 body)))

(defmacro su-with-http-server ((port response) &body body)
  "Run BODY with PORT bound to the port of a local server that answers one
request with the octets RESPONSE."
  (let ((socket (gensym "SOCKET")) (server (gensym "SERVER")) (octets (gensym "OCTETS")))
    `(let* ((,octets ,response)
            (,socket (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                         :element-type '(unsigned-byte 8)))
            (,port (usocket:get-local-port ,socket))
            (,server (bt:make-thread (lambda () (ignore-errors (su-serve-once ,socket ,octets)))
                                     :name "su-http-server")))
       (unwind-protect (progn ,@body)
         (bt:join-thread ,server)
         (usocket:socket-close ,socket)))))

(test update-load-http-charset
  "http LOAD from a local server: the document is decoded with its charset
and parsed as Turtle"
  (su-with-http-server (port (su-http-response
                              "text/turtle; charset=ISO-8859-1"
                              (babel:string-to-octets "<http://ex.org/s> <http://ex.org/p> \"café\" ."
                                                      :encoding :latin-1)))
    (let ((g (make-graph))
          (*sparql-update-load-schemes* '("http"))
          (*sparql-update-load-timeout* 10))
      (is (= 1 (sparql-update g (format nil "LOAD <http://127.0.0.1:~D/doc.ttl>" port))))
      (is-true (has-triple-p g (su-iri "s") (su-iri "p")
                             (ariadne::intern-literal "café" ariadne::+xsd-string+))))))

#+sbcl
(test update-load-http-timeout
  "An http LOAD that gets no answer fails after *sparql-update-load-timeout*"
  (let* ((socket (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (port (usocket:get-local-port socket))
         (iri (format nil "http://127.0.0.1:~D/doc.ttl" port)))
    ;; The connection is made (the kernel queues it), but nobody answers
    (unwind-protect
         (let ((g (make-graph))
               (*sparql-update-load-schemes* '("http"))
               (*sparql-update-load-timeout* 1)
               (start (get-internal-real-time)))
           (signals error (sparql-update g (format nil "LOAD <~A>" iri)))
           (is (= 0 (sparql-update g (format nil "LOAD SILENT <~A>" iri))))
           (is (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 10)))
      (usocket:socket-close socket))))

(test update-drop-move-keep-graph-objects
  "DROP and MOVE remove the alist entry and leave the graph object as it is"
  (let* ((g (su-graph '("d" "p" "o")))
         (a (su-graph '("s" "p" "a")))
         (named (list (cons (su-iri "x") g) (cons (su-iri "a") a))))
    ;; the default graph, also passed as the named graph x
    (multiple-value-bind (count named2) (sparql-update g "DROP GRAPH <http://ex.org/x>" named)
      (is (= 1 count))
      (is (null (su-named (su-iri "x") named2)))
      (is (= 1 (triple-count g)))
      (setf named named2))
    (multiple-value-bind (count named2) (sparql-update g "MOVE <http://ex.org/a> TO <http://ex.org/b>" named)
      (is (= 2 count))
      (is (null (su-named (su-iri "a") named2)))
      (is-true (su-has (su-named (su-iri "b") named2) "s" "p" "a"))
      ;; the object that was <a> still has its triple
      (is (= 1 (triple-count a))))
    ;; MOVE DEFAULT still empties the default graph
    (multiple-value-bind (count named2) (sparql-update g "MOVE DEFAULT TO <http://ex.org/c>")
      (is (= 2 count))
      (is (= 0 (triple-count g)))
      (is-true (su-has (su-named (su-iri "c") named2) "d" "p" "o")))))

(test update-copy-same-object-two-names
  "ADD, COPY and MOVE between two names of the same graph object, or
DEFAULT and a name for the default graph object, change nothing"
  (let* ((g (make-graph))
         (a (su-graph '("s" "p" "o")))
         (named (list (cons (su-iri "a") a) (cons (su-iri "b") a))))
    (is (= 0 (sparql-update g "COPY <http://ex.org/a> TO <http://ex.org/b>" named)))
    (is (= 1 (triple-count a))))
  (let* ((g (su-graph '("s" "p" "o1") '("s" "p" "o2")))
         (named (list (cons (su-iri "x") g))))
    (dolist (req '("MOVE DEFAULT TO <http://ex.org/x>" "COPY DEFAULT TO <http://ex.org/x>"
                   "ADD DEFAULT TO <http://ex.org/x>" "MOVE <http://ex.org/x> TO DEFAULT"
                   "COPY <http://ex.org/x> TO DEFAULT"))
      (multiple-value-bind (count named2) (sparql-update g req named)
        (is (= 0 count) "~A" req)
        (is (= 2 (triple-count g)) "~A" req)
        (is (eq g (su-named (su-iri "x") named2)) "~A" req)))))

(defparameter *su-clearing-requests*
  '("INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o1> .
                   <http://ex.org/s> <http://ex.org/p> <http://ex.org/o2> }"
    "CLEAR DEFAULT"
    "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o3> }"
    "COPY <http://ex.org/a> TO DEFAULT"
    "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o4> }"
    "MOVE DEFAULT TO <http://ex.org/b>"
    "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o5> }"
    "DROP ALL"
    "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o6> }"
    "CLEAR ALL")
  "Requests that empty the default graph in every way Update can; each
needs a fresh named graph <a> holding (s p a).")

(defun su-run-clearing-requests (g)
  "Run *SU-CLEARING-REQUESTS* on G, each with a fresh <a>. Returns the
list of counts."
  (loop for req in *su-clearing-requests*
        collect (sparql-update g req (list (cons (su-iri "a") (su-graph '("s" "p" "a")))))))

(test update-clear-writes-txlog
  "CLEAR, COPY, MOVE and DROP write their removals to the transaction log,
so replaying it gives the live graph"
  (uiop:with-temporary-file (:pathname path :keep nil)
    (let ((g (make-graph)))
      (start-txlog g path)
      (unwind-protect
           (progn
             (is (equal '(2 2 1 2 1 4 1 2 1 2) (su-run-clearing-requests g)))
             (is (= 0 (triple-count g)))
             (sparql-update g "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o7> }"))
        (stop-txlog g))
      (let ((replayed (make-graph)))
        (replay-txlog replayed path)
        (is (= 1 (triple-count replayed)))
        (is-true (su-has replayed "s" "p" "o7"))))))

(test update-clear-txlog-complete-when-callback-errors
  "A :remove callback that signals an error during CLEAR does not keep the
remaining removals out of the transaction log"
  (uiop:with-temporary-file (:pathname path :keep nil)
    (let ((g (make-graph))
          (calls 0))
      (start-txlog g path)
      (unwind-protect
           (progn
             (sparql-update g "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o1> .
                                             <http://ex.org/s> <http://ex.org/p> <http://ex.org/o2> .
                                             <http://ex.org/s> <http://ex.org/p> <http://ex.org/o3> }")
             (on-graph-event g "su-fail" :event :remove
                             :callback (lambda (e)
                                         (declare (ignore e))
                                         (incf calls)
                                         (error "callback failure")))
             (signals error (sparql-update g "CLEAR DEFAULT"))
             (is (= 1 calls))
             (is (= 0 (triple-count g))))
        (stop-txlog g))
      (let ((replayed (make-graph)))
        (replay-txlog replayed path)
        (is (= 0 (triple-count replayed)))))))

(test update-clear-fires-remove-events
  "CLEAR and the other whole-graph removals fire one :remove event per triple"
  (let ((g (make-graph))
        (removed '()))
    (on-graph-event g "su-count" :event :remove
                    :callback (lambda (e) (push (getf e :object) removed)))
    (su-run-clearing-requests g)
    (is (equal (mapcar #'su-iri '("a" "o1" "o2" "o3" "o4" "o5" "o6"))
               (sort (copy-list removed) #'string<)))))

(test update-partitioned-graph
  "Update operations, also whole-graph removals, work on a partitioned graph"
  (let ((pg (make-partitioned-graph)))
    (is (equal '(2 2 1 2 1 4 1 2 1 2) (su-run-clearing-requests pg)))
    (is (= 0 (triple-count pg)))
    (sparql-update pg "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/o1> }")
    (is (= 1 (sparql-update pg "DROP DEFAULT")))
    (is (= 0 (triple-count pg))))
  ;; as a named graph
  (let ((g (su-graph '("s" "p" "o1") '("s" "p" "o2")))
        (pg (make-partitioned-graph)))
    (sparql-update pg "INSERT DATA { <http://ex.org/s> <http://ex.org/p> <http://ex.org/old> }")
    (let ((named (list (cons (su-iri "pg") pg))))
      (is (= 3 (sparql-update g "COPY DEFAULT TO <http://ex.org/pg>" named)))
      (is (= 2 (triple-count pg)))
      (is (= 2 (sparql-update g "CLEAR GRAPH <http://ex.org/pg>" named)))
      (is (= 0 (triple-count pg)))
      (is (= 1 (sparql-update g "INSERT { GRAPH <http://ex.org/pg> { ?s ?p ?o } } WHERE { ?s ?p <http://ex.org/o1> . BIND (<http://ex.org/o1> AS ?o) }" named)))
      (is-true (su-has pg "s" "p" "o1")))))

(defun su-json (json)
  (com.inuoe.jzon:parse json))

(test update-web-server-refuses-named-graphs
  "/update refuses, before changing anything, a request with an operation
that names a graph, since it has no named graphs to keep it in"
  (dolist (request '("MOVE DEFAULT TO <http://ex.org/x>"
                     "COPY DEFAULT TO <http://ex.org/x>"
                     "ADD <http://ex.org/x> TO DEFAULT"
                     "MOVE SILENT <http://ex.org/x> TO DEFAULT"
                     "CREATE GRAPH <http://ex.org/x>"
                     "CLEAR GRAPH <http://ex.org/x>"
                     "DROP SILENT GRAPH <http://ex.org/x>"
                     "INSERT DATA { GRAPH <http://ex.org/x> { <http://ex.org/s> <http://ex.org/p> 1 } }"
                     "DELETE DATA { GRAPH <http://ex.org/x> { <http://ex.org/d> <http://ex.org/p> <http://ex.org/o> } }"
                     "DELETE WHERE { GRAPH <http://ex.org/x> { ?s ?p ?o } }"
                     "INSERT { GRAPH ?g { ?s ?p ?o } } WHERE { BIND(<http://ex.org/x> AS ?g) ?s ?p ?o }"
                     "WITH <http://ex.org/x> INSERT { ?s ?p 1 } WHERE { ?s ?p ?o }"
                     "INSERT { ?s ?p 1 } USING <http://ex.org/x> WHERE { ?s ?p ?o }"
                     "INSERT { ?s ?p 1 } USING NAMED <http://ex.org/x> WHERE { ?s ?p ?o }"
                     "LOAD SILENT <http://ex.org/doc> INTO GRAPH <http://ex.org/x>"
                     "LOAD <http://ex.org/doc>"
                     ;; refused as a whole: the first operation does not run
                     "CLEAR DEFAULT ; MOVE DEFAULT TO <http://ex.org/x>"))
    (let* ((g (su-graph '("d" "p" "o") '("d" "p" "o2")))
           (result (su-json (ariadne::sparql-update-json g request))))
      (is (gethash "error" result) "~A was not refused" request)
      (is (null (gethash "success" result)))
      (is (search "refused" (gethash "error" result "")))
      (is (= 2 (triple-count g)) "~A changed the graph" request))))

(test update-web-server-default-graph
  "/update runs operations on the default graph, including the DEFAULT,
NAMED and ALL targets, GRAPH in a WHERE pattern and LOAD SILENT"
  (let ((g (su-graph '("d" "p" "o"))))
    (flet ((http (request)
             (su-json (ariadne::sparql-update-json g request))))
      (let ((r (http "INSERT { ?s <http://ex.org/q> ?o } WHERE { ?s ?p ?o }")))
        (is (eq t (gethash "success" r)))
        (is (= 1 (gethash "mutationCount" r))))
      (is (= 0 (gethash "mutationCount" (http "INSERT { ?s ?p 1 } WHERE { GRAPH ?g { ?s ?p ?o } }"))))
      (is (= 0 (gethash "mutationCount" (http "LOAD SILENT <http://ex.org/doc>"))))
      (is (= 0 (gethash "mutationCount" (http "DROP NAMED"))))
      (is (= 2 (triple-count g)))
      (is (= 2 (gethash "mutationCount" (http "COPY DEFAULT TO DEFAULT ; CLEAR DEFAULT"))))
      (is (= 0 (triple-count g)))
      (http "INSERT DATA { <http://ex.org/s> <http://ex.org/p> 1 }")
      (is (= 1 (gethash "mutationCount" (http "DROP ALL"))))
      (is (= 0 (triple-count g))))))

(test update-web-server-error-after-applied-operations
  "/update: when an operation fails at run time, the error says that the
operations before it were applied"
  ;; The SERVICE endpoint answers with something that is not JSON
  (su-with-http-server (port (su-http-response "application/json"
                                               (babel:string-to-octets "not json" :encoding :utf-8)))
    (let* ((g (make-graph))
           (result (su-json (ariadne::sparql-update-json
                             g (format nil "INSERT DATA { <http://ex.org/s> <http://ex.org/p> 1 } ;
                                            INSERT { ?s ?p ?o } WHERE { SERVICE <http://127.0.0.1:~D/sparql> { ?s ?p ?o } }"
                                       port)))))
      (is (search "were applied" (gethash "error" result "")))
      (is (= 1 (triple-count g))))))
