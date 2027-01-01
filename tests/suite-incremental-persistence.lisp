;;;; tests/suite-incremental-persistence.lisp
;;;; Append-only transaction log

(in-package #:ariadne/tests)
(in-suite :incremental-persistence)

(defparameter *test-log-path*
  (merge-pathnames "test-data/test-txlog.log"
                   (asdf:system-source-directory :ariadne-tests)))

(test txlog-write-and-replay
  "Write transaction log then replay into new graph"
  (let ((g (make-graph)))
    (unwind-protect
         (progn
           (start-txlog g *test-log-path*)
           (add-triple g "alice" "knows" "bob")
           (add-triple g "bob" "knows" "charlie")
           (remove-triple g "bob" "knows" "charlie")
           (stop-txlog g)
           (let ((g2 (make-graph)))
             (replay-txlog g2 *test-log-path*)
             (is (= 1 (triple-count g2)))
             (is-true (has-triple-p g2 "alice" "knows" "bob"))))
      (when (probe-file *test-log-path*)
        (delete-file *test-log-path*)))))

(test txlog-append-across-sessions
  "Log appends across start/stop cycles"
  (let ((g (make-graph)))
    (unwind-protect
         (progn
           (start-txlog g *test-log-path*)
           (add-triple g "alice" "knows" "bob")
           (stop-txlog g)
           (start-txlog g *test-log-path*)
           (add-triple g "bob" "knows" "charlie")
           (stop-txlog g)
           (let ((g2 (make-graph)))
             (replay-txlog g2 *test-log-path*)
             (is (= 2 (triple-count g2)))))
      (when (probe-file *test-log-path*)
        (delete-file *test-log-path*)))))

(test txlog-snapshot-and-log
  "Snapshot + txlog for full recovery"
  (let ((g (make-graph :name "test"))
        (snap-path (merge-pathnames "test-data/test-snap.ariadne"
                                    (asdf:system-source-directory :ariadne-tests))))
    (unwind-protect
         (progn
           (add-triple g "alice" "knows" "bob")
           (save-graph g snap-path)
           (start-txlog g *test-log-path*)
           (add-triple g "bob" "knows" "charlie")
           (stop-txlog g)
           ;; Recover: load snapshot then replay log
           (let ((g2 (load-graph snap-path)))
             (replay-txlog g2 *test-log-path*)
             (is (= 2 (triple-count g2)))))
      (when (probe-file *test-log-path*) (delete-file *test-log-path*))
      (when (probe-file snap-path) (delete-file snap-path)))))

(test replay-txlog-does-not-evaluate
  "replay-txlog reads the log without *read-eval*: #. doesn't run code"
  (let ((g (make-graph)))
    (unwind-protect
         (progn
           (with-open-file (s *test-log-path* :direction :output :if-exists :supersede)
             (write-string "(:add \"a\" \"b\" #.(+ 40 2))" s))
           (signals reader-error (replay-txlog g *test-log-path*))
           (is (= 0 (triple-count g))))
      (when (probe-file *test-log-path*) (delete-file *test-log-path*)))))

(test txlog-replays-float-infinities
  "txlog-write writes a bare float infinity as #.SB-EXT:...-INFINITY and
replay-txlog reads it back; #. with any other symbol is refused"
  #-sbcl (fiveam:skip "float infinity constants are SBCL's")
  #+sbcl
  (let ((g (make-graph))
        (inf sb-ext:double-float-positive-infinity)
        (-inf sb-ext:single-float-negative-infinity))
    (unwind-protect
         (progn
           (when (probe-file *test-log-path*) (delete-file *test-log-path*))
           (start-txlog g *test-log-path*)
           (add-triple g "a" "p" inf)
           (add-triple g "b" "p" -inf)
           (stop-txlog g)
           (let ((g2 (make-graph)))
             (replay-txlog g2 *test-log-path*)
             (is (= 2 (triple-count g2)))
             (is (eql inf (triple-object (first (get-triples g2 :subject "a")))))
             (is (eql -inf (triple-object (first (get-triples g2 :subject "b"))))))
           (with-open-file (s *test-log-path* :direction :output :if-exists :supersede)
             (write-string "(:add \"a\" \"b\" #.cl:*package*)" s))
           (let ((g3 (make-graph)))
             (signals reader-error (replay-txlog g3 *test-log-path*))
             (is (= 0 (triple-count g3)))))
      (when (probe-file *test-log-path*) (delete-file *test-log-path*)))))

(test txlog-records-import-ntriples
  "Triples that import-ntriples adds are written to the transaction log"
  (let ((g (make-graph)))
    (unwind-protect
         (progn
           (start-txlog g *test-log-path*)
           (import-ntriples g (format nil "<http://e/a> <http://e/p> <http://e/b> .~%~
                                           <http://e/a> <http://e/p> <http://e/c> .~%~
                                           <http://e/a> <http://e/p> <http://e/b> .~%"))
           (stop-txlog g)
           ;; The triple written twice is logged once
           (is (= 2 (length (uiop:read-file-lines *test-log-path*))))
           (let ((g2 (make-graph)))
             (replay-txlog g2 *test-log-path*)
             (is (= 2 (triple-count g2)))
             (is-true (has-triple-p g2 "http://e/a" "http://e/p" "http://e/b"))
             (is (= 2 (length (get-triples g2 :subject "http://e/a"))))))
      (when (probe-file *test-log-path*) (delete-file *test-log-path*)))))

(test txlog-replays-literals
  "txlog-write writes RDF literal objects so that replay-txlog adds and
removes the same EQ literals (typed, language-tagged, with a kept
lexical form, beyond the double range, INF and NaN). Before, the log
held #<rdf-literal ...>, which replay-txlog could not read"
  (let ((source (persist-literal-graph))
        (g (make-graph))
        (lang (intern-literal "chat" "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" "fr"))
        (int (intern-literal 1 "http://www.w3.org/2001/XMLSchema#integer" nil "01")))
    (unwind-protect
         (progn
           (when (probe-file *test-log-path*) (delete-file *test-log-path*))
           (start-txlog g *test-log-path*)
           (dolist (tr (reverse (get-triples source)))
             (add-triple g (triple-subject tr) (triple-predicate tr) (triple-object tr)))
           (remove-triple g "http://e/a" "http://e/lang" lang)
           (remove-triple g "http://e/a" "http://e/int" int)
           (add-triple g "http://e/a" "http://e/int2" int)
           (stop-txlog g)
           (is-false (search "#<" (uiop:read-file-string *test-log-path*)))
           (let ((g2 (make-graph)))
             (replay-txlog g2 *test-log-path*)
             (is (= (triple-count g) (triple-count g2)))
             (dolist (tr (get-triples g))
               (is-true (has-triple-p g2 (triple-subject tr) (triple-predicate tr) (triple-object tr))
                        "~S is replayed" (triple-object tr)))
             (is-false (has-triple-p g2 "http://e/a" "http://e/lang" lang))
             (is-false (has-triple-p g2 "http://e/a" "http://e/int" int))
             (is (eq int (triple-object (first (get-triples g2 :predicate "http://e/int2")))))))
      (when (probe-file *test-log-path*) (delete-file *test-log-path*)))))

(test replay-txlog-reads-literals-of-earlier-versions
  "replay-txlog reads the #<rdf-literal ...> notation (and on SBCL and ECL the
#<DOUBLE-FLOAT quiet NaN>) earlier versions of txlog-write wrote, as the
interned literals"
  (let ((int (intern-literal 1 "http://www.w3.org/2001/XMLSchema#integer" nil "01"))
        (lang (intern-literal "chat" "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" "fr")))
    (unwind-protect
         (progn
           (with-open-file (s *test-log-path* :direction :output :if-exists :supersede)
             (format s "(:ADD \"http://e/a\" \"http://e/int\" #<rdf-literal 1 (lexical \"01\")^^http://www.w3.org/2001/XMLSchema#integer>)~%~
                        (:ADD \"http://e/a\" \"http://e/lang\" #<rdf-literal \"chat\"@fr>)~%~
                        (:ADD \"http://e/a\" \"http://e/lang2\" #<rdf-literal \"chat\"@fr>)~%~
                        (:REMOVE \"http://e/a\" \"http://e/lang\" #<rdf-literal \"chat\"@fr>)~%")
             #+(or sbcl ecl)
             (format s "(:ADD \"http://e/a\" \"http://e/nan\" #<rdf-literal #<DOUBLE-FLOAT quiet NaN>^^http://www.w3.org/2001/XMLSchema#double>)~%~
                        (:ADD \"http://e/a\" \"http://e/bare\" #<DOUBLE-FLOAT quiet NaN>)~%"))
           (let ((g (make-graph)))
             (replay-txlog g *test-log-path*)
             (is (= #+(or sbcl ecl) 4 #-(or sbcl ecl) 2 (triple-count g)))
             (is-true (has-triple-p g "http://e/a" "http://e/int" int))
             (is-true (has-triple-p g "http://e/a" "http://e/lang2" lang))
             (is-false (has-triple-p g "http://e/a" "http://e/lang" lang))
             #+(or sbcl ecl)
             (let ((nan (triple-object (first (get-triples g :predicate "http://e/nan"))))
                   (bare (triple-object (first (get-triples g :predicate "http://e/bare")))))
               (is (equal "http://www.w3.org/2001/XMLSchema#double" (rdf-literal-datatype nan)))
               (is-true (ariadne::persisted-nan-p (rdf-literal-value nan)))
               (is (and (floatp bare) (ariadne::persisted-nan-p bare))))))
      (when (probe-file *test-log-path*) (delete-file *test-log-path*)))))
