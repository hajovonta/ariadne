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
