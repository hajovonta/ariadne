;;;; tests/suite-thread-safety.lisp
;;;; Thread safety: concurrent reads and writes

(in-package #:ariadne/tests)
(in-suite :thread-safety)

;; =============================================================================
;; Concurrent Reads
;; =============================================================================

(test concurrent-reads
  "Multiple threads can read the graph concurrently"
  (let ((g (make-graph)))
    (dotimes (i 1000)
      (add-triple g (format nil "node-~A" i) "type" "node"))
    (let ((results (make-array 4 :initial-element nil)))
      (let ((threads
              (loop for idx below 4
                    collect (let ((i idx))
                              (bt:make-thread
                               (lambda ()
                                 (setf (aref results i)
                                       (length (get-triples g :predicate "type")))))))))
        (mapc #'bt:join-thread threads))
      (is (every (lambda (r) (= 1000 r)) (coerce results 'list))))))

;; =============================================================================
;; Concurrent Writes
;; =============================================================================

(test concurrent-writes
  "Multiple threads can write to the graph"
  (let ((g (make-graph)))
    (let ((threads
            (loop for idx below 4
                  collect (let ((i idx))
                            (bt:make-thread
                             (lambda ()
                               (dotimes (j 250)
                                 (add-triple g
                                             (format nil "t~A-node-~A" i j)
                                             "type" "node"))))))))
      (mapc #'bt:join-thread threads))
    ;; All 1000 triples should be present
    (is (= 1000 (triple-count g)))))

;; =============================================================================
;; Read-Write Concurrent
;; =============================================================================

(test concurrent-read-write
  "Reads and writes can happen concurrently without crashing"
  (let ((g (make-graph))
        (read-count 0))
    ;; Pre-populate
    (dotimes (i 100)
      (add-triple g (format nil "init-~A" i) "type" "node"))
    (let ((writer (bt:make-thread
                   (lambda ()
                     (dotimes (i 500)
                       (add-triple g (format nil "new-~A" i) "type" "node")))))
          (reader (bt:make-thread
                   (lambda ()
                     (dotimes (i 500)
                       (let ((r (get-triples g :predicate "type")))
                         (setf read-count (length r))))))))
      (bt:join-thread writer)
      (bt:join-thread reader))
    ;; Writer should have added all triples
    (is (= 600 (triple-count g)))
    ;; Reader should have gotten some results
    (is (> read-count 0))))

;; =============================================================================
;; Import concurrent with writes
;; =============================================================================

(test import-ntriples-concurrent-with-add-triple
  "import-ntriples adds its triples under the graph lock, so add-triple
calls of another thread on the same graph do not corrupt the indexes"
  (dotimes (trial 3)
    (let* ((g (make-graph))
           (n 10000)
           (doc (with-output-to-string (s)
                  (dotimes (i n)
                    (format s "<http://e/s~D> <http://e/p> <http://e/o~D> .~%" i i))))
           (writer-error nil)
           (writer (bt:make-thread
                    (lambda ()
                      (handler-case
                          (dotimes (i n)
                            (add-triple g (format nil "http://e/t~D" i) "http://e/p" "http://e/x"))
                        (error (e) (setf writer-error e)))))))
      (is (eql n (import-ntriples g doc)))
      (bt:join-thread writer)
      (is (null writer-error) "add-triple failed: ~A" writer-error)
      (is (= (* 2 n) (triple-count g)))
      (is (= (* 2 n) (hash-table-count (ariadne::graph-spo g))))
      (is (= (* 2 n) (length (get-triples g :predicate "http://e/p")))))))

(test clear-graph-takes-graph-lock
  "clear-graph empties the indexes with the graph lock held, so it waits
for an add-triple or remove-triple another thread is running"
  (let* ((g (make-graph))
         (lock (ariadne::graph-lock g))
         (locked (bt:make-semaphore))
         (release (bt:make-semaphore))
         (done nil))
    (add-triple g "http://e/a" "http://e/p" "http://e/b")
    (let* ((holder (bt:make-thread (lambda ()
                                     (bt:with-lock-held (lock)
                                       (bt:signal-semaphore locked)
                                       (bt:wait-on-semaphore release)))))
           (clearer (progn (bt:wait-on-semaphore locked)
                           (bt:make-thread (lambda () (clear-graph g) (setf done t))))))
      (sleep 0.3)
      (is (not done) "clear-graph ran while another thread held the graph lock")
      (is (= 1 (triple-count g)))
      (bt:signal-semaphore release)
      (bt:join-thread holder)
      (bt:join-thread clearer)
      (is (eq t done))
      (is (= 0 (triple-count g)))))
  ;; SPARQL CLEAR calls clear-graph with the lock already held, and so
  ;; does an event callback
  (let ((g (make-graph)))
    (add-triple g "http://e/a" "http://e/p" "http://e/b")
    (sparql-update g "CLEAR DEFAULT")
    (is (= 0 (triple-count g))))
  (let ((g (make-graph)))
    (on-graph-event g "clear" :event :add
                    :callback (lambda (evt) (declare (ignore evt)) (clear-graph g)))
    (add-triple g "http://e/a" "http://e/p" "http://e/b")
    (is (= 0 (triple-count g)))))

(test graph-lock-held-p-in-callbacks
  "graph-lock-held-p is true in a callback that add-triple runs with the
graph lock held, and false outside it and for another graph"
  (let ((g (make-graph))
        (other (make-graph))
        (seen nil))
    (is-false (ariadne::graph-lock-held-p g))
    (on-graph-event g "probe" :event :add
                    :callback (lambda (evt)
                                (declare (ignore evt))
                                (push (list (ariadne::graph-lock-held-p g)
                                            (ariadne::graph-lock-held-p other))
                                      seen)))
    (on-match g :probe :pattern '(?s ?p ?o)
              :callback (lambda (tr)
                          (declare (ignore tr))
                          (push (list (ariadne::graph-lock-held-p g)
                                      (ariadne::graph-lock-held-p other))
                                seen)))
    (add-triple g "http://e/a" "http://e/p" "http://e/b")
    (is (equal '((t nil) (t nil)) seen))
    (is-false (ariadne::graph-lock-held-p g))
    ;; A trigger callback can clear the graph it runs for
    (let ((h (make-graph)))
      (on-match h :clear :pattern '(?s ?p ?o)
                :callback (lambda (tr) (declare (ignore tr)) (clear-graph h)))
      (add-quad h "http://e/a" "http://e/p" "http://e/b" "http://e/g")
      (is (= 0 (triple-count h)))
      (is (null (named-graphs h))))))
