;;;; tests/suite-memory-usage.lisp
;;;; Tests for memory usage reporting

(in-package #:ariadne/tests)

(in-suite :memory-usage)

(test memory-usage-empty-graph
  "Memory usage on empty graph returns expected keys"
  (let* ((g (make-graph :name "empty"))
         (report (graph-memory-usage g)))
    (is (listp report))
    (is (numberp (getf report :index-bytes)))
    (is (numberp (getf report :triple-count)))
    (is (= 0 (getf report :triple-count)))))

(test memory-usage-with-data
  "Memory usage grows with triples"
  (let ((g (make-graph :name "mem-test")))
    (let ((before (getf (graph-memory-usage g) :index-bytes)))
      (dotimes (i 100)
        (add-triple g
                    (format nil "http://ex.org/s~A" i)
                    "http://ex.org/p"
                    (format nil "http://ex.org/o~A" i)))
      (let ((after (getf (graph-memory-usage g) :index-bytes)))
        (is (= 100 (getf (graph-memory-usage g) :triple-count)))
        (is (> after before))))))

(test memory-usage-intern-table
  "Memory usage reports intern table size"
  (let* ((g (make-graph :name "intern-test"))
         (report (graph-memory-usage g)))
    (is (numberp (getf report :intern-count)))))

(defun count-intern-entries (prefix)
  "Entries of the string and literal intern tables whose string starts
with PREFIX."
  (flet ((prefixed-p (s)
           (and (stringp s) (>= (length s) (length prefix))
                (string= prefix s :end2 (length prefix)))))
    (let ((n 0))
      (maphash (lambda (k v) (declare (ignore v)) (when (prefixed-p k) (incf n)))
               ariadne::*intern-table*)
      (maphash (lambda (k v) (declare (ignore v)) (when (prefixed-p (first k)) (incf n)))
               ariadne::*literal-intern*)
      n)))

(test memory-usage-intern-tables-release-dead-graphs
  "Strings and literals of graphs that are garbage are dropped from the
intern tables (2026-12-28-intern-tables)"
  #-sbcl (fiveam:skip "needs a full GC; uses sb-ext:gc")
  #+sbcl
  (let ((prefix "urn:intern-release-test:"))
    (dotimes (i 2000)
      (let ((g (make-graph)))
        (add-triple g (format nil "~As~D" prefix i) "urn:p"
                    (intern-literal (format nil "~Av~D" prefix i) +xsd-string+))))
    (sb-ext:gc :full t)
    ;; 4000 entries were made; a few may stay reachable from the stack
    (is (< (count-intern-entries prefix) 100))))

(test memory-usage-intern-tables-keep-live-graphs
  "Strings and literals of a live graph stay interned and EQ"
  #-sbcl (fiveam:skip "needs a full GC; uses sb-ext:gc")
  #+sbcl
  (let* ((prefix "urn:intern-keep-test:")
         (g (make-graph)))
    (dotimes (i 100)
      (add-triple g (format nil "~As~D" prefix i) "urn:p"
                  (intern-literal (format nil "~Av~D" prefix i) +xsd-string+)))
    (sb-ext:gc :full t)
    (is (= 200 (count-intern-entries prefix)))
    (is (eq (intern-literal (format nil "~Av7" prefix) +xsd-string+)
            (triple-object (first (get-triples g :subject (format nil "~As7" prefix))))))))
