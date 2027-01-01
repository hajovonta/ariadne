;;;; tests/suite-shacl-w3c.lisp
;;;; W3C SHACL conformance harness. run-shacl-w3c-test decides partial
;;;; compliance (sh:conforms) and full compliance (validation report); the
;;;; fiveam tests below check partial compliance only.

(in-package #:ariadne/tests)

(in-suite :shacl-w3c)

(defvar *shacl-test-base*
  (merge-pathnames "test-data/shacl/data-shapes/data-shapes-test-suite/tests/core/"
                   (asdf:system-source-directory :ariadne)))

(defun load-shacl-test-file (path)
  "Load a SHACL test Turtle file into a graph."
  (let ((g (make-graph :name (namestring path)))
        (content (with-open-file (s path :direction :input :external-format :utf-8)
                   (let ((buf (make-string (file-length s))))
                     (read-sequence buf s)
                     buf))))
    (import-turtle g content :bnode-counter-start 50000)
    g))

(defun extract-expected-conforms (g)
  "Extract the expected sh:conforms value from a test graph.
Returns T, NIL, or :failure for sht:Failure tests."
  ;; Check for sht:Failure
  (dolist (tr (get-triples g :predicate "http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#result"))
    (when (equal (triple-object tr) "http://www.w3.org/ns/shacl-test#Failure")
      (return-from extract-expected-conforms :failure)))
  (let ((tr (first (get-triples g :predicate "http://www.w3.org/ns/shacl#conforms"))))
    (when tr
      (let ((val (ariadne::lit-val (triple-object tr))))
        (cond
          ((eq val t) t)
          ((null val) nil)
          ((equal val "true") t)
          ((equal val "false") nil)
          ((and (stringp val) (search "true" val)) t)
          (t nil))))))

(defun load-shacl-w3c-test-graph (path)
  "The graph of the W3C SHACL test PATH, with the files it names as
sht:dataGraph and sht:shapesGraph loaded into the same graph."
  (let* ((g (load-shacl-test-file path))
         ;; Check for separate data/shapes graphs
         (data-refs (mapcar #'triple-object
                            (get-triples g :predicate "http://www.w3.org/ns/shacl-test#dataGraph")))
         (shapes-refs (mapcar #'triple-object
                              (get-triples g :predicate "http://www.w3.org/ns/shacl-test#shapesGraph"))))
    ;; Load referenced files into the same graph
    (dolist (ref (append data-refs shapes-refs))
      (when (and (stringp ref) (> (length ref) 0) (not (string= ref "")))
        (let ((ref-path (merge-pathnames ref (directory-namestring path))))
          (when (probe-file ref-path)
            (let ((content (with-open-file (s ref-path :direction :input :external-format :utf-8)
                             (let ((buf (make-string (file-length s))))
                               (read-sequence buf s) buf))))
              (handler-case (import-turtle g content :bnode-counter-start 10000)
                (error () nil)))))))
    g))

(defun run-shacl-w3c-test (path)
  "Run a single W3C SHACL test. Returns (values pass-p expected actual
full-p reason). PASS-P is partial compliance (sh:conforms as expected).
FULL-P is full compliance: the validation report, built with
shacl-report-graph from the same shacl-validate call, matches the expected
mf:result report (see tests/shacl-report-compare.lisp); for sht:Failure
tests it equals PASS-P. REASON is a short text when FULL-P is NIL."
  (handler-case
      (let* ((g (load-shacl-w3c-test-graph path)))
        (let* ((expected (extract-expected-conforms g))
               (report (if (eq expected :failure)
                           ;; sht:Failure — test passes if validation signals error
                           (handler-case
                               (progn (shacl-validate g) nil)
                             (error () (list :conforms :failure)))
                           (shacl-validate g)))
               (actual (if (eq expected :failure)
                           (if report :failure t)
                           (getf report :conforms)))
               (pass-p (cond
                         ((eq expected :failure) (eq actual :failure))
                         (t (eq (not (not expected)) (not (not actual)))))))
          (multiple-value-bind (full-p reason)
              (if (eq expected :failure)
                  (values pass-p (unless pass-p "validation did not signal an error"))
                  (handler-case
                      (let ((expected-node (expected-shacl-report-node g)))
                        (if expected-node
                            (let ((rg (shacl-report-graph g report)))
                              (compare-shacl-reports rg (shacl-report-root rg) g expected-node))
                            (values nil "no mf:result report in the test")))
                    (error (e) (values nil (format nil "report comparison error: ~A" e)))))
            (values pass-p expected actual full-p reason))))
    (error (e)
      (values nil :error :error nil (format nil "error: ~A" e)))))

(defun run-shacl-w3c-suite (subdir)
  "Run all W3C SHACL tests in a subdirectory. Returns (pass fail skip) counts."
  (let ((dir (merge-pathnames subdir *shacl-test-base*))
        (pass 0) (fail 0) (errors 0))
    (dolist (file (directory (merge-pathnames "*.ttl" dir)))
      (let ((name (pathname-name file)))
        (unless (or (string= "manifest" name)
                    (and (> (length name) 5) (string= "-data" (subseq name (- (length name) 5))))
                    (and (> (length name) 7) (string= "-shapes" (subseq name (- (length name) 7)))))
          (multiple-value-bind (ok expected actual) (run-shacl-w3c-test file)
            (if (eq expected :error)
                (incf errors)
                (if ok (incf pass) (incf fail)))))))
    (values pass fail errors)))

;;; Run each category

(test shacl-w3c-targets
  "W3C SHACL core/targets tests"
  (multiple-value-bind (pass fail errors) (run-shacl-w3c-suite "targets/")
    (format t "~%  targets: ~A pass, ~A fail, ~A errors~%" pass fail errors)
    (is (> pass 0))
    (is (= 0 fail))))

(test shacl-w3c-property
  "W3C SHACL core/property tests (partial compliance)"
  (multiple-value-bind (pass fail errors) (run-shacl-w3c-suite "property/")
    (format t "~%  property: ~A pass, ~A fail, ~A errors~%" pass fail errors)
    (is (> pass 0))))

(test shacl-w3c-node
  "W3C SHACL core/node tests (partial compliance)"
  (multiple-value-bind (pass fail errors) (run-shacl-w3c-suite "node/")
    (format t "~%  node: ~A pass, ~A fail, ~A errors~%" pass fail errors)
    (is (> pass 0))))

(test shacl-w3c-misc
  "W3C SHACL core/misc tests"
  (multiple-value-bind (pass fail errors) (run-shacl-w3c-suite "misc/")
    (format t "~%  misc: ~A pass, ~A fail, ~A errors~%" pass fail errors)
    (is (> pass 0))))

;;; Full compliance

(defparameter *shacl-w3c-full-known-failures*
  '()
  "W3C SHACL tests (relative to tests/, without .ttl) that pass partially
but are known not to pass fully, with the reason.")

(defun shacl-w3c-test-files (subdirs)
  "Test files of the W3C SHACL suite in SUBDIRS (relative to tests/), as
(name . pathname), skipping manifests and -data / -shapes files, the
same files the runners use."
  (loop for subdir in subdirs
        nconc (loop for file in (sort (directory (merge-pathnames
                                                  (concatenate 'string "../" subdir "*.ttl")
                                                  *shacl-test-base*))
                                      #'string< :key #'namestring)
                    for name = (pathname-name file)
                    unless (or (string= "manifest" name)
                               (and (> (length name) 5)
                                    (string= "-data" (subseq name (- (length name) 5))))
                               (and (> (length name) 7)
                                    (string= "-shapes" (subseq name (- (length name) 7)))))
                      collect (cons (concatenate 'string subdir name) file))))

(test shacl-w3c-full-compliance
  "Every W3C SHACL Core and SHACL-SPARQL test passes fully (validation
report), except the known failures listed in *shacl-w3c-full-known-failures*"
  (let ((files (shacl-w3c-test-files
                '("core/targets/" "core/node/" "core/property/" "core/misc/" "core/complex/"
                  "core/path/" "core/validation-reports/"
                  "sparql/component/" "sparql/node/" "sparql/property/" "sparql/pre-binding/"))))
    (is (= 121 (length files)))
    (dolist (f files)
      (multiple-value-bind (ok expected actual full-p reason) (run-shacl-w3c-test (cdr f))
        (declare (ignore expected actual))
        (is-true ok "~A: not even partial compliance" (car f))
        (if (member (car f) *shacl-w3c-full-known-failures* :test #'string=)
            (is-false full-p "~A passes fully now: remove it from the known failures" (car f))
            (is-true full-p "~A: ~A" (car f) reason))))))

;;; Validation reports survive an export-turtle round trip

(test shacl-w3c-report-export-round-trip
  "For every W3C SHACL Core and SHACL-SPARQL test (except sht:Failure
tests, which have no report), the validation report graph exported with
export-turtle imports again into an isomorphic graph: nested blank
nodes, complex sh:resultPath paths with lists, typed and
language-tagged literals and the boolean sh:conforms"
  (let ((files (shacl-w3c-test-files
                '("core/targets/" "core/node/" "core/property/" "core/misc/" "core/complex/"
                  "core/path/" "core/validation-reports/"
                  "sparql/component/" "sparql/node/" "sparql/property/" "sparql/pre-binding/")))
        (passed 0) (tried 0) (failed nil))
    (dolist (f files)
      (let ((g (load-shacl-w3c-test-graph (cdr f))))
        (unless (eq :failure (extract-expected-conforms g))
          (incf tried)
          (multiple-value-bind (ok detail)
              (handler-case
                  (let* ((rg (shacl-report-graph g (shacl-validate g)))
                         (ttl (export-turtle rg))
                         (g2 (make-graph)))
                    (import-turtle g2 ttl)
                    (let ((iso (rdf-graphs-isomorphic-p (rdf-graph-term-triples g2)
                                                        (rdf-graph-term-triples rg))))
                      (if (eq iso t)
                          (values t nil)
                          (values nil (format nil "~:[not isomorphic~;search gave up~]:~%~A"
                                              (eq iso :too-hard) ttl)))))
                (error (e) (values nil (format nil "error: ~A" e))))
            (if ok (incf passed) (push (car f) failed))
            (is-true ok "~A: ~A" (car f) detail)))))
    (is (< 100 tried))
    (format t "~%SHACL report export round trip: ~A/~A~%" passed tried)
    (dolist (name (reverse failed))
      (format t "  ~A~%" name))))
