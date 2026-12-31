;;;; run-shacl-sparql.lisp: W3C SHACL-SPARQL conformance tests
;;;;
;;;; sbcl --load ~/quicklisp/setup.lisp --eval '(push (truename ".") asdf:*central-registry*)' --load run-shacl-sparql.lisp --run-all
;;;;
;;;; Runs the tests in data-shapes-test-suite/tests/sparql/ with
;;;; run-shacl-w3c-test (tests/suite-shacl-w3c.lisp). The suite defines two
;;;; levels of compliance (index.html, "Validate RDF data"):
;;;; - partial: validation gives the sh:conforms value of the expected
;;;;   report;
;;;; - full: the validation report, built with shacl-report-graph, is
;;;;   isomorphic to the expected mf:result report after keeping only
;;;;   rdf:type sh:ValidationReport / sh:ValidationResult, sh:conforms,
;;;;   sh:result, sh:focusNode, sh:resultPath (with its blank-node
;;;;   structure), sh:resultSeverity, sh:sourceConstraint,
;;;;   sh:sourceConstraintComponent, sh:sourceShape, sh:value, and the
;;;;   sh:resultMessage triples whose object also occurs as a
;;;;   sh:resultMessage in the expected report. How the comparison works is
;;;;   described in tests/shacl-report-compare.lisp.
;;;; An sht:Failure test passes (both levels) when validation signals an
;;;; error. Per category the runner prints the partial counts, the full
;;;; count and a FULL-FAIL line with the difference for each test that
;;;; passes partially but not fully; the TOTAL line sums all categories.

(require :asdf)
(asdf:load-system :ariadne-tests)
(in-package :ariadne/tests)

(let ((total 0) (total-pass 0) (total-full 0))
  (dolist (subdir '("component/" "node/" "property/" "pre-binding/"))
    (let ((dir (merge-pathnames (concatenate 'string "../sparql/" subdir)
                                *shacl-test-base*)))
      (when (probe-file dir)
        (format t "~%=== sparql/~A ===~%" subdir)
        (let ((pass 0) (fail 0) (err 0) (full 0) (n 0) (full-fails nil))
          (dolist (file (sort (directory (merge-pathnames "*.ttl" dir)) #'string< :key #'namestring))
            (let ((name (pathname-name file)))
              (unless (or (string= "manifest" name)
                          (and (> (length name) 5) (string= "-data" (subseq name (- (length name) 5))))
                          (and (> (length name) 7) (string= "-shapes" (subseq name (- (length name) 7)))))
                (incf n)
                (multiple-value-bind (ok expected actual full-p reason) (run-shacl-w3c-test file)
                  (when full-p (incf full))
                  (cond
                    ((eq expected :error) (incf err) (format t "  ERROR ~A: ~A~%" name reason))
                    (ok (incf pass)
                     (unless full-p (push (cons name reason) full-fails)))
                    (t (incf fail) (format t "  FAIL  ~A (expected ~A got ~A)~%" name expected actual)))))))
          (format t "  ~A pass, ~A fail, ~A errors (partial: sh:conforms)~%" pass fail err)
          (format t "  ~A/~A full (validation report)~%" full n)
          (dolist (ff (nreverse full-fails))
            (format t "  FULL-FAIL ~A: ~A~%" (car ff) (cdr ff)))
          (incf total n) (incf total-pass pass) (incf total-full full)))))
  (format t "~%=== TOTAL SHACL-SPARQL: partial ~A/~A, full ~A/~A ===~%"
          total-pass total total-full total))
