;;;; tests/suite-w3c-turtle.lisp
;;;; W3C Turtle conformance tests

(in-package #:ariadne/tests)
(in-suite :w3c-turtle)

(defun w3c-test-dir ()
  (merge-pathnames "test-data/w3c-turtle/TurtleTests/"
                   (asdf:system-source-directory :ariadne-tests)))

(defun w3c-manifest-action-files (&rest types)
  "Action files (pathnames) of the manifest entries of the rdft: TYPES."
  (let ((mg (w3c-turtle-manifest-graph))
        (dir (w3c-test-dir)))
    (loop for type in types
          nconc (mapcar (lambda (e) (merge-pathnames (getf e :action) dir))
                        (w3c-turtle-manifest-tests mg type)))))

(defun w3c-positive-tests ()
  "Return list of TTL files that should parse successfully: the actions of
the rdft:TestTurtleEval and rdft:TestTurtlePositiveSyntax entries of the
manifest."
  (when (probe-file (w3c-test-dir))
    (w3c-manifest-action-files "TestTurtleEval" "TestTurtlePositiveSyntax")))

(defun w3c-negative-tests ()
  "Return list of TTL files that should fail to parse: the actions of the
rdft:TestTurtleNegativeSyntax and rdft:TestTurtleNegativeEval entries of
the manifest (the syntax-bad and eval-bad files)."
  (when (probe-file (w3c-test-dir))
    (w3c-manifest-action-files "TestTurtleNegativeSyntax" "TestTurtleNegativeEval")))

(test w3c-positive-parse
  "All W3C positive Turtle tests should parse without error"
  (let ((files (w3c-positive-tests))
        (passed 0)
        (failed nil))
    (is (= 209 (length files)))
    (dolist (file files)
      (handler-case
          (let ((g (make-graph)))
            (import-turtle g (uiop:read-file-string file))
            (incf passed))
        (error (e)
          (push (cons (file-namestring file) (princ-to-string e)) failed))))
    (format t "~%W3C Positive: ~A/~A passed~%" passed (length files))
    (when failed
      (format t "Failed files:~%")
      (dolist (f (subseq failed 0 (min 20 (length failed))))
        (format t "  ~A: ~A~%" (car f) (subseq (cdr f) 0 (min 80 (length (cdr f)))))))
    (is (= 0 (length failed)))))

(test w3c-negative-parse
  "All W3C negative Turtle tests should signal an error"
  (let ((files (w3c-negative-tests))
        (correctly-rejected 0)
        (incorrectly-accepted nil))
    (is (= 82 (length files)))
    (dolist (file files)
      (handler-case
          (let ((g (make-graph)))
            (import-turtle g (uiop:read-file-string file))
            (push (file-namestring file) incorrectly-accepted))
        (error ()
          (incf correctly-rejected))))
    (format t "~%W3C Negative: ~A/~A correctly rejected~%"
            correctly-rejected (length files))
    (when incorrectly-accepted
      (format t "Incorrectly accepted:~%")
      (dolist (f incorrectly-accepted)
        (format t "  ~A~%" f)))
    (is (= 0 (length incorrectly-accepted)))))

;;; ==========================================================================
;;; Evaluation tests: compare the parsed graph with the expected N-Triples
;;; ==========================================================================

(defparameter *w3c-turtle-base* "http://www.w3.org/2013/TurtleTests/"
  "Home of the W3C Turtle test suite. Each file is parsed with its
retrieval IRI, this prefix plus the file name, as base IRI (README of
the suite, RELATIVE IRI RESOLUTION).")

(defparameter *w3c-turtle-eval-known-failures*
  '()
  "Names (mf:name) of W3C Turtle evaluation tests known to fail, with the
reason in a comment next to each entry.")

(defun w3c-turtle-manifest-graph ()
  "The test suite manifest, parsed with Ariadne's Turtle importer."
  (let ((g (make-graph)))
    (import-turtle g (uiop:read-file-string (merge-pathnames "manifest.ttl" (w3c-test-dir)))
                   :base-uri (concatenate 'string *w3c-turtle-base* "manifest.ttl"))
    g))

(defun w3c-turtle-manifest-tests (mg type-local-name)
  "Entries of the manifest graph MG of type rdft:TYPE-LOCAL-NAME, as
plists (:name :action :result), actions and results as file names."
  (let ((rdf-type "http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
        (type (concatenate 'string "http://www.w3.org/ns/rdftest#" type-local-name))
        (mf "http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#"))
    (flet ((obj (s local)
             (let ((tr (find-if (lambda (tr)
                                  (and (equal (triple-subject tr) s)
                                       (equal (triple-predicate tr)
                                              (concatenate 'string mf local))))
                                (get-triples mg))))
               (and tr (triple-object tr))))
           (file-name (iri)
             (and (stringp iri)
                  (let ((n (length *w3c-turtle-base*)))
                    (if (and (> (length iri) n) (string= *w3c-turtle-base* iri :end2 n))
                        (subseq iri n)
                        iri)))))
      (sort (loop for tr in (get-triples mg)
                  when (and (equal (triple-predicate tr) rdf-type)
                            (equal (triple-object tr) type))
                    collect (let ((s (triple-subject tr)))
                              (list :name (literal-lexical-form (obj s "name"))
                                    :action (file-name (obj s "action"))
                                    :result (file-name (obj s "result")))))
            #'string< :key (lambda (e) (getf e :name))))))

(defun rdf-term-key (x)
  "The RDF term of the stored value X, as a list compared with EQUAL:
(:iri string), (:bnode label), or (:literal lexical-form datatype
language). Strings are IRIs, or blank nodes when they start with _:;
bare T and NIL (the Turtle keywords true and false) are xsd:boolean
literals; an rdf-literal keeps the lexical form it was written with
(LITERAL-LEXICAL-FORM)."
  (cond ((rdf-literal-p x)
         (list :literal (literal-lexical-form x) (rdf-literal-datatype x)
               (rdf-literal-language x)))
        ((eq x t) (list :literal "true" +xsd-boolean+ nil))
        ((null x) (list :literal "false" +xsd-boolean+ nil))
        ((and (stringp x) (> (length x) 1) (string= "_:" x :end2 2)) (list :bnode x))
        ((stringp x) (list :iri x))
        ((integerp x) (list :literal (literal-lexical-form x) +xsd-integer+ nil))
        (t (list :invalid (prin1-to-string x)))))

(defun rdf-graph-term-triples (g)
  "Triples of G as lists of three RDF-TERM-KEYs, without duplicates."
  (remove-duplicates
   (mapcar (lambda (tr) (mapcar #'rdf-term-key (list (triple-subject tr)
                                                     (triple-predicate tr)
                                                     (triple-object tr))))
           (get-triples g))
   :test #'equal))

(defun rdf-graphs-isomorphic-p (actual expected)
  "True when the term triple lists ACTUAL and EXPECTED (RDF-GRAPH-TERM-TRIPLES)
are the same graph up to a one-to-one renaming of blank nodes. Terms
other than blank nodes must be EQUAL. Returns :too-hard when the search
gives up."
  (let ((budget 1000000))
    (labels ((bnode-p (term) (eq (first term) :bnode))
             (ground-p (tr) (notany #'bnode-p tr))
             (term-match (a e map)
               ;; MAP: alist actual blank node label -> expected label
               (cond ((and (bnode-p a) (bnode-p e))
                      (let ((m (assoc (second a) map :test #'string=))
                            (r (rassoc (second e) map :test #'string=)))
                        (cond ((and m (string= (cdr m) (second e))) (values t map))
                              ((or m r) (values nil map))
                              (t (values t (acons (second a) (second e) map))))))
                     ((or (bnode-p a) (bnode-p e)) (values nil map))
                     (t (values (equal a e) map))))
             (triple-match (a e map)
               (let ((ok t))
                 (loop for x in a for y in e while ok
                       do (multiple-value-setq (ok map) (term-match x y map)))
                 (values ok map)))
             (rec (as es map)
               (when (minusp (decf budget))
                 (return-from rdf-graphs-isomorphic-p :too-hard))
               (if (null as)
                   (null es)
                   (loop for e in es
                         thereis (multiple-value-bind (ok new) (triple-match (first as) e map)
                                   (and ok (rec (rest as) (remove e es :count 1 :test #'eq)
                                                new)))))))
      (and (= (length actual) (length expected))
           (let ((ga (remove-if-not #'ground-p actual))
                 (ge (remove-if-not #'ground-p expected)))
             (and (= (length ga) (length ge))
                  (null (set-difference ga ge :test #'equal))))
           (rec (remove-if #'ground-p actual) (remove-if #'ground-p expected) nil)))))

(defun run-w3c-turtle-eval-test (entry)
  "Run the evaluation test ENTRY (W3C-TURTLE-MANIFEST-TESTS). Returns
(values passed-p detail)."
  (handler-case
      (let ((ga (make-graph))
            (ge (make-graph))
            (dir (w3c-test-dir)))
        (import-turtle ga (uiop:read-file-string (merge-pathnames (getf entry :action) dir))
                       :base-uri (concatenate 'string *w3c-turtle-base* (getf entry :action)))
        (import-ntriples-file ge (merge-pathnames (getf entry :result) dir))
        (let* ((actual (rdf-graph-term-triples ga))
               (expected (rdf-graph-term-triples ge))
               (iso (rdf-graphs-isomorphic-p actual expected)))
          (if (eq iso t)
              (values t nil)
              (values nil
                      (format nil "~:[no isomorphism~;search gave up~]; ~A actual, ~A expected triples~
~@[~%      missing: ~{~S~^~%               ~}~]~@[~%      extra:   ~{~S~^~%               ~}~]"
                              (eq iso :too-hard) (length actual) (length expected)
                              (let ((m (set-difference expected actual :test #'equal)))
                                (subseq m 0 (min 5 (length m))))
                              (let ((x (set-difference actual expected :test #'equal)))
                                (subseq x 0 (min 5 (length x)))))))))
    (error (e) (values nil (format nil "error: ~A" e)))))

(test w3c-turtle-evaluation
  "Every W3C Turtle evaluation test (rdft:TestTurtleEval) parses into a
graph isomorphic to its expected N-Triples, except the known failures
in *w3c-turtle-eval-known-failures*"
  (let* ((entries (w3c-turtle-manifest-tests (w3c-turtle-manifest-graph) "TestTurtleEval"))
         (passed 0)
         (failed nil))
    (is (= 132 (length entries)))
    (dolist (entry entries)
      (multiple-value-bind (ok detail) (run-w3c-turtle-eval-test entry)
        (if ok
            (incf passed)
            (push (cons (getf entry :name) detail) failed))
        (if (member (getf entry :name) *w3c-turtle-eval-known-failures* :test #'string=)
            (is-false ok "~A passes now: remove it from the known failures" (getf entry :name))
            (is-true ok "~A: ~A" (getf entry :name) detail))))
    (format t "~%W3C Turtle evaluation: ~A/~A passed~%" passed (length entries))
    (dolist (f (reverse failed))
      (format t "  ~A: ~A~%" (car f) (cdr f)))))

;;; ==========================================================================
;;; Export round trip: every evaluation and positive syntax test file,
;;; exported and imported again, gives an isomorphic graph
;;; ==========================================================================

(defparameter *w3c-turtle-export-round-trip-exceptions*
  '()
  "Files (manifest actions) of the W3C Turtle suite that are known not to
survive an export round trip, with the reason in a comment next to each.")

(defun w3c-export-round-trip (file exporter importer)
  "Import the W3C Turtle test FILE with its retrieval IRI as base, export
it with EXPORTER, import the output with IMPORTER into a fresh graph and
compare. Returns (values passed-p detail)."
  (handler-case
      (let ((g (make-graph))
            (g2 (make-graph)))
        (import-turtle g (uiop:read-file-string (merge-pathnames file (w3c-test-dir)))
                       :base-uri (concatenate 'string *w3c-turtle-base* file))
        (let ((out (funcall exporter g)))
          (handler-case (funcall importer g2 out)
            (error (e) (return-from w3c-export-round-trip
                         (values nil (format nil "re-import error: ~A" e)))))
          (let ((iso (rdf-graphs-isomorphic-p (rdf-graph-term-triples g2)
                                              (rdf-graph-term-triples g))))
            (if (eq iso t)
                (values t nil)
                (values nil (format nil "~:[not isomorphic~;search gave up~]; ~A vs ~A triples"
                                    (eq iso :too-hard) (triple-count g2) (triple-count g)))))))
    (error (e) (values nil (format nil "error: ~A" e)))))

(test w3c-turtle-export-round-trip
  "Every rdft:TestTurtleEval action and rdft:TestTurtlePositiveSyntax file,
exported with export-turtle (export-ntriples) and imported again with
import-turtle (import-ntriples), gives a graph isomorphic to the
original"
  (let* ((mg (w3c-turtle-manifest-graph))
         (files (sort (remove-duplicates
                       (mapcar (lambda (e) (getf e :action))
                               (append (w3c-turtle-manifest-tests mg "TestTurtleEval")
                                       (w3c-turtle-manifest-tests mg "TestTurtlePositiveSyntax")))
                       :test #'equal)
                      #'string<)))
    (is (< 200 (length files)))
    (loop for (name exporter importer) in (list (list "export-turtle" #'export-turtle #'import-turtle)
                                                (list "export-ntriples" #'export-ntriples #'import-ntriples))
          do (let ((passed 0) (failed nil))
               (dolist (file files)
                 (multiple-value-bind (ok detail) (w3c-export-round-trip file exporter importer)
                   (if ok (incf passed) (push (cons file detail) failed))
                   (if (member file *w3c-turtle-export-round-trip-exceptions* :test #'string=)
                       (is-false ok "~A ~A round-trips now: remove it from the exceptions" name file)
                       (is-true ok "~A ~A: ~A" name file detail))))
               (format t "~%W3C Turtle export round trip (~A): ~A/~A~%" name passed (length files))
               (loop for (file . detail) in (reverse failed)
                     repeat 10
                     do (format t "  ~A: ~A~%" file detail))))))

;;; ==========================================================================
;;; Per-category negative tests for targeted development
;;; ==========================================================================

(defun negative-files-matching (substring)
  "Return negative test files whose name contains SUBSTRING."
  (remove-if-not (lambda (p) (search substring (file-namestring p)))
                 (w3c-negative-tests)))

(defun check-all-rejected (files)
  "Return list of files that were incorrectly accepted."
  (let (accepted)
    (dolist (file files accepted)
      (handler-case
          (let ((g (make-graph)))
            (import-turtle g (uiop:read-file-string file))
            (push (file-namestring file) accepted))
        (error () nil)))))

(test w3c-neg-uri
  "Reject invalid URIs"
  (let ((bad (check-all-rejected (negative-files-matching "bad-uri"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-struct
  "Reject structural errors"
  (let ((bad (check-all-rejected (negative-files-matching "bad-struct"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-string
  "Reject bad string literals"
  (let ((bad (check-all-rejected (negative-files-matching "bad-string"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-escape
  "Reject bad escape sequences"
  (let ((bad (check-all-rejected (negative-files-matching "bad-esc"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-prefix
  "Reject bad prefix declarations and undefined prefixes"
  (let ((bad (check-all-rejected (negative-files-matching "bad-prefix"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-number
  "Reject malformed numeric literals"
  (let ((bad (check-all-rejected
              (append (negative-files-matching "bad-num")
                      (negative-files-matching "bad-number")))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-keyword
  "Reject invalid keywords"
  (let ((bad (check-all-rejected (negative-files-matching "bad-kw"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-n3-extras
  "Reject N3 syntax not valid in Turtle"
  (let ((bad (check-all-rejected (negative-files-matching "bad-n3"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-base
  "Reject malformed @base declarations"
  (let ((bad (check-all-rejected (negative-files-matching "bad-base"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-lang
  "Reject bad language tags"
  (let ((bad (check-all-rejected (negative-files-matching "bad-lang"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-pname
  "Reject bad prefixed names"
  (let ((bad (check-all-rejected (negative-files-matching "bad-pname"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-ns-dot
  "Reject dots in namespace prefixes"
  (let ((bad (check-all-rejected
              (append (negative-files-matching "bad-ns-dot")
                      (negative-files-matching "bad-missing-ns")))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-ln
  "Reject bad local names"
  (let ((bad (check-all-rejected
              (append (negative-files-matching "bad-ln")
                      (negative-files-matching "bad-blank-label")))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-literal-langtag-datatype
  "Reject literal with both language tag and datatype"
  (let ((bad (check-all-rejected (negative-files-matching "LITERAL2"))))
    (is (null bad) "Accepted: ~A" bad)))

(test w3c-neg-eval
  "Reject evaluation errors (undefined prefixes at eval time)"
  (let ((bad (check-all-rejected (negative-files-matching "eval-bad"))))
    (is (null bad) "Accepted: ~A" bad)))
