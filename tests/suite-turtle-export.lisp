;;;; tests/suite-turtle-export.lisp
;;;; Proper Turtle export with prefix grouping and shorthand

(in-package #:ariadne/tests)
(in-suite :turtle-export)

;; =============================================================================
;; Basic Turtle Export
;; =============================================================================

(test export-turtle-prefixes
  "Turtle export detects common prefixes and emits @prefix declarations"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/alice" "http://example.org/knows" "http://example.org/bob")
    (let ((ttl (export-turtle g)))
      (is (search "@prefix" ttl))
      (is (search "ex:" ttl)))))

(test export-turtle-semicolons
  "Turtle export uses semicolon shorthand for same subject"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/alice" "http://example.org/name" "Alice")
    (add-triple g "http://example.org/alice" "http://example.org/age" 30)
    (let ((ttl (export-turtle g)))
      (is (search ";" ttl)))))

(test export-turtle-commas
  "Turtle export uses comma shorthand for same subject+predicate"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/alice" "http://example.org/knows" "http://example.org/bob")
    (add-triple g "http://example.org/alice" "http://example.org/knows" "http://example.org/charlie")
    (let ((ttl (export-turtle g)))
      (is (search "," ttl)))))

(test export-turtle-roundtrip
  "Export then import preserves all triples"
  (let ((g1 (make-graph))
        (g2 (make-graph)))
    (add-triple g1 "http://example.org/alice" "http://example.org/knows" "http://example.org/bob")
    (add-triple g1 "http://example.org/alice" "http://example.org/name" "Alice")
    (add-triple g1 "http://example.org/bob" "http://example.org/name" "Bob")
    (let ((ttl (export-turtle g1)))
      (import-turtle g2 ttl))
    (is (= (triple-count g1) (triple-count g2)))))

(test export-turtle-a-shorthand
  "Turtle export uses 'a' for rdf:type"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/alice"
                  "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
                  "http://example.org/Person")
    (let ((ttl (export-turtle g)))
      (is (search " a " ttl)))))

(test export-turtle-literals
  "Turtle export handles string and numeric literals"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/alice" "http://example.org/name" "Alice")
    (add-triple g "http://example.org/alice" "http://example.org/age" 30)
    (let ((ttl (export-turtle g)))
      (is (search "\"Alice\"" ttl))
      (is (search "30" ttl)))))

;; =============================================================================
;; Round trips: export-turtle output reads back into an isomorphic graph
;; =============================================================================

(defparameter *export-test-prefixes*
  "@prefix ex: <http://example.org/> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
")

(defun export-test-graph (turtle)
  "A graph holding TURTLE, with the ex:, rdf: and xsd: prefixes declared."
  (let ((g (make-graph)))
    (import-turtle g (concatenate 'string *export-test-prefixes* turtle))
    g))

(defun turtle-round-trip (g)
  "Export G with export-turtle and import the output into a fresh graph.
Returns (values graph turtle error), graph NIL when import-turtle signals
ERROR."
  (let ((ttl (export-turtle g))
        (g2 (make-graph)))
    (handler-case (progn (import-turtle g2 ttl) (values g2 ttl nil))
      (error (e) (values nil ttl e)))))

(defun turtle-round-trip-p (g)
  "True when the export-turtle output of G imports without error into a
graph isomorphic to G (RDF-GRAPHS-ISOMORPHIC-P gives T, not :too-hard)."
  (let ((g2 (turtle-round-trip g)))
    (and g2 (eq t (rdf-graphs-isomorphic-p (rdf-graph-term-triples g2)
                                           (rdf-graph-term-triples g))))))

(defun check-turtle-round-trip (g)
  "Check that the export-turtle output of G imports without error and
gives a graph isomorphic to G. Returns the Turtle text."
  (multiple-value-bind (g2 ttl err) (turtle-round-trip g)
    (is (null err) "import-turtle signals ~A on the export:~%~A" err ttl)
    (when g2
      (is (eq t (rdf-graphs-isomorphic-p (rdf-graph-term-triples g2) (rdf-graph-term-triples g)))
          "the re-imported graph is not isomorphic:~%~A" ttl))
    ttl))

(test export-turtle-blank-node-objects
  "Blank-node objects are written as blank nodes, not as \"_:...\" strings;
a blank node used once is written in place as [ ... ]"
  (let ((ttl (check-turtle-round-trip
              (export-test-graph "ex:a ex:p _:x , [ ex:q 1 ] . _:x ex:q ex:r ."))))
    (is (not (search "\"_:" ttl)))
    (is (search "[ ex:q " ttl))))

(test export-turtle-non-http-iri-objects
  "IRIs without :// (urn:, mailto:, tag:) in object position are IRIs"
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:a ex:p <urn:x:y> , <mailto:a@example.org> , <tag:example.org,2024:x> ."))))
    (is (search "<urn:x:y>" ttl))
    (is (search "<mailto:a@example.org>" ttl))
    (is (not (search "\"urn:x:y\"" ttl)))))

(test export-turtle-local-names
  "A prefixed name is written only for a local name that needs no escapes;
others (with / # % ~ or a trailing dot) are written as full IRIs"
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:s ex:p <http://example.org/a/b> , <http://example.org/a#b> , <http://example.org/x.> ,
                  <http://example.org/a%20b> , <http://example.org/a~b> , <http://example.org/1a> ,
                  <http://example.org/été> , <http://example.org/a.b> , <http://example.org/a-b_c> ,
                  <http://example.org/> ."))))
    (is (search "<http://example.org/a/b>" ttl))
    (is (search "<http://example.org/x.>" ttl))
    (is (search "<http://example.org/a%20b>" ttl))
    (is (search "<http://example.org/a~b>" ttl))
    (is (search "ex:1a" ttl))
    (is (search "ex:été" ttl))
    (is (search "ex:a.b" ttl))
    (is (search "ex:a-b_c" ttl))
    (is (search " ex:," ttl) "the empty local name")
    (is (not (search "ex:a/b" ttl)))
    (is (not (search "ex:x." ttl)))))

(test export-turtle-longest-prefix
  "The longest matching prefix is used"
  (let ((prefixes (make-hash-table :test 'equal)))
    (setf (gethash "a" prefixes) "http://example.org/"
          (gethash "b" prefixes) "http://example.org/x"
          (gethash "c" prefixes) "http://example.org/xy/")
    (is (equal "b:y" (ariadne::shorten-uri "http://example.org/xy" prefixes)))
    (is (equal "c:z" (ariadne::shorten-uri "http://example.org/xy/z" prefixes)))
    (is (equal "a:q" (ariadne::shorten-uri "http://example.org/q" prefixes)))
    ;; The longest base whose label is a PN_PREFIX and whose rest of the
    ;; IRI is a plain local name; the first label (in label order) of two
    ;; with one base
    (setf (gethash "1bad" prefixes) "http://example.org/xy/z/"
          (gethash "2x" prefixes) "http://example.org/q/"
          (gethash "q" prefixes) "http://example.org/q/"
          (gethash "p" prefixes) "http://example.org/q/")
    (is (equal "<http://example.org/xy/z/q>" (ariadne::shorten-uri "http://example.org/xy/z/q" prefixes)))
    (is (equal "p:r" (ariadne::shorten-uri "http://example.org/q/r" prefixes)))
    (is (equal "c:z" (ariadne::shorten-uri "http://example.org/xy/z" prefixes))))
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:a ex:p <http://example.org/ns/x> , <http://example.org/ns/y> , ex:b ."))))
    (is (search "@prefix ns1: <http://example.org/ns/> ." ttl))
    (is (search "ns1:x" ttl))))

(test export-turtle-string-escapes
  "Quotes, backslashes, newlines, returns, tabs and other control
characters in literals are escaped"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/a" "http://example.org/p"
                (intern-literal (format nil "q\"b\\s~Cn~Cr~Ct~Cu~Cdel" #\Newline #\Return #\Tab
                                        (code-char 1) (code-char #x7f))
                                +xsd-string+))
    (add-triple g "http://example.org/a" "http://example.org/p"
                (intern-literal (format nil "'single' ~C end" (code-char 0)) +xsd-string+))
    (let ((ttl (check-turtle-round-trip g)))
      (is (search "q\\\"b\\\\s\\nn\\rr\\tt\\u0001u\\u007Fdel" ttl))
      (is (search "\\u0000" ttl)))))

(test export-turtle-language-tags-and-datatypes
  "Language tags and custom datatypes round-trip"
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:a ex:p \"chat\"@fr , \"colour\"@en-GB , \"x\"^^ex:dt , \"y\"^^ex:dt ,
                  \"z\"^^<http://other.example/dt#t> , \"2024-01-01\"^^xsd:date ."))))
    (is (search "\"chat\"@fr" ttl))
    (is (search "\"colour\"@en-GB" ttl :test #'char-equal) "import-turtle lowercases tags")
    (is (search "\"x\"^^ex:dt" ttl))
    (is (search "\"z\"^^<http://other.example/dt#t>" ttl))))

(test export-turtle-non-canonical-literals
  "Non-canonical and ill-typed lexical forms are kept"
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:a ex:p \"01\"^^xsd:integer , \"1e3\"^^xsd:double , \"none\"^^xsd:boolean ,
                  \"1\"^^xsd:boolean , \"1.50\"^^xsd:decimal , \"1.5\"^^xsd:double , \"+7\"^^xsd:integer ,
                  \"1/2\"^^xsd:decimal , \"INF\"^^xsd:double , 1.0 , 2 , -3.5e-2 , true , false ."))))
    (is (search " 01" ttl))
    (is (search "1e3" ttl))
    (is (search "\"none\"^^" ttl))
    (is (search "\"1.5\"^^" ttl) "a double without exponent stays quoted")))

(test export-turtle-bare-lisp-values
  "Bare T, NIL, integers, floats and ratios added with add-triple are
written as literals with valid lexical forms and the datatypes SPARQL
DATATYPE gives them"
  (let ((g (make-graph))
        (entries (list (cons "t" t) (cons "nil" nil) (cons "int" 30) (cons "double" 1.5d0)
                      (cons "bigdouble" 1d40) (cons "single" 2.5f0) (cons "bigsingle" 1f20)
                      (cons "quarter" 1/4) (cons "third" -1/3) (cons "negsingle" -0.125f0))))
    (loop for (name . v) in entries
          do (add-triple g "http://example.org/a" (concatenate 'string "http://example.org/" name) v))
    (multiple-value-bind (g2 ttl err) (turtle-round-trip g)
      (is (null err) "import-turtle signals ~A on~%~A" err ttl)
      (is (not (search "d0" ttl)))
      (is (not (search "1/4" ttl)))
      (flet ((obj (name)
               (let ((tr (first (get-triples g2 :predicate (concatenate 'string "http://example.org/" name)))))
                 (and tr (rdf-term-key (triple-object tr))))))
        (when g2
          (is (equal (list :literal "true" +xsd-boolean+ nil) (obj "t")))
          (is (equal (list :literal "false" +xsd-boolean+ nil) (obj "nil")))
          (is (equal (list :literal "30" +xsd-integer+ nil) (obj "int")))
          (is (equal (list :literal "1.5" +xsd-double+ nil) (obj "double")))
          (is (equal (list :literal "1.0e40" +xsd-double+ nil) (obj "bigdouble")))
          (is (equal (list :literal "2.5" +xsd-decimal+ nil) (obj "single")))
          (is (equal (list :literal "100000000000000000000.0" +xsd-decimal+ nil) (obj "bigsingle")))
          (is (equal (list :literal "0.25" +xsd-decimal+ nil) (obj "quarter")))
          (is (equal (list :literal "-0.33333333333333333333" +xsd-decimal+ nil) (obj "third")))
          (is (equal (list :literal "-0.125" +xsd-decimal+ nil) (obj "negsingle")))
          (let ((d (first (get-triples g2 :predicate "http://example.org/double"))))
            (is (= 1.5 (rdf-literal-value (triple-object d))))))))))

(test export-turtle-nested-and-empty-blank-nodes
  "Nested blank nodes are written in place; an empty one as []"
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:a ex:p [ ex:q [ ex:r [ ex:s 1 ; ex:t 2 ] ] ; ex:u ex:v ] , [] ."))))
    (is (search "[]" ttl))
    (is (not (search "_:" ttl)))))

(defun count-substrings (needle haystack)
  "Number of occurrences of NEEDLE in HAYSTACK."
  (loop with start = 0
        for pos = (search needle haystack :start2 start)
        while pos
        count t
        do (setf start (1+ pos))))

(test export-turtle-shared-blank-node
  "A blank node that is the object of two triples gets a label"
  (let ((ttl (check-turtle-round-trip
              (export-test-graph "ex:a ex:p _:x . ex:b ex:p _:x . _:x ex:q 1 ."))))
    (is (= 3 (count-substrings "_:x" ttl)))))

(test export-turtle-blank-node-cycles
  "Blank nodes on a cycle, each the object of one triple, are written as
labelled subjects, so no triple is lost"
  (check-turtle-round-trip (export-test-graph "_:x ex:p _:y . _:y ex:p _:x ."))
  (check-turtle-round-trip (export-test-graph "_:z ex:p _:z ."))
  (check-turtle-round-trip
   (export-test-graph "_:x ex:p _:y . _:y ex:p _:x ; ex:q [ ex:r 1 ] . ex:a ex:p _:w . _:w ex:p _:w ."))
  (is (turtle-round-trip-p (export-test-graph "_:x ex:p _:y . _:y ex:p _:x ."))))

(test export-turtle-importer-labels-avoided
  "A blank node written with a label keeps it, also a label of the form
_:anonN or _:listN that import-turtle generates for [ ] and ( ): the
importer's generated labels skip the labels the document writes, so the
output still reads back into an isomorphic graph"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/a" "http://example.org/p" "_:anon1")
    (add-triple g "http://example.org/b" "http://example.org/p" "_:anon1")
    (add-triple g "_:anon1" "http://example.org/q" (intern-literal 1 +xsd-integer+))
    (add-triple g "http://example.org/c" "http://example.org/p" "_:zz")
    (add-triple g "_:zz" "http://example.org/q" (intern-literal 2 +xsd-integer+))
    (add-triple g "http://example.org/c" "http://example.org/l" "_:l1")
    (add-triple g "_:l1" "http://www.w3.org/1999/02/22-rdf-syntax-ns#first" "_:list9")
    (add-triple g "_:l1" "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest"
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil")
    (add-triple g "http://example.org/d" "http://example.org/p" "_:list9")
    (let ((ttl (check-turtle-round-trip g)))
      (is (search "_:anon1" ttl))
      (is (search "_:list9" ttl))
      (is (not (search "_:b1" ttl))))))

(test export-turtle-invalid-blank-node-labels
  "Blank nodes whose labels are not valid BLANK_NODE_LABELs get fresh
labels that collide with no other label"
  (let ((g (make-graph)))
    (add-triple g "_:a b" "http://example.org/p" (intern-literal 1 +xsd-integer+))
    (add-triple g "_:" "http://example.org/p" (intern-literal 2 +xsd-integer+))
    (add-triple g "_:b1" "http://example.org/p" (intern-literal 3 +xsd-integer+))
    (add-triple g "_:x." "http://example.org/p" (intern-literal 4 +xsd-integer+))
    (let ((ttl (check-turtle-round-trip g)))
      (is (search "_:b1 " ttl))
      (is (search "_:b2 " ttl))
      (is (not (search "_:a b" ttl))))))

(test export-turtle-collections
  "A well-formed collection is written as ( ... ); an empty one is rdf:nil;
a malformed one (two rdf:first, or an extra property) as blank nodes"
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:a ex:p ( 1 \"two\" ex:three [ ex:q 1 ] ( 2 3 ) () ) , () ."))))
    (is (search "( 1 " ttl))
    (is (search "( 2 3 )" ttl))
    (is (not (search "rdf:first" ttl))))
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:a ex:p _:l . _:l rdf:first 1 , 2 ; rdf:rest rdf:nil ."))))
    (is (not (search "(" ttl))))
  (let ((ttl (check-turtle-round-trip
              (export-test-graph
               "ex:a ex:p _:l . _:l rdf:first 1 ; rdf:rest _:m ; ex:q 2 . _:m rdf:first 3 ; rdf:rest rdf:nil ."))))
    (is (search "( 3 )" ttl) "the well-formed tail is still a collection"))
  ;; A list whose tail is also used elsewhere
  (check-turtle-round-trip
   (export-test-graph
    "ex:a ex:p _:l . _:l rdf:first 1 ; rdf:rest _:m . _:m rdf:first 2 ; rdf:rest rdf:nil . ex:b ex:p _:m ."))
  ;; A list in subject position and a list with no rdf:nil at the end
  (check-turtle-round-trip (export-test-graph "( 1 2 ) ex:p ex:o ."))
  (check-turtle-round-trip
   (export-test-graph "ex:a ex:p _:l . _:l rdf:first 1 ; rdf:rest ex:notnil .")))

(test export-turtle-grouping-and-order
  "Objects of one subject are grouped with ; and , and the output does not
depend on the order the triples were added in"
  (let ((triples '(("http://example.org/b" "http://example.org/p" "http://example.org/x")
                   ("http://example.org/a" "http://example.org/q" "http://example.org/y")
                   ("http://example.org/a" "http://example.org/p" "http://example.org/z")
                   ("http://example.org/a" "http://example.org/p" "http://example.org/w")
                   ("http://example.org/a" "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
                    "http://example.org/T")))
        (g1 (make-graph))
        (g2 (make-graph)))
    (dolist (tr triples) (apply #'add-triple g1 tr))
    (dolist (tr (reverse triples)) (apply #'add-triple g2 tr))
    (let ((ttl (export-turtle g1)))
      (is (string= ttl (export-turtle g2)))
      (is (search "ex:a a ex:T ;" ttl))
      (is (search "ex:p ex:w, ex:z ;" ttl))
      (is (< (search "ex:a " ttl) (search "ex:b " ttl)))
      (check-turtle-round-trip g1))))

(test export-turtle-iri-escapes
  "Characters IRIREF does not allow are written as \\u escapes in subject
and predicate IRIs; in object position such a string is a string literal"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/a b" "http://example.org/<p>" "http://example.org/<c>")
    (let ((ttl (export-turtle g)))
      (is (search "<http://example.org/a\\u0020b>" ttl))
      (is (search "<http://example.org/\\u003Cp\\u003E>" ttl))
      (is (search "\"http://example.org/<c>\"" ttl)))
    (is (search "<http://example.org/a\\u0020b>" (export-ntriples g)))
    (is (search "<http://example.org/\\u003Cc\\u003E>" (export-ntriples g)))))

(test export-turtle-object-strings-iriref-forbidden
  "A bare object string with a scheme but a character IRIREF does not
allow, or another control character, is written as a string literal that
reads back, not as an escaped IRI import-turtle rejects"
  (let ((g (make-graph))
        (strings (list "C:\\temp" "ID:<1>" "k:a|b" "note:\"x\"" "q:a^b" "q:a`b" "q:{a}"
                       (format nil "c:a~Cb" (code-char #x85))
                       (format nil "c:a~Cb" (code-char 1)))))
    (loop for s in strings
          for i from 1
          do (add-triple g "http://example.org/a" (format nil "http://example.org/p~D" i) s))
    (add-triple g "http://example.org/a" "http://example.org/u" "urn:x:y")
    (multiple-value-bind (g2 ttl err) (turtle-round-trip g)
      (is (null err) "import-turtle signals ~A on the export:~%~A" err ttl)
      (is (search "<urn:x:y>" ttl))
      (is (notany (lambda (iri-start) (search iri-start ttl)) '("<C:" "<ID:" "<k:" "<note:" "<q:" "<c:"))
          "no string is written as an IRI:~%~A" ttl)
      (when g2
        (loop for s in strings
              for i from 1
              for o = (triple-object (first (get-triples g2 :predicate (format nil "http://example.org/p~D" i))))
              do (is (and (rdf-literal-p o) (equal +xsd-string+ (rdf-literal-datatype o))
                          (equal s (literal-lexical-form o)))
                     "~S read back as ~S" s o))
        (is (equal "urn:x:y" (triple-object (first (get-triples g2 :predicate "http://example.org/u")))))))))

(test export-turtle-named-graph-round-trip
  "export-turtle output imported with :graph-name puts every triple,
also those of inlined [ ] and ( ), into the named graph"
  (let* ((g (export-test-graph "ex:r ex:result [ ex:path ( ex:p ex:q ) ; ex:v 1 ] ,
    [ ex:inner [ ex:w 2 ] ] ."))
         (ttl (export-turtle g))
         (g2 (make-graph)))
    (is (search "[" ttl))
    (is (search "( ex:p ex:q )" ttl))
    (import-turtle g2 ttl :graph-name "http://example.org/g")
    (is (= 10 (triple-count g2)))
    (is (= 10 (length (get-quads g2 :graph "http://example.org/g"))))
    (is (eq t (rdf-graphs-isomorphic-p (rdf-graph-term-triples g2) (rdf-graph-term-triples g))))))

;; =============================================================================
;; N-Triples and N-Quads terms
;; =============================================================================

(test export-ntriples-blank-nodes-and-numbers
  "N-Triples export writes blank-node objects as _:label, bare floats and
ratios with valid lexical forms, and reads back into an isomorphic graph"
  (let ((g (export-test-graph "ex:a ex:p [ ex:q 1 ] , ( 1 2 ) , <urn:x:y> , \"a\\tb\"@en .")))
    (let ((nt (export-ntriples g))
          (g2 (make-graph)))
      (is (not (search "<_:" nt)))
      (import-ntriples g2 nt)
      (is (eq t (rdf-graphs-isomorphic-p (rdf-graph-term-triples g2) (rdf-graph-term-triples g))))))
  (let ((g (make-graph)))
    (add-triple g "http://example.org/a" "http://example.org/d" 1.5d0)
    (add-triple g "http://example.org/a" "http://example.org/r" 1/4)
    (add-triple g "http://example.org/a" "http://example.org/s" 1f20)
    (add-triple g "_:a b" "http://example.org/p" "_:b1")
    (let ((nt (export-ntriples g)))
      (is (search "\"1.5\"^^<http://www.w3.org/2001/XMLSchema#double>" nt))
      (is (search "\"0.25\"^^<http://www.w3.org/2001/XMLSchema#decimal>" nt))
      (is (search "\"100000000000000000000.0\"^^<http://www.w3.org/2001/XMLSchema#decimal>" nt))
      (is (search "_:b2 <http://example.org/p> _:b1 ." nt)))))

(test export-nquads-blank-nodes
  "N-Quads export writes blank-node subjects, objects and graph names as
_:label"
  (let ((g (make-graph)))
    (add-quad g "_:s" "http://example.org/p" "_:o" "http://example.org/g1")
    (add-quad g "http://example.org/s" "http://example.org/p" 1.5d0 "_:g2")
    (add-triple g "_:t" "http://example.org/p" "_:o")
    (let ((nq (export-nquads g)))
      (is (not (search "<_:" nq)))
      (is (search "_:s <http://example.org/p> _:o <http://example.org/g1> ." nq))
      (is (search "\"1.5\"^^<http://www.w3.org/2001/XMLSchema#double> _:g2 ." nq))
      (is (search "_:t <http://example.org/p> _:o ." nq)))))

(test export-many-blank-nodes-in-linear-time
  "Labelling the blank nodes of an export takes time about linear in
their number: 60 000 blank nodes on a cycle (none written in place) are
exported in well under the 5 s bound by each exporter (a pairwise
duplicate check took 15 to 19 s per exporter). Writing IRIs as prefixed
names does not compare each IRI with every prefix: 20 000 prefixes took
about 18 s before"
  (let ((g (make-graph))
        (n 60000))
    (dotimes (i n)
      (add-triple g (format nil "_:c~D" i) "http://example.org/p"
                  (format nil "_:c~D" (mod (1+ i) n))))
    (dolist (export (list #'export-ntriples #'export-nquads #'export-turtle))
      (let* ((start (get-internal-real-time))
             (out (funcall export g))
             (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
        (is (< seconds 5) "~A took ~,2F s for ~D blank nodes" export seconds n)
        (is (search "_:c59999 " out) "~A keeps the labels" export))))
  ;; One detected prefix per namespace: 20 000 of them
  (let ((g (make-graph))
        (n 20000))
    (dotimes (i n)
      (add-triple g (format nil "http://example.org/d~D/s" i) (format nil "http://example.org/d~D/p" i)
                  "http://example.org/o"))
    (let* ((start (get-internal-real-time))
           (out (export-turtle g))
           (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
      (is (< seconds 5) "export-turtle took ~,2F s for ~D prefixes" seconds n)
      (is (search (format nil "ns~D:s ns~:*~D:p" n) out))))
  (let ((labels (ariadne::make-export-bnode-labels '("_:b" "_:a b" "_:b" "_:a b"))))
    (is (= 2 (hash-table-count labels)) "repeated nodes get one label")
    (is (equal "_:b" (gethash "_:b" labels)))
    (is (equal "_:b1" (gethash "_:a b" labels)))))
