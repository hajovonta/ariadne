;;;; tests/suite-sparql-parser.lisp
;;;; Parse SPARQL query strings into Ariadne DSL expressions

(in-package #:ariadne/tests)
(in-suite :sparql-parser)

;; =============================================================================
;; Basic SELECT
;; =============================================================================

(test sparql-parse-simple-select
  "Parse a simple SELECT query"
  (let ((g (make-graph)))
    (add-triple g "alice" "knows" "bob")
    (let ((results (sparql-via-algebra g "SELECT ?who WHERE { <alice> <knows> ?who }")))
      (is (= 1 (length results))))))

(test sparql-parse-two-variables
  "Parse SELECT with two variables"
  (let ((g (make-graph)))
    (add-triple g "alice" "age" 30)
    (add-triple g "bob" "age" 25)
    (let ((results (sparql-via-algebra g "SELECT ?person ?age WHERE { ?person <age> ?age }")))
      (is (= 2 (length results))))))

(test sparql-parse-join
  "Parse SELECT with join"
  (let ((g (make-graph)))
    (add-triple g "alice" "knows" "bob")
    (add-triple g "bob" "knows" "charlie")
    (let ((results (sparql-via-algebra g "SELECT ?fof WHERE { <alice> <knows> ?f . ?f <knows> ?fof }")))
      (is (= 1 (length results)))
      (is (equal "charlie" (caar results))))))

;; =============================================================================
;; PREFIX
;; =============================================================================

(test sparql-parse-prefix
  "Parse query with PREFIX declaration"
  (let ((g (make-graph)))
    (add-triple g "http://example.org/alice" "http://example.org/knows" "http://example.org/bob")
    (let ((results (sparql-via-algebra g "PREFIX ex: <http://example.org/>
                              SELECT ?who WHERE { ex:alice ex:knows ?who }")))
      (is (= 1 (length results))))))

;; =============================================================================
;; FILTER
;; =============================================================================

(test sparql-parse-filter
  "Parse SELECT with FILTER"
  (let ((g (make-graph)))
    (add-triple g "alice" "age" 30)
    (add-triple g "bob" "age" 25)
    (let ((results (sparql-via-algebra g "SELECT ?person WHERE { ?person <age> ?age FILTER(?age > 28) }")))
      (is (= 1 (length results))))))

;; =============================================================================
;; ASK
;; =============================================================================

(test sparql-parse-ask
  "Parse ASK query"
  (let ((g (make-graph)))
    (add-triple g "alice" "knows" "bob")
    (is-true (sparql-via-algebra g "ASK { <alice> <knows> <bob> }"))
    (is-false (sparql-via-algebra g "ASK { <alice> <knows> <charlie> }"))))

;; =============================================================================
;; DISTINCT / LIMIT / ORDER BY
;; =============================================================================

(test sparql-parse-distinct
  "Parse SELECT DISTINCT"
  (let ((g (make-graph)))
    (add-triple g "alice" "type" "person")
    (add-triple g "bob" "type" "person")
    (add-triple g "acme" "type" "company")
    (let ((results (sparql-via-algebra g "SELECT DISTINCT ?type WHERE { ?x <type> ?type }")))
      (is (= 2 (length results))))))

(test sparql-parse-limit
  "Parse SELECT with LIMIT"
  (let ((g (make-graph)))
    (add-triple g "alice" "knows" "bob")
    (add-triple g "alice" "knows" "charlie")
    (add-triple g "alice" "knows" "dave")
    (let ((results (sparql-via-algebra g "SELECT ?who WHERE { <alice> <knows> ?who } LIMIT 2")))
      (is (= 2 (length results))))))

;; =============================================================================
;; String literal escapes (ECHAR [159], UCHAR [26])
;; Lisp string escaping doubles every backslash: the Lisp text "\"a\\\\b\""
;; is the SPARQL text "a\\b", whose value is a\b.
;; =============================================================================

(defun sparql-literal-via-bind (literal-text)
  "Evaluate the SPARQL literal LITERAL-TEXT via BIND; return the literal."
  (first (first (sparql-via-algebra
                 (make-graph)
                 (format nil "SELECT ?x WHERE { BIND(~A AS ?x) }" literal-text)))))

(test sparql-string-escaped-backslash
  "\\\\ in a string literal is one backslash"
  (let ((v (sparql-literal-via-bind "\"a\\\\b\"")))
    (is (equal "a\\b" (rdf-literal-value v)))
    (is (= 3 (length (rdf-literal-value v))))))

(test sparql-string-escaped-quotes
  "\\\" and \\' in a string literal are quote characters; an escaped quote does not end the literal"
  (is (equal "say \"hi\"" (rdf-literal-value (sparql-literal-via-bind "\"say \\\"hi\\\"\""))))
  (is (equal "it's" (rdf-literal-value (sparql-literal-via-bind "\"it\\'s\""))))
  (let ((v (sparql-literal-via-bind "\"a\\\"b\"@en")))
    (is (equal "a\"b" (rdf-literal-value v)))
    (is (equal "en" (rdf-literal-language v)))))

(test sparql-string-escaped-control-chars
  "\\t \\n \\r \\b \\f in a string literal are control characters"
  (is (equal (format nil "a~Cb~Cc~Cd~Ce~Cf" #\Tab #\Newline #\Return #\Backspace #\Page)
             (rdf-literal-value (sparql-literal-via-bind "\"a\\tb\\nc\\rd\\be\\ff\"")))))

(test sparql-string-unicode-escapes
  "\\uXXXX and \\UXXXXXXXX in a string literal are code points"
  (is (equal (coerce (list #\A (code-char #xE9) (code-char #x1F600)) 'string)
             (rdf-literal-value (sparql-literal-via-bind "\"\\u0041\\u00E9\\U0001F600\"")))))

(test sparql-string-escapes-in-typed-literal
  "Escapes are decoded in typed literals too"
  (is (equal "a\\b"
             (rdf-literal-value
              (sparql-literal-via-bind "\"a\\\\b\"^^<http://www.w3.org/2001/XMLSchema#string>")))))

(test sparql-string-invalid-escape-rejected
  "A backslash followed by anything but an ECHAR/UCHAR letter is a syntax error"
  (dolist (c '(#\s #\d #\w #\x #\a #\.))
    (signals error (sparql-literal-via-bind (format nil "\"\\~C\"" c)))))

(test sparql-string-escaped-backslash-in-regex
  "The SPARQL text \"^\\\\s*[(]\" gives the regex ^\\s*[(] (whitespace class)"
  (let ((g (make-graph)))
    (add-triple g "f" "text" (intern-literal "  (defun f () 1)" +xsd-string+))
    (add-triple g "g" "text" (intern-literal "x(defun g () 2)" +xsd-string+))
    (is (equal '(("f"))
               (sparql-via-algebra
                g "SELECT ?s WHERE { ?s <text> ?t . FILTER(REGEX(STR(?t), \"^\\\\s*[(]\")) }")))))

(test sparql-string-escaped-backslash-matches-stored-literal
  "A literal with an escaped backslash matches the stored value in a triple pattern and in FILTER"
  (let ((g (make-graph)))
    (add-triple g "f" "path" (intern-literal "C:\\dir" +xsd-string+))
    (is (equal '(("f"))
               (sparql-via-algebra g "SELECT ?s WHERE { ?s <path> \"C:\\\\dir\" }")))
    (is (equal '(("f"))
               (sparql-via-algebra
                g "SELECT ?s WHERE { ?s <path> ?v . FILTER(?v = \"C:\\\\dir\") }")))))

;; =============================================================================
;; String literal quoting forms: '...', "...", '''...''', """..."""
;; =============================================================================

(test sparql-string-single-quoted
  "'...' is a string literal, with escapes, language tags and datatypes"
  (let ((v (sparql-literal-via-bind "'a\\\\b'")))
    (is (equal "a\\b" (rdf-literal-value v)))
    (is (equal +xsd-string+ (rdf-literal-datatype v))))
  (is (equal "it's" (rdf-literal-value (sparql-literal-via-bind "'it\\'s'"))))
  (is (equal "a\"b" (rdf-literal-value (sparql-literal-via-bind "'a\"b'"))))
  (is (equal "fr" (rdf-literal-language (sparql-literal-via-bind "'chat'@fr"))))
  (is (eql 7 (rdf-literal-value
              (sparql-literal-via-bind "'7'^^<http://www.w3.org/2001/XMLSchema#integer>"))))
  (is (equal "" (rdf-literal-value (sparql-literal-via-bind "''")))))

(test sparql-string-triple-quoted
  "\"\"\"...\"\"\" and '''...''' are string literals that may contain quotes and newlines"
  (is (equal "hello" (rdf-literal-value (sparql-literal-via-bind "\"\"\"hello\"\"\""))))
  (is (equal "a\\b" (rdf-literal-value (sparql-literal-via-bind "\"\"\"a\\\\b\"\"\""))))
  (is (equal "say \"hi\" and \"\"ok\"\" now"
             (rdf-literal-value
              (sparql-literal-via-bind "\"\"\"say \"hi\" and \"\"ok\"\" now\"\"\""))))
  (is (equal "it's ''fine'' ok"
             (rdf-literal-value (sparql-literal-via-bind "'''it's ''fine'' ok'''"))))
  (is (equal (format nil "line1~%line2")
             (rdf-literal-value (sparql-literal-via-bind (format nil "'''line1~%line2'''")))))
  (is (equal "en" (rdf-literal-language (sparql-literal-via-bind "\"\"\"hi\"\"\"@en"))))
  (is (eql 7 (rdf-literal-value
              (sparql-literal-via-bind "\"\"\"7\"\"\"^^<http://www.w3.org/2001/XMLSchema#integer>")))))

(test sparql-string-quoting-forms-match-stored-literal
  "Every quoting form matches the same stored literal in a triple pattern and in FILTER"
  (let ((g (make-graph)))
    (add-triple g "s" "p" (intern-literal "it's" +xsd-string+))
    (dolist (lit '("\"it's\"" "'it\\'s'" "\"\"\"it's\"\"\"" "'''it's'''"))
      (is (equal '(("s")) (sparql-via-algebra g (format nil "SELECT ?s WHERE { ?s <p> ~A }" lit)))
          "triple pattern with ~A" lit)
      (is (equal '(("s")) (sparql-via-algebra g (format nil "SELECT ?s WHERE { ?s <p> ?o FILTER(?o = ~A) }" lit)))
          "FILTER with ~A" lit))))
