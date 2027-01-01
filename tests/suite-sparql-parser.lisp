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

;; =============================================================================
;; Syntax errors: unclosed brackets, truncated queries, trailing tokens
;; =============================================================================

(defparameter *sparql-malformed-queries*
  '("ASK { FILTER ("
    "ASK { FILTER (?x"
    "SELECT ?x WHERE {"
    "SELECT ?x WHERE { ?x ?p ?o"
    "SELECT * { ?s ?p ?o } }"
    "SELECT * { ?s ?p ?o } GROUP BY"
    "SELECT * { ?s ?p ?o } ORDER BY"
    "ASK { ?s ?p ( 1 2 }"
    "SELECT (COUNT(?s AS ?c) {}"
    "ASK { ?s ?p [ }"
    "ASK { FILTER () }"
    "ASK { FILTER (?x = ) }"
    "ASK { FILTER (STR(?x ?y)) }"
    "ASK { FILTER (?x IN (1 2)) }"
    "ASK { BIND (1 ?x) }"
    "ASK { BIND (1 AS 2) }"
    "ASK { OPTIONAL { ?s ?p ?o }"
    "ASK { FILTER EXISTS { ?s ?p ?o }"
    "ASK { } junk"
    "ASK { } LIMIT"
    "SELECT * { } LIMIT x"
    "SELECT * { } HAVING"
    "SELECT ?s { ?s ?p ?o } GROUP BY LIMIT 1"
    "SELECT * { } LIMIT 1 LIMIT 2"
    "SELECT ?s { ?s ?p ?o } LIMIT 1 GROUP BY ?s"
    "SELECT * { } VALUES ?x { 1 } }"
    "SELECT * { VALUES ?x { (1) } }"
    "SELECT WHERE { }"
    "SELECT * { SELECT ?s { ?s ?p ?o } ?s ?p ?o }"
    "SELECT ((1) AS ?x ?y) { }"
    "SELECT (GROUP_CONCAT(?o ; ?s) AS ?c) { ?s ?p ?o }"
    "SELECT * { ?s ?p ?o } ORDER BY ?s LIMIT 1 }"
    "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o } }"
    "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o } junk"
    "CONSTRUCT WHERE { ?s ?p ?o } junk"
    "DESCRIBE <s> LIMIT 1 junk"
    "DESCRIBE <s> WHERE { } }"
    "SELECT * { SERVICE <http://example.org/> { ?s ?p ?o }")
  "Queries with syntax errors that earlier versions accepted.")

(test sparql-malformed-queries-signal-errors
  "A bracket that is not closed, a query that ends inside a pattern or an
expression, tokens after the end of the query and a GROUP BY / ORDER BY /
HAVING without a condition are syntax errors. Earlier versions accepted
these queries: ASK { FILTER ( was true, SELECT ?x WHERE { gave a row,
and a trailing } or a dangling GROUP BY was ignored"
  (let ((g (make-graph)))
    (add-triple g "s" "p" "o")
    (dolist (q *sparql-malformed-queries*)
      (is (eq :error (handler-case (progn (ariadne::parse-sparql q) :parsed)
                       (error () :error)))
          "parse-sparql accepted ~S" q)
      (is (eq :error (handler-case (progn (sparql g q) :ran)
                       (error () :error)))
          "sparql accepted ~S" q))))

(test sparql-malformed-updates-signal-errors
  "The same holds for the WHERE clause of an Update request and for an
unclosed bracket anywhere in it"
  (dolist (u '("INSERT { ?s ?p ?o } WHERE { ?s ?p ?o"
               "DELETE { ?s ?p ?o } WHERE { ?s ?p ?o FILTER (?o }"
               "DELETE { ?s ?p ?o } WHERE { ?s ?p ?o } }"
               "INSERT { ?s ?p ?o } WHERE { ?s ?p ?o } GROUP BY"
               "INSERT DATA { <a> <b> ( <c> }"))
    (is (eq :error (handler-case (progn (parse-sparql-update u) :parsed)
                     (error () :error)))
        "parse-sparql-update accepted ~S" u)))

(test sparql-solution-modifiers-of-ask-and-construct
  "LIMIT, OFFSET, ORDER BY and VALUES after the WHERE clause of ASK and
CONSTRUCT are evaluated, and a FILTER in the WHERE clause of CONSTRUCT
applies. Earlier versions ignored them"
  (let ((g (make-graph)))
    (add-triple g "s" "p" "o1")
    (add-triple g "s" "q" "o2")
    (is (eq t (sparql g "ASK { ?s ?p ?o } LIMIT 1")))
    (is (null (sparql g "ASK { ?s ?p ?o } VALUES ?s { <nobody> }")))
    (is (null (sparql g "ASK { ?s ?p ?o } OFFSET 2")))
    (is (= 1 (length (sparql g "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o } LIMIT 1"))))
    (is (equal '(("s" "q" "o2"))
               (sparql g "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o } ORDER BY ?p OFFSET 1")))
    (is (= 1 (length (sparql g "CONSTRUCT WHERE { ?s ?p ?o } LIMIT 1"))))
    (is (equal '(("s" "p" "o1"))
               (sparql g "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o FILTER (?p = <p>) }")))))

(test sparql-well-formed-modifiers-still-parse
  "Well-formed solution modifiers, VALUES, subqueries and GROUP_CONCAT
separators parse as before"
  (let ((g (make-graph)))
    (add-triple g "s" "p" "o1")
    (add-triple g "s" "p" "o2")
    (is (equal '(("s" 2))
               (sparql g "SELECT ?s (COUNT(*) AS ?c) { ?s ?p ?o } GROUP BY ?s HAVING (COUNT(*) > 1) ORDER BY ?s LIMIT 1 OFFSET 0")))
    (is (equal '((1) (2)) (sparql g "SELECT * { } VALUES ?x { 1 2 }")))
    (is (equal '((1 nil)) (sparql g "SELECT ?x ?y { VALUES (?x ?y) { (1 UNDEF) } }")))
    (is (= 2 (length (sparql g "SELECT * { SELECT ?o { ?s ?p ?o } }"))))
    (is (= 1 (length (sparql g "SELECT ?o { ?s ?p ?o } OFFSET 1 LIMIT 01"))))
    (is (equal '(("s")) (sparql g "SELECT ?s { ?s ?p ?o } GROUP BY ?s")))
    (let ((c (caar (sparql g "SELECT (GROUP_CONCAT(?o ; SEPARATOR = \"|\") AS ?c) { ?s ?p ?o }"))))
      (is (member (ariadne::lit-val c) '("o1|o2" "o2|o1") :test #'equal)))
    (is (eq t (sparql g "ASK WHERE { FILTER (NOW() != 1) }")))
    (is (= 2 (length (sparql g "DESCRIBE <s> ?x WHERE { <s> <p> ?x } LIMIT 1"))))))

;; =============================================================================
;; Variable names are case-sensitive (SPARQL 1.1, 19.8)
;; =============================================================================

(test sparql-variable-case-distinct
  "?x and ?X in one query are two variables. The spelling in upper case
keeps the upcased symbol ?X, the other spelling gets a symbol written as
in the query (|?x|). Before, they were one variable"
  (let ((g (make-graph)))
    (add-triple g "s" "p" "a")
    (add-triple g "s" "q" "b")
    (is (equal '(("a" "b")) (sparql g "SELECT ?x ?X WHERE { <s> <p> ?x . <s> <q> ?X }")))
    (is (equal '(("a" "b")) (sparql g "SELECT ?ab ?Ab WHERE { <s> <p> ?ab . <s> <q> $Ab }")))
    (is (equal '((1 2)) (sparql g "SELECT ?x ?X { BIND (1 AS ?x) BIND (2 AS ?X) }")))
    (is (equal '(("a")) (sparql g "SELECT ?x { { SELECT ?X { <s> <q> ?X } } <s> <p> ?x FILTER (?x != ?X) }")))
    (let ((mu (first (ariadne::sparql-solutions g "SELECT ?x ?X WHERE { <s> <p> ?x . <s> <q> ?X }"))))
      (is (equal "b" (cdr (assoc 'ariadne::?X mu))))
      (is (equal "a" (cdr (assoc 'ariadne::|?x| mu)))))))

(test sparql-variable-case-compatible-keys
  "A query that spells each variable name one way binds the upcased
symbol, the one the Lisp reader makes of '?x, and ?x and $x are one
variable"
  (let ((g (make-graph)))
    (add-triple g "s" "p" "a")
    (let ((mu (first (ariadne::sparql-solutions g "SELECT ?x WHERE { <s> <p> ?x }"))))
      (is (equal '(ariadne::?x) (mapcar #'car mu)))
      (is (equal "a" (cdr (assoc 'ariadne::?x mu)))))
    (is (equal '(("a")) (sparql g "SELECT ?x WHERE { <s> <p> $x }")))
    (is (equal '(("a")) (sparql g "SELECT $x WHERE { <s> <p> ?x }")))))

(test sparql-variable-text-keeps-distinct-names
  "SERVICE query text writes an upcased variable in lower case, as
before, and keeps ?X and ?x apart when a query has both"
  (is (equal "SELECT ?x ?s WHERE { ?s <p> ?x .  }"
             (ariadne::patterns-to-sparql '((ariadne::?s "p" ariadne::?x)) '(ariadne::?x ariadne::?s))))
  (is (equal "SELECT ?X ?x WHERE { <s> <p> ?x . <s> <q> ?X .  }"
             (ariadne::patterns-to-sparql '(("s" "p" ariadne::|?x|) ("s" "q" ariadne::?X))
                                          '(ariadne::?X ariadne::|?x|)))))
