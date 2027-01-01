;;;; tests/suite-sparql-evaluation.lisp
;;;; Regression tests for the SPARQL algebra evaluator (sparql-via-algebra,
;;;; and sparql, which runs on it): EXISTS in filter expressions, N-ary
;;;; UNION, property paths in joins and EXISTS, and evaluation cost.
;;;; Bug reports: /tmp/ariadne-bugs/2026-12-28-* .. 2026-12-30-* (janus-forms).

(in-package #:ariadne/tests)

(in-suite :sparql-evaluation)

(defparameter *sev-ns* "http://example.org/")

(defun sev-iri (name) (concatenate 'string *sev-ns* name))

(defun sev-local (term)
  "TERM with the example namespace removed, for readable expected values."
  (if (and (stringp term)
           (> (length term) (length *sev-ns*))
           (string= *sev-ns* term :end2 (length *sev-ns*)))
      (subseq term (length *sev-ns*))
      term))

(defun sev-query (g where &key (select "?s") (fn #'sparql-via-algebra))
  "Run SELECT SELECT WHERE { WHERE } on G with ex: predeclared."
  (funcall fn g (format nil "PREFIX ex: <~A> SELECT ~A WHERE { ~A }" *sev-ns* select where)))

(defun sev-rows (g where &rest args)
  "Rows of SEV-QUERY with local names, sorted, for order-independent comparison."
  (sort (mapcar (lambda (row) (mapcar #'sev-local row)) (apply #'sev-query g where args))
        #'string< :key #'prin1-to-string))

(defun sev-add (g s p o)
  (add-triple g (sev-iri s) (sev-iri p) (if (stringp o) (sev-iri o) o)))

;;; ==========================================================================
;;; EXISTS used as an expression keeps the FILTERs inside its group
;;; (2026-12-28-exists-expression-filter)
;;; ==========================================================================

(defun sev-name-graph ()
  (let ((g (make-graph :name "sev-name")))
    (sev-add g "s" "name" (intern-literal "car" +xsd-string+))
    g))

(test exists-expression-applies-inner-filter
  "FILTER(EXISTS { ... FILTER(...) }) applies the inner FILTER, like the
statement form FILTER EXISTS { ... } does"
  (let ((g (sev-name-graph)))
    (is (null (sev-rows g "?s ex:name ?any . FILTER EXISTS { ?s ex:name ?n . FILTER(?n = \"nope\") }")))
    (is (null (sev-rows g "?s ex:name ?any . FILTER(EXISTS { ?s ex:name ?n . FILTER(?n = \"nope\") })")))
    (is (equal '(("s"))
               (sev-rows g "?s ex:name ?any . FILTER(EXISTS { ?s ex:name ?n . FILTER(?n = \"car\") })")))))

(test exists-expression-inside-or-applies-inner-filter
  "EXISTS inside || applies the FILTER inside its group"
  (let ((g (sev-name-graph)))
    (is (null (sev-rows g "?s ex:name ?any . FILTER(EXISTS { ?s ex:name ?n . FILTER(?n = \"nope\") } || 1 = 2)")))
    (is (equal '(("s"))
               (sev-rows g "?s ex:name ?any . FILTER(EXISTS { ?s ex:name ?n . FILTER(?n = \"car\") } || 1 = 2)")))))

(test not-exists-expression-applies-inner-filter
  "FILTER(!EXISTS { ... }) and FILTER(NOT EXISTS { ... }) apply the inner FILTER"
  (let ((g (sev-name-graph)))
    (is (equal '(("s"))
               (sev-rows g "?s ex:name ?any . FILTER(!EXISTS { ?s ex:name ?n . FILTER(?n = \"nope\") })")))
    (is (equal '(("s"))
               (sev-rows g "?s ex:name ?any . FILTER(NOT EXISTS { ?s ex:name ?n . FILTER(?n = \"nope\") })")))
    (is (null (sev-rows g "?s ex:name ?any . FILTER(!EXISTS { ?s ex:name ?n . FILTER(?n = \"car\") })")))))

;;; ==========================================================================
;;; A nested EXISTS sees variables bound outside the enclosing EXISTS
;;; (2026-12-29-nested-exists-expression)
;;; ==========================================================================

(defun sev-nested-exists-graph ()
  "ex:a ex:p ex:b . ex:c ex:q ex:d (ex:a has no ex:q, ex:c does)."
  (let ((g (make-graph :name "sev-nested-exists")))
    (sev-add g "a" "p" "b")
    (sev-add g "c" "q" "d")
    g))

(test nested-exists-sees-outer-binding
  "In FILTER EXISTS { P . FILTER EXISTS { Q } }, a variable of Q bound by
the main pattern keeps its binding when Q is evaluated"
  (let ((g (sev-nested-exists-graph)))
    (is (null (sev-rows g "?s ex:p ?o . FILTER EXISTS { ?s ex:p ?x . FILTER EXISTS { ?s ex:q ?y } }")))
    (is (null (sev-rows g "?s ex:p ?o . FILTER EXISTS { ?s ex:p ?x . FILTER(EXISTS { ?s ex:q ?y }) }")))
    (is (equal '(("a"))
               (sev-rows g "?s ex:p ?o . FILTER NOT EXISTS { ?s ex:p ?x . FILTER(EXISTS { ?s ex:q ?y }) }")))
    (is (equal '(("a"))
               (sev-rows g "?s ex:p ?o . FILTER EXISTS { ?s ex:p ?x . FILTER(NOT EXISTS { ?s ex:q ?y }) }")))))

;;; ==========================================================================
;;; UNION with three or more branches (2026-12-28-nested-union)
;;; ==========================================================================

(defun sev-union-graph ()
  "?v ex:type ?t matches v1, v2, w and nope; the UNIONs select among them."
  (let ((g (make-graph :name "sev-union")))
    (sev-add g "v1" "type" "A")
    (sev-add g "v2" "type" "B")
    (sev-add g "v2" "p" "w")
    (sev-add g "w" "type" "C")
    (sev-add g "nope" "type" "Z")
    g))

(defun sev-union-rows (where &key (fn #'sparql-via-algebra))
  (sev-rows (sev-union-graph) (concatenate 'string "?v ex:type ?t . " where)
            :select "DISTINCT ?v" :fn fn))

(test union-three-flat-branches
  "{A} UNION {B} UNION {C} keeps only rows allowed by one of the branches"
  (is (equal '(("v1") ("v2"))
             (sev-union-rows "{ ?v ex:type ex:E } UNION { ?v ex:type ex:A } UNION { ?v ex:type ex:B }")))
  (is (equal '(("v1"))
             (sev-union-rows "{ ?v ex:type ex:A } UNION { ?v ex:type ex:E } UNION { ?v ex:type ex:F }")))
  (is (equal '(("v1"))
             (sev-union-rows "{ ?v ex:type ex:E } UNION { ?v ex:type ex:F } UNION { ?v ex:type ex:A }"))))

(test union-three-branches-nested-union-in-middle
  "A three-branch UNION whose middle branch has its own UNION"
  (is (equal '(("v1") ("v2"))
             (sev-union-rows "{ ?v ex:type ex:A } UNION { ?v ex:type ex:B ; ex:p ?w . { ?w ex:type ex:C } UNION { ?w ex:type ex:D } } UNION { ?v ex:type ex:E }"))))

(test union-binary-nesting-unchanged
  "Two-branch unions, nested in either branch, give the same result"
  (is (equal '(("v1") ("v2"))
             (sev-union-rows "{ { ?v ex:type ex:E } UNION { ?v ex:type ex:A } } UNION { ?v ex:type ex:B }")))
  (is (equal '(("v1") ("v2"))
             (sev-union-rows "{ ?v ex:type ex:E } UNION { { ?v ex:type ex:A } UNION { ?v ex:type ex:B } }"))))

;;; ==========================================================================
;;; Property paths inside FILTER EXISTS / NOT EXISTS
;;; (2026-12-28-star-path-in-exists)
;;; ==========================================================================

(defun sev-reach-graph ()
  "ex:a -p-> ex:b -p-> ex:c; ex:x is not reachable from ex:a. ex:a is
tagged root; ex:a, ex:c and ex:x are tagged cand."
  (let ((g (make-graph :name "sev-reach")))
    (sev-add g "a" "p" "b")
    (sev-add g "b" "p" "c")
    (sev-add g "a" "tag" "root")
    (dolist (o '("a" "c" "x")) (sev-add g o "tag" "cand"))
    g))

(defun sev-reach-rows (filter &key (fn #'sparql-via-algebra))
  (sev-rows (sev-reach-graph)
            (concatenate 'string "?s ex:tag ex:root . ?o ex:tag ex:cand . " filter)
            :select "?o" :fn fn))

(test star-path-in-exists-checks-reachability
  "FILTER [NOT] EXISTS { ?s p* ?o } with both ends bound is true only for
reachable ?o (including ?o = ?s)"
  (is (equal '(("a") ("c")) (sev-reach-rows "FILTER EXISTS { ?s ex:p* ?o }")))
  (is (equal '(("x")) (sev-reach-rows "FILTER NOT EXISTS { ?s ex:p* ?o }")))
  (is (equal '(("a") ("c")) (sev-reach-rows "FILTER EXISTS { ex:a ex:p* ?o }"))))

(test plus-path-in-exists-unchanged
  "p+ inside EXISTS excludes the zero-length match"
  (is (equal '(("c")) (sev-reach-rows "FILTER EXISTS { ?s ex:p+ ?o }")))
  (is (equal '(("a") ("x")) (sev-reach-rows "FILTER NOT EXISTS { ?s ex:p+ ?o }"))))

;;; ==========================================================================
;;; sparql runs on the algebra evaluator (CHANGELOG, "Changed")
;;; ==========================================================================

(test sparql-entry-point-handles-union-and-paths-in-exists
  "The documented sparql function handles queries the old query-DSL
interpreter failed on when reached through the string parser"
  (is (equal '(("v1") ("v2"))
             (sev-union-rows "{ ?v ex:type ex:A } UNION { ?v ex:type ex:B }" :fn #'sparql)))
  (is (equal '(("v1") ("v2"))
             (sev-union-rows "{ ?v ex:type ex:E } UNION { ?v ex:type ex:A } UNION { ?v ex:type ex:B }"
                             :fn #'sparql)))
  (is (equal '(("a") ("c")) (sev-reach-rows "FILTER EXISTS { ?s ex:p* ?o }" :fn #'sparql)))
  (is (equal '(("c")) (sev-reach-rows "FILTER EXISTS { ?s ex:p+ ?o }" :fn #'sparql))))

;;; ==========================================================================
;;; Zero-length paths in a join (SPARQL 1.1 section 18.4): with both ends
;;; variables, the zero-length step only matches nodes of the graph; with a
;;; constant end, the constant matches itself even if not in the graph.
;;; ==========================================================================

(defun sev-path-graph ()
  "a -p-> b -p-> c, d -p-> d, _:b1 -p-> a; a, b and x are tagged root (x
has no p edges); a ex:n 1."
  (let ((g (make-graph :name "sev-path")))
    (sev-add g "a" "p" "b")
    (sev-add g "b" "p" "c")
    (sev-add g "d" "p" "d")
    (add-triple g "_:b1" (sev-iri "p") (sev-iri "a"))
    (dolist (s '("a" "b" "x")) (sev-add g s "tag" "root"))
    (sev-add g "a" "n" (intern-literal 1 +xsd-integer+))
    g))

(test zero-length-path-joined-with-earlier-pattern
  "* and ? after a pattern that binds one end give the same rows as the
plain join"
  (let ((g (sev-path-graph)))
    (is (equal '(("a" "a") ("a" "b") ("a" "c") ("b" "b") ("b" "c") ("x" "x"))
               (sev-rows g "?s ex:tag ex:root . ?s ex:p* ?o" :select "?s ?o")))
    (is (equal '(("a" "a") ("a" "b") ("b" "b") ("b" "c") ("x" "x"))
               (sev-rows g "?s ex:tag ex:root . ?s ex:p? ?o" :select "?s ?o")))
    (is (equal '(("a" "_:b1") ("a" "a") ("b" "_:b1") ("b" "a") ("b" "b") ("x" "x"))
               (sev-rows g "?s ex:tag ex:root . ?o ex:p* ?s" :select "?s ?o")))))

(test zero-length-path-value-not-in-graph
  "A value bound by VALUES that is not a node of the graph matches nothing
through the zero-length step when both path ends are variables"
  (let ((g (sev-path-graph))
        (empty (make-graph :name "sev-empty")))
    (is (null (sev-rows g "VALUES ?v { ex:zz } ?v ex:p* ?o" :select "?v ?o")))
    (is (null (sev-rows g "VALUES ?v { ex:zz } ?v ex:p? ?o" :select "?v ?o")))
    (is (null (sev-rows g "VALUES ?o { ex:zz } ?s ex:p* ?o" :select "?s ?o")))
    (is (null (sev-rows empty "VALUES ?v { 1 } ?v ex:p? ?v" :select "?v")))
    (is (null (sev-rows empty "VALUES ?v { 1 } ?v ex:p* ?v" :select "?v")))
    ;; 1 is a node of G (object of ex:n), so here it matches itself
    (is (= 1 (length (sev-rows g "VALUES ?v { 1 } ?v ex:p? ?v" :select "?v"))))))

(test zero-length-path-constant-end-matches-itself
  "With a constant end, the constant matches itself even if it is not a
node of the graph"
  (let ((g (sev-path-graph)))
    (is (equal '(("zz")) (sev-rows g "VALUES ?o { ex:zz } ex:zz ex:p* ?o" :select "?o")))
    (is (equal '(("zz")) (sev-rows g "VALUES ?o { ex:zz } ex:zz ex:p? ?o" :select "?o")))
    (is (equal '(("zz")) (sev-rows g "VALUES ?s { ex:a ex:zz } ?s ex:p* ex:zz" :select "?s")))))

(test zero-length-path-literal-end
  "A literal bound by an earlier pattern still matches itself through p*"
  (let ((rows (sev-query (sev-path-graph) "?s ex:n ?n . ?n ex:p* ?m" :select "?s ?n ?m")))
    (is (= 1 (length rows)))
    (is (equal "a" (sev-local (first (first rows)))))
    (is (equal (ariadne::lit-val (second (first rows))) (ariadne::lit-val (third (first rows)))))))

;;; ==========================================================================
;;; Same variable at both ends of a path
;;; ==========================================================================

(defun sev-cycle-graph ()
  "a -p-> b -p-> c, d -p-> d (self loop), e -p-> f -p-> e (2-cycle)."
  (let ((g (make-graph :name "sev-cycle")))
    (dolist (edge '(("a" "b") ("b" "c") ("d" "d") ("e" "f") ("f" "e")))
      (sev-add g (first edge) "p" (second edge)))
    g))

(test same-variable-path-ends-unbound
  "?s P ?s returns only nodes the path leads back to themselves"
  (let ((g (sev-cycle-graph)))
    (is (equal '(("d") ("e") ("f")) (sev-rows g "?s ex:p+ ?s")))
    (is (equal '(("a") ("b") ("c") ("d") ("e") ("f")) (sev-rows g "?s ex:p* ?s")))
    (is (equal '(("a") ("b") ("c") ("d") ("e") ("f")) (sev-rows g "?s ex:p? ?s")))
    (is (equal '(("d") ("e") ("f")) (sev-rows g "?s ex:p/ex:p ?s")))))

(test same-variable-path-binds-once
  "SELECT * over ?s P ?s has one column: the variable is bound once"
  (let ((rows (sev-query (sev-cycle-graph) "?s ex:p* ?s" :select "*")))
    (is (= 6 (length rows)))
    (is (every (lambda (row) (= 1 (length row))) rows))))

(test same-variable-path-after-earlier-pattern
  "?s P ?s after a pattern that binds ?s returns each ?s once"
  (let ((g (sev-path-graph)))
    (is (equal '(("a") ("b") ("x")) (sev-rows g "?s ex:tag ex:root . ?s ex:p* ?s")))
    (is (equal '(("a") ("b") ("x")) (sev-rows g "?s ex:tag ex:root . ?s ex:p? ?s")))
    (is (null (sev-rows g "?s ex:tag ex:root . ?s ex:p+ ?s")))))

;;; ==========================================================================
;;; Filter pushdown must not move a FILTER past a VALUES that can leave its
;;; variable unbound (UNDEF): a later pattern may still bind it.
;;; ==========================================================================

(test filter-not-pushed-past-values-undef
  "VALUES ?v { UNDEF } followed by a pattern binding ?v: the FILTER sees
the pattern's binding"
  (let ((g (make-graph :name "sev-undef")))
    (sev-add g "s" "p" "o")
    (is (equal '(("s" "o"))
               (sev-rows g "VALUES ?v { UNDEF } FILTER(BOUND(?v)) ?s ex:p ?v" :select "?s ?v")))
    (is (equal '(("s" "o"))
               (sev-rows g "VALUES ?v { UNDEF } FILTER(?v = ex:o) ?s ex:p ?v" :select "?s ?v")))))

;;; ==========================================================================
;;; BIND whose expression raises an error leaves its variable unbound
;;; (SPARQL 1.1 section 18.5, Extend)
;;; ==========================================================================

(test bind-error-leaves-variable-unbound
  "A later pattern can still bind the variable of a failed BIND"
  (let ((g (make-graph :name "sev-bind-error")))
    (sev-add g "s" "p" "o")
    (is (equal '(("s" "o")) (sev-rows g "BIND(1/0 AS ?v) ?s ex:p ?v" :select "?s ?v")))
    (is (equal '(("s")) (sev-rows g "?s ex:p ?o . BIND(1/0 AS ?v) FILTER(!BOUND(?v))" :select "?s")))
    (is (null (sev-rows g "?s ex:p ?o . BIND(?unbound + 1 AS ?v) FILTER(BOUND(?v))" :select "?s")))
    (is (equal '(("s" 2)) (sev-rows g "?s ex:p ?o . BIND(2 AS ?v)" :select "?s ?v")))))

;;; ==========================================================================
;;; Subqueries inside EXISTS: aggregates, GROUP BY, DISTINCT, ORDER BY and
;;; LIMIT are evaluated with the outer bindings (substitute, section 18.6)
;;; ==========================================================================

(defun sev-items-graph ()
  "ex:p1 has items i1 and i2, ex:p2 has i3."
  (let ((g (make-graph :name "sev-items")))
    (sev-add g "p1" "item" "i1")
    (sev-add g "p1" "item" "i2")
    (sev-add g "p2" "item" "i3")
    g))

(defun sev-subquery-exists-rows (subquery &optional (after ""))
  (sev-rows (sev-items-graph)
            (format nil "?p ex:item ?i . FILTER EXISTS { { ~A } ~A }" subquery after)
            :select "?p ?i"))

(test exists-with-aggregate-subquery
  "EXISTS over a GROUP BY subquery with COUNT, HAVING or a FILTER on the count"
  (is (equal '(("p1" "i1") ("p1" "i2"))
             (sev-subquery-exists-rows
              "SELECT ?p (COUNT(?z) AS ?cnt) WHERE { ?p ex:item ?z } GROUP BY ?p" "FILTER(?cnt > 1)")))
  (is (equal '(("p1" "i1") ("p1" "i2"))
             (sev-subquery-exists-rows
              "SELECT ?p WHERE { ?p ex:item ?z } GROUP BY ?p HAVING (COUNT(?z) > 1)")))
  (is (equal '(("p2" "i3"))
             (sev-subquery-exists-rows
              "SELECT ?p (COUNT(?z) AS ?cnt) WHERE { ?p ex:item ?z } GROUP BY ?p" "FILTER(?cnt = 1)"))))

(test not-exists-with-aggregate-subquery
  "NOT EXISTS over a GROUP BY subquery"
  (is (equal '(("p2" "i3"))
             (sev-rows (sev-items-graph)
                       "?p ex:item ?i . FILTER NOT EXISTS { { SELECT ?p WHERE { ?p ex:item ?z } GROUP BY ?p HAVING (COUNT(?z) > 1) } }"
                       :select "?p ?i"))))

(test exists-with-solution-modifier-subquery
  "EXISTS over subqueries with DISTINCT, ORDER BY, LIMIT, GROUP BY and
COUNT(*) is evaluated (it raised CASE-FAILURE)"
  (let ((all '(("p1" "i1") ("p1" "i2") ("p2" "i3"))))
    (dolist (sub '("SELECT DISTINCT ?p WHERE { ?p ex:item ?z }"
                   "SELECT ?p WHERE { ?p ex:item ?z } ORDER BY ?z"
                   "SELECT ?p WHERE { ?p ex:item ?z } LIMIT 1"
                   "SELECT ?p WHERE { ?p ex:item ?z } GROUP BY ?p"
                   "SELECT (COUNT(*) AS ?c) WHERE { ?p ex:item ?z }"))
      (is (equal all (sev-subquery-exists-rows sub)) "~A" sub))))

;;; ==========================================================================
;;; Booleans and unbound variables (SPARQL 1.1 sections 17.2, 17.3)
;;; ==========================================================================

(defun sev-false-p (v)
  "Is V the SPARQL boolean false (not NIL, which means unbound)?"
  (and v (ariadne::sparql-boolean-term-p v) (null (ariadne::lit-val v))))

(defun sev-flag-graph ()
  "ex:a ex:flag false (bare, stored as NIL), ex:b ex:flag true (bare, T),
ex:c ex:flag \"false\"^^xsd:boolean, ex:d ex:flag \"true\"^^xsd:boolean."
  (let ((g (make-graph :name "sev-flags")))
    (import-turtle g "@prefix ex: <http://example.org/> . @prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
ex:a ex:flag false . ex:b ex:flag true .
ex:c ex:flag \"false\"^^xsd:boolean . ex:d ex:flag \"true\"^^xsd:boolean .")
    g))

(test sparql-false-is-bound
  "A false value from data or from an expression is bound, and is not NIL"
  (let ((g (sev-flag-graph)))
    (is (equal '(("a") ("b") ("c") ("d")) (sev-rows g "?s ex:flag ?f FILTER(BOUND(?f))")))
    (let ((rows (sev-query g "ex:a ex:flag ?f" :select "?f")))
      (is (sev-false-p (first (first rows)))))
    (is (sev-false-p (first (first (sev-query g "BIND(1 > 2 AS ?b)" :select "?b")))))
    (is (sev-false-p (first (first (sev-query g "" :select "(1 > 2 AS ?b)")))))
    (is (sev-false-p (first (first (sev-query g "VALUES ?b { false }" :select "?b")))))
    (is (= 1 (length (sev-query g "BIND(1 > 2 AS ?b) FILTER(BOUND(?b))" :select "?b"))))))

(test sparql-boolean-constants-match-both-representations
  "true / false in a pattern match bare and typed booleans in data"
  (let ((g (sev-flag-graph)))
    (is (equal '(("a") ("c")) (sev-rows g "?s ex:flag false")))
    (is (equal '(("b") ("d")) (sev-rows g "?s ex:flag true")))
    (is (equal '(("a") ("c"))
               (sev-rows g "?s ex:flag \"false\"^^<http://www.w3.org/2001/XMLSchema#boolean>")))
    (is (equal '(("a") ("c")) (sev-rows g "?s ex:flag ?f FILTER(?f = false)")))
    (is (equal '(("a") ("c")) (sev-rows g "?s ex:flag ?f FILTER(!?f)")))
    (is (equal '(("b") ("d")) (sev-rows g "?s ex:flag ?f FILTER(?f)")))
    (is-true (sparql-via-algebra g "PREFIX ex: <http://example.org/> ASK { ex:a ex:flag false }"))))

(test sparql-unbound-variable-in-expression-is-an-error
  "An unbound variable in an expression is an error: BIND leaves its
variable unbound, FILTER drops the row, also under !"
  (let ((g (make-graph :name "sev-unbound")))
    (sev-add g "s" "p" "o")
    (is (equal '(("s" nil)) (sev-rows g "?s ex:p ?o BIND(?nope AS ?v)" :select "?s ?v")))
    (is (equal '(("s" nil)) (sev-rows g "?s ex:p ?o BIND(STR(?nope) AS ?v)" :select "?s ?v")))
    (is (null (sev-rows g "?s ex:p ?o FILTER(?nope > 2)")))
    (is (null (sev-rows g "?s ex:p ?o FILTER(!(?nope > 2))")))
    (is (null (sev-rows g "?s ex:p ?o FILTER(?nope = ?nope)")))))

(test sparql-logical-operators-error-rules
  "|| and && follow the error tables of section 17.2"
  (let ((g (make-graph :name "sev-logic")))
    (sev-add g "s" "p" "o")
    (is (equal '(("s")) (sev-rows g "?s ex:p ?o FILTER(?nope || true)")))
    (is (equal '(("s")) (sev-rows g "?s ex:p ?o FILTER(true || ?nope)")))
    (is (null (sev-rows g "?s ex:p ?o FILTER(?nope || false)")))
    (is (null (sev-rows g "?s ex:p ?o FILTER(?nope && true)")))
    (is (equal '(("s")) (sev-rows g "?s ex:p ?o FILTER(!(?nope && false))")) "error && false is false")
    (is (equal '(("s")) (sev-rows g "?s ex:p ?o FILTER(!(false && ?nope))")))
    (is (null (sev-rows g "?s ex:p ?o FILTER(!(?nope && true))")) "error && true is an error")))

(test sparql-if-and-coalesce-are-lazy
  "IF evaluates only the chosen branch; COALESCE skips errors and unbound"
  (let ((g (make-graph :name "sev-lazy")))
    (sev-add g "s" "p" "o")
    (is (equal '(("s" 1)) (sev-rows g "?s ex:p ?o BIND(IF(true, 1, ?nope) AS ?v)" :select "?s ?v")))
    (is (equal '(("s" 2)) (sev-rows g "?s ex:p ?o BIND(IF(false, ?nope, 2) AS ?v)" :select "?s ?v")))
    (is (equal '(("s" nil)) (sev-rows g "?s ex:p ?o BIND(IF(?nope, 1, 2) AS ?v)" :select "?s ?v")))
    (is (equal '(("s" 1)) (sev-rows g "?s ex:p ?o BIND(COALESCE(?nope, 1/0, 1) AS ?v)" :select "?s ?v")))
    (is (equal '(("s" nil)) (sev-rows g "?s ex:p ?o BIND(COALESCE(?nope) AS ?v)" :select "?s ?v")))))

(test sparql-bind-exists-is-boolean
  "BIND(EXISTS { ... } AS ?b) binds a boolean per solution"
  (let ((g (make-graph :name "sev-bind-exists")))
    (sev-add g "a" "p" "x")
    (sev-add g "b" "p" "y")
    (sev-add g "a" "tag" "t")
    (let ((rows (sev-query g "?s ex:p ?o BIND(EXISTS { ?s ex:tag ?t } AS ?b)" :select "?s ?b")))
      (is (eq t (second (find (sev-iri "a") rows :key #'first :test #'equal))))
      (is (sev-false-p (second (find (sev-iri "b") rows :key #'first :test #'equal)))))))

(test dsl-unbound-and-boolean-unchanged
  "The s-expression DSL (QUERY) keeps its previous FILTER behaviour"
  (let ((g (make-graph :name "sev-dsl")))
    (add-triple g "alice" "age" 30)
    (add-triple g "bob" "name" "Bob")
    (is (equal '(("alice"))
               (query g '(select (?p) (where (?p "age" ?a)) (filter (not (> ?a 40)))))))
    (is (= 2 (length (query g '(select (?p ?a) (where (?p ?x ?y)) (optional (?p "age" ?a)))))))))

;;; ==========================================================================
;;; Functions (SPARQL 1.1 section 17.4)
;;; ==========================================================================

(defun sev-value (expr &optional (where "") (g (make-graph :name "sev-fn")))
  "The value of SPARQL expression EXPR, or :unbound."
  (let ((row (first (sev-query g where :select (format nil "(~A AS ?v)" expr)))))
    (if (and row (first row)) (first row) :unbound)))

(defun sev-lit (expr &optional (where ""))
  "(lexical datatype lang) of the value of EXPR."
  (let ((v (sev-value expr where)))
    (if (rdf-literal-p v)
        (list (ariadne::sparql-lexical-form v) (rdf-literal-datatype v) (rdf-literal-language v))
        v)))

(defparameter *sev-xsd* "http://www.w3.org/2001/XMLSchema#")
(defun sev-xsd (name) (concatenate 'string *sev-xsd* name))

(test sparql-string-functions-keep-language-tag
  "LCASE, UCASE, SUBSTR, STRBEFORE, STRAFTER, REPLACE and CONCAT keep the
language tag of their argument"
  (is (equal '("bar" "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" "en") (sev-lit "LCASE(\"BAR\"@en)")))
  (is (equal "en" (third (sev-lit "UCASE(\"bar\"@en)"))))
  (is (equal '("ar" "en") (let ((l (sev-lit "SUBSTR(\"bar\"@en, 2)"))) (list (first l) (third l)))))
  (is (equal "en" (third (sev-lit "STRBEFORE(\"abc\"@en, \"b\")"))))
  (is (equal "en" (third (sev-lit "STRAFTER(\"abc\"@en, \"b\")"))))
  (is (equal "en" (third (sev-lit "REPLACE(\"abc\"@en, \"b\", \"x\")"))))
  (is (equal '("abcd" nil "en") (let ((l (sev-lit "CONCAT(\"ab\"@en, \"cd\"@en)"))) (list (first l) nil (third l)))))
  (is (equal (list "abcd" (sev-xsd "string") nil) (sev-lit "CONCAT(\"ab\"@en, \"cd\"@fr)"))))

(test sparql-strbefore-strafter
  "No match gives the simple literal \"\"; incompatible arguments are an error"
  (is (equal (list "" (sev-xsd "string") nil) (sev-lit "STRBEFORE(\"abc\"@en, \"z\")")))
  (is (equal (list "c" (sev-xsd "string") nil) (sev-lit "STRAFTER(\"abc\", \"b\")")))
  (is (eq :unbound (sev-value "STRBEFORE(\"abc\", \"b\"@en)")))
  (is (eq :unbound (sev-value "STRAFTER(1, \"b\")"))))

(test sparql-substr-xpath-positions
  "SUBSTR uses fn:substring's rounding and position rules"
  (is (equal "bc" (first (sev-lit "SUBSTR(\"abcd\", 2, 2)"))))
  (is (equal "a" (first (sev-lit "SUBSTR(\"abcd\", 0, 2)"))))
  (is (equal "bcd" (first (sev-lit "SUBSTR(\"abcd\", 1.5)")))))

(test sparql-replace-flags-and-groups
  "REPLACE supports the i flag and $N group references"
  (is (equal "x-x" (first (sev-lit "REPLACE(\"A-a\", \"a\", \"x\", \"i\")"))))
  (is (equal "[1=ab][2=]cd" (first (sev-lit "REPLACE(\"abcd\", \"(ab)|(a)\", \"[1=$1][2=$2]\")"))))
  (is (eq :unbound (sev-value "REPLACE(\"abc\", \".*\", \"x\")")) "a pattern matching \"\" is an error"))

(test sparql-hash-functions-return-strings
  "MD5 and SHA* return xsd:string literals; a language-tagged argument is an error"
  (is (equal (list "acbd18db4cc2f85cedef654fccc4a4d8" (sev-xsd "string") nil) (sev-lit "MD5(\"foo\")")))
  (is (equal "0beec7b5ea3f0fdbc95d0dd47f3c5bc275da8a33" (first (sev-lit "SHA1(\"foo\")"))))
  (is (eq :unbound (sev-value "MD5(\"foo\"@en)"))))

(test sparql-encode-for-uri-utf8
  "ENCODE_FOR_URI percent-encodes the UTF-8 bytes of non-unreserved characters"
  (is (equal "Los%20Angeles" (first (sev-lit "ENCODE_FOR_URI(\"Los Angeles\")"))))
  (is (equal "%E9%A3%9F" (first (sev-lit "ENCODE_FOR_URI(\"食\")")))))

(test sparql-rounding-keeps-type
  "ROUND rounds halves up; ROUND, FLOOR, CEIL and ABS keep the numeric type"
  (flet ((num (expr) (let ((v (sev-value expr))) (list (ariadne::lit-val v) (rdf-literal-datatype v)))))
    (is (equalp (list 3 (sev-xsd "decimal")) (num "ROUND(2.5)")))
    (is (equalp (list -2 (sev-xsd "decimal")) (num "ROUND(-2.5)")))
    (is (equalp (list 2 (sev-xsd "decimal")) (num "FLOOR(2.5)"))))
  (is (equal (list "3" (sev-xsd "integer") nil) (sev-lit "CEIL(3)")))
  (is (equal (sev-xsd "integer") (second (sev-lit "ABS(-3)")))))

(test sparql-arithmetic-types
  "integer / integer is a decimal; division by zero is an error; = compares
numbers by value"
  (is (equal (list "2" (sev-xsd "decimal") nil) (sev-lit "4 / 2")))
  (is (eq :unbound (sev-value "1 / 0")))
  (is (eq :unbound (sev-value "1 + \"a\"")))
  (is (eq t (sev-value "1 = 1.0"))))

(test sparql-iri-resolves-against-base
  "IRI(str) and relative <...> resolve against BASE; IRI(iri) is the IRI"
  (let ((g (make-graph :name "sev-base")))
    (is (equal '(("http://example.org/a/iri" "http://example.org/x"))
               (sparql-via-algebra g "BASE <http://example.org/a/b> SELECT (IRI(\"iri\") AS ?i) (IRI(<../x>) AS ?j) WHERE {}")))))

(test sparql-bnode-str-per-solution
  "BNODE(str) gives the same blank node for the same string within one
solution, and different ones across solutions"
  (let ((g (make-graph :name "sev-bnode")))
    (sev-add g "s1" "p" "o")
    (sev-add g "s2" "p" "o")
    (let ((rows (sev-query g "?s ex:p ?o" :select "?s (BNODE(\"x\") AS ?b1) (BNODE(\"x\") AS ?b2) (BNODE(\"y\") AS ?b3)")))
      (is (= 2 (length rows)))
      (is (every (lambda (r) (equal (second r) (third r))) rows))
      (is (every (lambda (r) (not (equal (second r) (fourth r)))) rows))
      (is (not (equal (second (first rows)) (second (second rows))))))))

(test sparql-timezone-functions
  "TZ and TIMEZONE of xsd:dateTime values"
  (flet ((dt (s) (format nil "\"~A\"^^<http://www.w3.org/2001/XMLSchema#dateTime>" s)))
    (is (equal "Z" (first (sev-lit (format nil "TZ(~A)" (dt "2010-06-21T11:28:01Z"))))))
    (is (equal "" (first (sev-lit (format nil "TZ(~A)" (dt "2011-02-01T01:02:03"))))))
    (is (equal "-PT8H" (first (sev-lit (format nil "TIMEZONE(~A)" (dt "2010-12-21T15:38:02-08:00"))))))
    (is (equal "PT0S" (first (sev-lit (format nil "TIMEZONE(~A)" (dt "2010-06-21T11:28:01Z"))))))
    (is (eq :unbound (sev-value (format nil "TIMEZONE(~A)" (dt "2011-02-01T01:02:03")))))
    (is (equal (list "1" (sev-xsd "decimal") nil) (sev-lit (format nil "SECONDS(~A)" (dt "2010-06-21T11:28:01Z")))))))

(test sparql-strlang-strdt-type-errors
  "STRLANG and STRDT need a simple literal"
  (is (equal "en-us" (third (sev-lit "STRLANG(\"foo\", \"en-US\")"))))
  (is (eq :unbound (sev-value "STRLANG(\"foo\"@en, \"en-US\")")))
  (is (eq :unbound (sev-value "STRDT(\"foo\"@en, <http://www.w3.org/2001/XMLSchema#string>)")))
  (is (equal 123 (ariadne::lit-val (sev-value "STRDT(\"123\", <http://www.w3.org/2001/XMLSchema#integer>)")))))

(test dsl-functions-lenient
  "The DSL keeps its lenient string functions (no type errors)"
  (let ((g (make-graph :name "sev-dsl-fn")))
    (add-triple g "a" "n" 5)
    (is (equal '(("a")) (query g '(select (?s) (where (?s "n" ?n)) (filter (contains ?n "5"))))))))

;;; ==========================================================================
;;; Aggregates, casts, SELECT expressions, CONSTRUCT templates
;;; ==========================================================================

(defun sev-num (v)
  "(value datatype) of a numeric literal."
  (list (ariadne::lit-val v) (rdf-literal-datatype v)))

(defun sev-agg-graph ()
  (let ((g (make-graph :name "sev-agg")))
    (import-turtle g "@prefix ex: <http://example.org/> . @prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
ex:d ex:v \"1.5\"^^xsd:double , \"2.5\"^^xsd:double .
ex:i ex:v 1 , 2 , 3 , 4 .
ex:m ex:v 1 , \"x\" , 3 .
ex:c ex:v 1.1 , 2.2 , 3.3 , 4.5 .")
    g))

(defun sev-agg (fn subject)
  (first (first (sev-query (sev-agg-graph) (format nil "ex:~A ex:v ?v" subject)
                           :select (format nil "(~A(?v) AS ?a)" fn)))))

(test sparql-aggregates-keep-numeric-type
  "SUM, AVG, MIN, MAX keep the promoted numeric type of their input"
  (is (equalp (list 4 (sev-xsd "double")) (sev-num (sev-agg "SUM" "d"))))
  (is (equalp (list 2.5 (sev-xsd "decimal")) (sev-num (sev-agg "AVG" "i"))) "AVG of integers is a decimal")
  (is (equalp (list 2 (sev-xsd "double")) (sev-num (sev-agg "AVG" "d"))))
  (is (equalp (list 4 (sev-xsd "integer")) (sev-num (sev-agg "MAX" "i"))))
  (is (equalp (list 1.5 (sev-xsd "double")) (sev-num (sev-agg "MIN" "d")))))

(test sparql-sum-of-decimals-is-exact
  "SUM of decimals is computed exactly (it gave 11.099999 for 11.1)"
  (is (= 111/10 (rationalize (ariadne::lit-val (sev-agg "SUM" "c"))))))

(test sparql-aggregate-error
  "A non-numeric input makes SUM and AVG an error (no value); COUNT counts it"
  (is (null (sev-agg "SUM" "m")))
  (is (null (sev-agg "AVG" "m")))
  (is (= 3 (ariadne::lit-val (sev-agg "COUNT" "m")))))

(test sparql-aggregates-inside-expressions
  "Aggregates nested in a SELECT expression are evaluated"
  (let ((row (first (sev-query (sev-agg-graph) "ex:i ex:v ?v" :select "((MIN(?v) + MAX(?v)) / 2 AS ?mid)"))))
    (is (= 5/2 (rationalize (ariadne::lit-val (first row)))))))

(test sparql-casts
  "XPath constructor functions cast per section 17.5, and fail on invalid input"
  (is (equal "1" (first (sev-lit "xsd:string(1.0)"))))
  (is (equal "true" (first (sev-lit "xsd:string(true)"))))
  (is (equalp (list 1 (sev-xsd "integer")) (sev-num (sev-value "xsd:integer(true)"))))
  (is (equalp (list 1 (sev-xsd "integer")) (sev-num (sev-value "xsd:integer(1.9)"))))
  (is (eq :unbound (sev-value "xsd:integer(\"1.5\")")))
  (is (eq :unbound (sev-value "xsd:decimal(\"1E0\")")))
  (is (equalp (list 1.5d0 (sev-xsd "double")) (sev-num (sev-value "xsd:double(\"1.5\")"))))
  (is (eq t (sev-value "xsd:boolean(\"1\")")))
  (is (eq :unbound (sev-value "xsd:boolean(\"yes\")")))
  (is (sev-false-p (sev-value "xsd:boolean(0)"))))

(test sparql-select-expression-reuses-earlier-one
  "A SELECT expression can use the variable of an earlier SELECT expression"
  (let ((g (make-graph :name "sev-proj")))
    (sev-add g "x" "p" (intern-literal 1 +xsd-integer+))
    (sev-add g "x" "q" (intern-literal 2 +xsd-integer+))
    (let ((row (first (sev-query g "?x ex:p ?y . ?x ex:q ?z" :select "((?y + ?z) AS ?sum) ((2 * ?sum) AS ?twice)"))))
      (is (= 3 (ariadne::lit-val (first row))))
      (is (= 6 (ariadne::lit-val (second row)))))))

(test sparql-construct-template-shorthand
  "A CONSTRUCT template may use ; , and a"
  (let ((g (make-graph :name "sev-construct")))
    (sev-add g "s" "p" "o")
    (let ((triples (sparql-via-algebra g "PREFIX ex: <http://example.org/>
CONSTRUCT { ?s a ex:T ; ex:q ?o , ex:z . } WHERE { ?s ex:p ?o }")))
      (is (= 3 (length triples)))
      (is (member (list (sev-iri "s") "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" (sev-iri "T"))
                  triples :test #'equal))
      (is (member (list (sev-iri "s") (sev-iri "q") (sev-iri "z")) triples :test #'equal)))))

;;; ==========================================================================
;;; xsd:decimal and xsd:double are computed with from their lexical form:
;;; decimals exactly, doubles with double precision. The importers store
;;; both as single floats, which LIT-VAL keeps returning.
;;; ==========================================================================

(defun sev-precision-graph ()
  (let ((g (make-graph :name "sev-precision")))
    (import-turtle g "@prefix ex: <http://example.org/> . @prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
ex:a ex:v \"0.1234567891\"^^xsd:decimal . ex:b ex:v \"0.1234567890\"^^xsd:decimal .
ex:f ex:d \"1.23456789012e0\"^^xsd:double . ex:e ex:d \"1.23456789013e0\"^^xsd:double .
ex:x ex:n 0.1 . ex:y ex:n 0.2 . ex:z ex:n 0.3 . ex:h ex:h 0.49999999999 . ex:dbl ex:n \"0.1\"^^xsd:double .
ex:o1 ex:w 0.1234567893 . ex:o2 ex:w 0.1234567891 . ex:o3 ex:w 0.1234567892 .")
    g))

(defun sev-precision-strs (where select)
  "STR of the first column of each row of SELECT SELECT WHERE { WHERE } on the precision graph."
  (mapcar (lambda (row) (ariadne::sparql-lexical-form (first row)))
          (sev-query (sev-precision-graph) where :select select)))

(test sparql-decimal-comparisons-are-exact
  "= < > ORDER BY MIN and MAX compare decimals by the exact value of their
lexical form: 0.1234567891 and 0.1234567890 are the same single float"
  (let ((g (sev-precision-graph)))
    (is (null (sev-query g "ex:a ex:v ?x . ex:b ex:v ?y FILTER(?x = ?y)" :select "?x")))
    (is (= 1 (length (sev-query g "ex:a ex:v ?x . ex:b ex:v ?y FILTER(?x != ?y)" :select "?x"))))
    (is (= 1 (length (sev-query g "ex:a ex:v ?x . ex:b ex:v ?y FILTER(?x > ?y)" :select "?x"))))
    (is (null (sev-query g "ex:a ex:v ?x . ex:b ex:v ?y FILTER(?x <= ?y)" :select "?x")))
    (is (equal '("o2" "o3" "o1")
               (mapcar (lambda (row) (sev-local (first row)))
                       (sparql-via-algebra g "PREFIX ex: <http://example.org/> SELECT ?s WHERE { ?s ex:w ?w } ORDER BY ?w"))))
    (is (equal '("0.1234567891") (sev-precision-strs "?s ex:w ?w" "(MIN(?w) AS ?m)")))
    (is (equal '("0.1234567893") (sev-precision-strs "?s ex:w ?w" "(MAX(?w) AS ?m)")))))

(test sparql-double-comparisons-use-double-precision
  "Doubles are compared as double floats read from their lexical form, and a
decimal compared with a double is promoted to a double (17.3)"
  (let ((g (sev-precision-graph)))
    (is (null (sev-query g "ex:f ex:d ?x . ex:e ex:d ?y FILTER(?x = ?y)" :select "?x")))
    (is (= 1 (length (sev-query g "ex:f ex:d ?x . ex:e ex:d ?y FILTER(?x < ?y)" :select "?x"))))
    (is (= 1 (length (sev-query g "ex:dbl ex:n ?x . ex:x ex:n ?y FILTER(?x = ?y)" :select "?x")))
        "0.1e0 = 0.1: the decimal 0.1 promoted to a double is the double 0.1")
    (is (equal '("1.23456789013") (sev-precision-strs "ex:e ex:d ?v" "((?v * 1) AS ?m)")))
    (is (equalp (list 0.1234567891d0 (sev-xsd "double"))
                (sev-num (first (first (sev-query g "ex:a ex:v ?v" :select "(xsd:double(?v) AS ?m)"))))))))

(test sparql-decimal-arithmetic-is-exact
  "+ - * / SUM AVG ABS ROUND and casts compute decimals exactly; a quotient
without a finite decimal expansion has 20 significant digits"
  (is (equal '("0.2469135781") (sev-precision-strs "?s ex:v ?v" "(SUM(?v) AS ?m)")))
  (is (equal '("0.12345678905") (sev-precision-strs "?s ex:v ?v" "(AVG(?v) AS ?m)")))
  (is (equal '("1.1234567891") (sev-precision-strs "ex:a ex:v ?v" "((?v + 1) AS ?m)")))
  (is (equal '("0.0000000001") (sev-precision-strs "ex:a ex:v ?a . ex:b ex:v ?b" "((?a - ?b) AS ?m)")))
  (is (equal '("0.2469135782") (sev-precision-strs "ex:a ex:v ?v" "((?v * 2.00) AS ?m)"))
      "an exact product keeps all its digits")
  (is (equal '("0.1234567891") (sev-precision-strs "ex:a ex:v ?v" "(ABS(0 - ?v) AS ?m)")))
  (is (equal '("0.1234567891") (sev-precision-strs "ex:a ex:v ?v" "(xsd:string(?v) AS ?m)")))
  (is (= 0 (ariadne::lit-val (first (first (sev-query (sev-precision-graph) "ex:h ex:h ?v"
                                                      :select "(ROUND(?v) AS ?m)")))))
      "ROUND(0.49999999999) is 0 (the single float is 0.5)")
  (is (= 1 (length (sev-query (sev-precision-graph)
                              "ex:x ex:n ?a . ex:y ex:n ?b . ex:z ex:n ?c FILTER(?a + ?b = ?c)" :select "?a"))))
  (is (= 1 (length (sev-query (sev-precision-graph)
                              "ex:a ex:v ?v FILTER((?v + 1) - 1 = ?v)" :select "?v")))
      "a computed decimal carries its exact value into the next operation")
  (is (equal '("0.33333333333333333333") (sev-precision-strs "" "((1 / 3) AS ?m)")))
  (is (equal '("0.66666666666666666667") (sev-precision-strs "" "((2 / 3) AS ?m)")))
  (is (equal '("0.0000033333333333333333333") (sev-precision-strs "" "((1 / 300000) AS ?m)")))
  (is (equal '("3333333.3333333333333") (sev-precision-strs "" "((10000000 / 3) AS ?m)"))))

(test sparql-computed-decimal-is-the-term-of-its-lexical-form
  "A computed decimal is the literal of its exact lexical form: 0.1 + 0.2
is the same term as 0.3 in data, and the exporters write the exact digits"
  (let ((g (sev-precision-graph)))
    (is (= 1 (length (sev-query g "ex:x ex:n ?a . ex:y ex:n ?b . ?s ex:n ?c FILTER(sameTerm(?a + ?b, ?c))" :select "?s"))))
    (is (= 1 (length (sev-query g "{ ex:x ex:n ?a . ex:y ex:n ?b BIND (?a + ?b AS ?c) } UNION { ex:z ex:n ?c }"
                                :select "DISTINCT ?c"))))
    (let ((out (make-graph :name "sev-precision-out")))
      (dolist (tr (sparql-via-algebra g "PREFIX ex: <http://example.org/>
CONSTRUCT { ex:r ex:sum ?c } WHERE { ex:a ex:v ?a . ex:b ex:v ?b BIND (?a + ?b AS ?c) }"))
        (apply #'add-triple out tr))
      (is (equal "<http://example.org/r> <http://example.org/sum> \"0.2469135781\"^^<http://www.w3.org/2001/XMLSchema#decimal> ."
                 (string-trim '(#\Newline) (export-ntriples out)))))))

(test sparql-numeric-lit-val-types-unchanged
  "LIT-VAL of imported and computed numbers keeps its Lisp type: a decimal
or double in data is a single float, a computed decimal a single float, a
computed double a double float"
  (let ((g (sev-precision-graph)))
    (flet ((obj (s p) (ariadne::lit-val (triple-object (first (get-triples g :subject (sev-iri s) :predicate (sev-iri p))))))
           (val (where select) (ariadne::lit-val (first (first (sev-query g where :select select))))))
      (is (typep (obj "a" "v") 'single-float))
      (is (typep (obj "f" "d") 'single-float))
      (is (typep (val "ex:a ex:v ?v" "((?v + 1) AS ?m)") 'single-float))
      (is (typep (val "?s ex:v ?v" "(SUM(?v) AS ?m)") 'single-float))
      (is (typep (val "ex:a ex:v ?v" "(ABS(?v) AS ?m)") 'single-float))
      (is (typep (val "ex:h ex:h ?v" "(ROUND(?v) AS ?m)") 'single-float))
      (is (typep (val "" "((1 / 3) AS ?m)") 'single-float))
      (is (typep (val "ex:f ex:d ?v" "((?v + 1) AS ?m)") 'double-float))
      (is (typep (val "" "((4 / 2) AS ?m)") 'integer) "an integer-valued decimal is an integer, as before"))))

(defun sev-special-graph ()
  "Doubles and floats written INF, +INF, -INF, NaN and beyond the float range."
  (let ((g (make-graph :name "sev-special")))
    (import-turtle g "@prefix ex: <http://example.org/> . @prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
ex:inf ex:d \"INF\"^^xsd:double . ex:pinf ex:d \"+INF\"^^xsd:double . ex:ninf ex:d \"-INF\"^^xsd:double .
ex:nan ex:d \"NaN\"^^xsd:double . ex:big ex:d \"1e400\"^^xsd:double . ex:nbig ex:d \"-1e400\"^^xsd:double .
ex:one ex:d \"1.0e0\"^^xsd:double . ex:max ex:d \"1.7976931348623157e308\"^^xsd:double .
ex:finf ex:f \"INF\"^^xsd:float . ex:fbig ex:f \"1e39\"^^xsd:float . ex:fnan ex:f \"NaN\"^^xsd:float .")
    g))

(defun sev-special-ask (where)
  "ASK { WHERE } on the INF / NaN graph, with ex: and xsd: predeclared."
  (sparql-via-algebra (sev-special-graph)
                      (format nil "PREFIX ex: <~A> PREFIX xsd: <~A> ASK { ~A }" *sev-ns* *sev-xsd* where)))

(test sparql-double-infinities-and-nan-compare
  "INF, +INF, -INF and NaN doubles and floats in data are the float
infinities and NaN (XSD 1.1 lexical space), a double beyond the double
range is an infinity of its sign; NaN equals nothing, itself included,
and every < > <= >= with NaN is false"
  (dolist (case '(("ex:inf ex:d ?x FILTER(?x > 1.0e308)" t)
                  ("ex:inf ex:d ?x . ex:max ex:d ?y FILTER(?x > ?y)" t)
                  ("ex:inf ex:d ?x . ex:pinf ex:d ?y FILTER(?x = ?y)" t)
                  ("ex:ninf ex:d ?x FILTER(?x < -1.0e308)" t)
                  ("ex:ninf ex:d ?x . ex:inf ex:d ?y FILTER(?x < ?y)" t)
                  ("ex:inf ex:d ?x FILTER(?x = ?x)" t)
                  ("ex:inf ex:d ?x FILTER(?x != 1)" t)
                  ("ex:nan ex:d ?x FILTER(?x = ?x)" nil)
                  ("ex:nan ex:d ?x FILTER(?x != ?x)" t)
                  ("ex:nan ex:d ?x . ex:fnan ex:f ?y FILTER(?x != ?y)" t)
                  ("ex:nan ex:d ?x FILTER(?x < 1)" nil)
                  ("ex:nan ex:d ?x FILTER(?x >= 1)" nil)
                  ("ex:nan ex:d ?x FILTER(!(?x < 1))" t)
                  ("ex:nan ex:d ?x FILTER(!(?x >= 1))" t)
                  ("ex:big ex:d ?x . ex:max ex:d ?y FILTER(?x > ?y)" t)
                  ("ex:big ex:d ?x . ex:inf ex:d ?y FILTER(?x = ?y)" t)
                  ("ex:nbig ex:d ?x . ex:ninf ex:d ?y FILTER(?x = ?y)" t)
                  ("ex:finf ex:f ?x . ex:inf ex:d ?y FILTER(?x = ?y)" t)
                  ("ex:fbig ex:f ?x . ex:finf ex:f ?y FILTER(?x = ?y)" t)
                  ("ex:inf ex:d ?x FILTER(isNumeric(?x))" t)
                  ("ex:nan ex:d ?x FILTER(isNumeric(?x))" t)
                  ("ex:inf ex:d ?x FILTER(?x)" t)
                  ("ex:nan ex:d ?x FILTER(!?x)" t)))
    (is (eq (second case) (sev-special-ask (first case))) "ASK { ~A }" (first case))))

(test sparql-double-infinities-and-nan-compute
  "Arithmetic, functions, casts, ORDER BY and MIN / MAX compute with INF,
-INF and NaN as IEEE 754 floats; a computed infinity or NaN has the
lexical form INF, -INF or NaN"
  (let ((g (sev-special-graph)))
    (flet ((strs (where select)
             (mapcar (lambda (row) (ariadne::sparql-lexical-form (first row)))
                     (sev-query g where :select select))))
      (is (equal '("INF") (strs "ex:inf ex:d ?x" "(STR(?x + 1) AS ?m)")))
      (is (equal '("NaN") (strs "ex:inf ex:d ?x" "(STR(?x - ?x) AS ?m)")))
      (is (equal '("NaN") (strs "ex:nan ex:d ?x" "(STR(?x * 0) AS ?m)")))
      (is (equal '("-INF") (strs "ex:big ex:d ?x" "(STR(-?x) AS ?m)")))
      (is (equal '("INF") (strs "ex:max ex:d ?x" "(STR(?x * 2) AS ?m)")))
      (is (equal '("INF") (strs "ex:ninf ex:d ?x" "(STR(ABS(?x)) AS ?m)")))
      (dolist (case '(("inf" "INF") ("ninf" "-INF") ("nan" "NaN")))
        (is (equal (list (second case))
                   (strs (format nil "ex:~A ex:d ?x" (first case)) "(STR(ROUND(?x)) AS ?m)"))
            "ROUND of ~A" (first case)))
      (is (equal '("INF") (strs "" "(STR(1.0e0 / 0) AS ?m)")))
      (is (equal '("INF") (strs "ex:big ex:d ?x" "(STR(xsd:double(STR(?x))) AS ?m)")))
      (is (equal '("INF") (strs "ex:big ex:d ?x" "(xsd:string(?x + 0) AS ?m)")))
      (is (equal '((nil)) (sev-query g "ex:inf ex:d ?x" :select "(xsd:integer(?x) AS ?m)"))
          "INF can't be cast to an integer")
      (is (equal '("INF")
                 (strs "?s ex:d ?x FILTER(?s IN (ex:inf, ex:pinf, ex:big, ex:one))" "(STR(SUM(?x)) AS ?m)")))
      (is (equal '("NaN") (strs "?s ex:d ?x FILTER(?s IN (ex:inf, ex:ninf))" "(STR(SUM(?x)) AS ?m)"))
          "INF + -INF is NaN")
      (is (equal '("-INF") (strs "?s ex:d ?x FILTER(?s IN (ex:inf, ex:one, ex:ninf))" "(STR(MIN(?x)) AS ?m)")))
      (is (equal '("INF") (strs "?s ex:d ?x FILTER(?s IN (ex:inf, ex:one, ex:ninf))" "(STR(MAX(?x)) AS ?m)")))
      (let ((order (mapcar (lambda (row) (sev-local (first row)))
                           (sparql-via-algebra
                            g (format nil "PREFIX ex: <~A> SELECT ?s WHERE { ?s ex:d ?x } ORDER BY ?x"
                                      *sev-ns*)))))
        ;; -INF and -1e400 are equal, as are INF, +INF and 1e400
        (is (equal "nan" (first order)) "ORDER BY: NaN first, got ~S" order)
        (is (null (set-exclusive-or '("ninf" "nbig") (subseq order 1 3) :test #'equal)) "got ~S" order)
        (is (equal '("one" "max") (subseq order 3 5)) "got ~S" order)
        (is (null (set-exclusive-or '("inf" "pinf" "big") (subseq order 5) :test #'equal))
            "got ~S" order)))))

(test sparql-double-special-values-lit-val-unchanged
  "LIT-VAL of INF, NaN and 1e400 doubles in data is still the string it
was written with; STR and DATATYPE are unchanged"
  (let ((g (sev-special-graph)))
    (flet ((obj (s p) (ariadne::lit-val (triple-object (first (get-triples g :subject (sev-iri s) :predicate (sev-iri p)))))))
      (is (equal "INF" (obj "inf" "d")))
      (is (equal "+INF" (obj "pinf" "d")))
      (is (equal "-INF" (obj "ninf" "d")))
      (is (equal "NaN" (obj "nan" "d")))
      (is (equal "1e400" (obj "big" "d")))
      (is (equal "INF" (obj "finf" "f"))))
    (let ((row (first (sev-query g "ex:big ex:d ?x" :select "(STR(?x) AS ?s) (DATATYPE(?x) AS ?t)"))))
      (is (equal "1e400" (ariadne::lit-val (first row))))
      (is (equal (sev-xsd "double") (second row))))))

(test sparql-promotion-beyond-float-range
  "An integer or decimal beyond the float range that is compared or
computed with an xsd:float or xsd:double is promoted to that type first,
which gives an infinity of its sign (XPath numeric type promotion): it
is greater than 1, equal to INF, and times 1 is INF. MAX keeps the
integer. Before, the promotion signalled an overflow, so the FILTER was
false and the value unbound"
  (let ((g (make-graph :name "sev-promote"))
        (big "1000000000000000000000000000000000000000000")
        (huge (format nil "1~A" (make-string 400 :initial-element #\0))))
    (flet ((ask (filter)
             (sparql-via-algebra g (format nil "PREFIX xsd: <~A> ASK { FILTER(~A) }" *sev-xsd* filter)))
           (str (expr)
             (ariadne::lit-val
              (first (first (sev-query g "" :select (format nil "(STR(~A) AS ?m)" expr)))))))
      (dolist (case `((,(format nil "~A > \"1\"^^xsd:float" big) t)
                      (,(format nil "-~A < \"1\"^^xsd:float" big) t)
                      (,(format nil "~A.0 > \"1\"^^xsd:float" big) t)
                      (,(format nil "~A = \"INF\"^^xsd:float" big) t)
                      (,(format nil "~A < \"1e300\"^^xsd:double" big) t)
                      (,(format nil "~A > \"1\"^^xsd:double" huge) t)
                      (,(format nil "-~A = \"-INF\"^^xsd:double" huge) t)))
        (is (eq (second case) (ask (first case))) "FILTER(~A)" (first case)))
      (is (equal "INF" (str (format nil "~A * \"1\"^^<~A>" big (sev-xsd "float")))))
      (is (equal "-INF" (str (format nil "-~A + \"1\"^^<~A>" huge (sev-xsd "double")))))
      (is (equal (list (parse-integer big))
                 (mapcar #'ariadne::lit-val
                         (first (sev-query g (format nil "VALUES ?v { ~A \"1\"^^<~A> }" big (sev-xsd "float"))
                                           :select "(MAX(?v) AS ?m)"))))))))

(test sparql-large-computed-decimal
  "A computed non-integer xsd:decimal too large for a single float is held
as a double float, as the importers store such a decimal, with its exact
lexical form. Before, the expression was unbound"
  (let* ((g (make-graph :name "sev-bigdec"))
         (lexical "100000000000000000000000000000000000000000.5")
         (m (first (first (sev-query g "" :select (format nil "((~A + 0) AS ?m)" lexical))))))
    (is (ariadne::rdf-literal-p m))
    (is (typep (ariadne::lit-val m) 'double-float))
    (is (equal (sev-xsd "decimal") (ariadne::rdf-literal-datatype m)))
    (is (equal lexical (ariadne::literal-lexical-form m)))
    (is (equal `((,lexical))
               (mapcar (lambda (r) (mapcar #'ariadne::lit-val r))
                       (sev-query g "" :select (format nil "(STR(~A * 1.0) AS ?m)" lexical)))))
    (is (eq t (sparql-via-algebra g (format nil "ASK { FILTER(~A + 0 > ~A) }" lexical
                                            "100000000000000000000000000000000000000000.25"))))))

(test sparql-exact-value-read-once
  "The exact value of an xsd:decimal or xsd:double literal is read from
its lexical form once and kept in the literal, so ORDER BY and aggregates
don't parse it again for every comparison; the kept value is the exact
one"
  (let ((g (make-graph :name "sev-exact-once")))
    (import-turtle g (format nil "@prefix ex: <~A> . @prefix xsd: <~A> .
ex:a ex:d 918273.6450192837 . ex:b ex:d 918274.000000000000000000001 .
ex:a ex:f \"0.3172839506e0\"^^xsd:double . ex:b ex:f \"4.7515e5\"^^xsd:double ."
                             *sev-ns* *sev-xsd*))
    (flet ((objects (p) (mapcar #'triple-object (get-triples g :predicate (sev-iri p)))))
      ;; Values no other test uses, as literals are interned
      (is (every (lambda (o) (null (ariadne::rdf-literal-exact o))) (append (objects "d") (objects "f"))))
      (is (equal '("a" "b")
                 (mapcar (lambda (r) (sev-local (first r)))
                         (sparql-via-algebra
                          g (format nil "PREFIX ex: <~A> SELECT ?s WHERE { ?s ex:d ?v } ORDER BY ?v"
                                    *sev-ns*)))))
      (sev-query g "?s ex:f ?v" :select "(SUM(?v) AS ?m)")
      (is (equal '(9182736450192837/10000000000 918274000000000000000000001/1000000000000000000000)
                 (sort (mapcar #'ariadne::rdf-literal-exact (objects "d")) #'<)))
      (is (equal '(0.3172839506d0 475150.0d0)
                 (sort (mapcar #'ariadne::rdf-literal-exact (objects "f")) #'<))))))

(defun sev-rounding-graph ()
  "Decimals, a double and a float with nine integer digits."
  (let ((g (make-graph :name "sev-rounding")))
    (import-turtle g (format nil "@prefix ex: <~A> . @prefix xsd: <~A> .
ex:a ex:d 123456789.5 . ex:c ex:d -123456789.25 . ex:e ex:d 10000000.5 . ex:t ex:d 2.5 .
ex:b ex:f \"123456789.4\"^^xsd:double . ex:g ex:g \"123456789.5\"^^xsd:float .
ex:finf ex:g \"INF\"^^xsd:float ."
                             *sev-ns* *sev-xsd*))
    (add-triple g (sev-iri "bare") (sev-iri "f") 123456789.4d0)
    g))

(test sparql-rounding-integer-results-exact
  "ROUND, CEIL, FLOOR and ABS of a decimal or double held as a single
float give the exact integer: a decimal result without an exponent, a
double result in the double's canonical form, which later operations
and the exporters use. Before, the result was stored as a single float
without a lexical form: FLOOR(123456789.5) was 1.2345679e8 (the float
123456792) and not equal to 123456789. A result the float writes exactly
keeps its form (ROUND(2.5) is 3.0), the value keeps its Lisp type, an
xsd:float result is the float, and INF is its own result"
  (let ((g (sev-rounding-graph)))
    (flet ((row (s p expr)
             (first (sev-query g (format nil "ex:~A ex:~A ?v" s p)
                               :select (format nil "(STR(~A) AS ?x) (DATATYPE(~A) AS ?t) (~A AS ?m)"
                                               expr expr expr))))
           (ask (where) (sparql-via-algebra g (format nil "PREFIX ex: <~A> ASK { ~A }" *sev-ns* where))))
      (dolist (case `(("a" "d" "FLOOR(?v)" "123456789" "decimal")
                      ("a" "d" "ROUND(?v)" "123456790" "decimal")
                      ("c" "d" "CEIL(?v)" "-123456789" "decimal")
                      ("c" "d" "ABS(?v)" "123456789.25" "decimal")
                      ("c" "d" "ABS(FLOOR(?v))" "123456790" "decimal")
                      ("e" "d" "FLOOR(?v)" "10000000" "decimal")
                      ("t" "d" "ROUND(?v)" "3.0" "decimal")
                      ("b" "f" "ROUND(?v)" "1.23456789e8" "double")
                      ("b" "f" "CEIL(-?v)" "-1.23456789e8" "double")
                      ("bare" "f" "ROUND(?v)" "1.23456789e8" "double")
                      ("finf" "g" "ROUND(?v)" "INF" "float")))
        (destructuring-bind (s p expr str dt) case
          (let ((r (row s p expr)))
            (is (equal str (ariadne::lit-val (first r))) "STR(~A) of ex:~A" expr s)
            (is (equal (sev-xsd dt) (ariadne::lit-val (second r))) "DATATYPE(~A) of ex:~A" expr s))))
      (is (typep (ariadne::lit-val (third (row "a" "d" "FLOOR(?v)"))) 'single-float)
          "a decimal result is still a single float")
      (is (equal (list (sev-xsd "float") nil)
                 (let ((m (third (row "g" "g" "ROUND(?v)"))))
                   (list (ariadne::rdf-literal-datatype m) (ariadne::rdf-literal-lexical m))))
          "an xsd:float result is the float, without a lexical form")
      (is (equal "123456789"
                 (ariadne::lit-val (first (first (sev-query g "" :select "(STR(ABS(-123456789.0)) AS ?x)"))))))
      (dolist (where '("ex:a ex:d ?v FILTER(FLOOR(?v) = 123456789)"
                       "ex:a ex:d ?v FILTER(ROUND(?v) = 123456790)"
                       "ex:c ex:d ?v FILTER(CEIL(?v) = -123456789)"
                       "ex:b ex:f ?v FILTER(ROUND(?v) = 123456789)"
                       "ex:a ex:d ?v FILTER(FLOOR(?v) + 1 = 123456790)"))
        (is (eq t (ask where)) "ASK { ~A }" where))
      (is (null (ask "ex:a ex:d ?v FILTER(FLOOR(?v) = 123456792)")))
      (let ((out (make-graph :name "sev-rounding-out")))
        (dolist (tr (sparql-via-algebra g (format nil "PREFIX ex: <~A>
CONSTRUCT { ex:r ex:p ?m } WHERE { ex:a ex:d ?v BIND (FLOOR(?v) AS ?m) }" *sev-ns*)))
          (apply #'add-triple out tr))
        (is (equal (format nil "<~Ar> <~Ap> \"123456789\"^^<~A> ." *sev-ns* *sev-ns* (sev-xsd "decimal"))
                   (string-trim '(#\Newline) (export-ntriples out))))))))

(test sparql-cast-beyond-float-range
  "xsd:float and xsd:double of a number beyond the float type's range are
an infinity of its sign, as XPath casting rounds; before, the cast had no
value. Values inside the range are unchanged"
  (let ((g (make-graph :name "sev-cast-range"))
        (big "1000000000000000000000000000000000000000000")
        (huge (format nil "1~A" (make-string 400 :initial-element #\0))))
    (dolist (case `((,(format nil "xsd:float(~A)" big) "INF" "float")
                    (,(format nil "xsd:float(-~A)" big) "-INF" "float")
                    (,(format nil "xsd:float(~A.5)" big) "INF" "float")
                    ("xsd:float(\"1e300\"^^xsd:double)" "INF" "float")
                    ("xsd:float(\"-1e300\"^^xsd:double)" "-INF" "float")
                    ("xsd:float(\"1e300\"^^xsd:double * 1)" "INF" "float")
                    (,(format nil "xsd:double(~A)" huge) "INF" "double")
                    (,(format nil "xsd:double(-~A)" huge) "-INF" "double")
                    ("xsd:float(1.5)" "1.5" "float")
                    ("xsd:float(\"1e30\"^^xsd:double)" "1.0e30" "float")
                    ("xsd:double(12)" "12.0" "double")))
      (destructuring-bind (expr str dt) case
        (let ((r (first (sparql-via-algebra
                         g (format nil "PREFIX xsd: <~A> SELECT (STR(~A) AS ?x) (DATATYPE(~A) AS ?t) {}"
                                   *sev-xsd* expr expr)))))
          (is (equal (list str (sev-xsd dt)) (mapcar #'ariadne::lit-val r)) "~A" expr))))))

(test sparql-substr-infinite-and-nan-arguments
  "SUBSTR with an INF, -INF or NaN start or length follows fn:substring:
the characters at positions p with round(start) <= p < round(start) +
round(length), where a comparison with NaN is false and -INF + INF is
NaN. Before, these arguments signalled an error, so SUBSTR had no value.
The language tag is kept"
  (let ((g (make-graph :name "sev-substr")))
    (dolist (case '(("\"abc\", \"NaN\"^^xsd:double" "")
                    ("\"abc\", 1, \"INF\"^^xsd:double" "abc")
                    ("\"abc\", 2, \"INF\"^^xsd:float" "bc")
                    ("\"abc\", \"-INF\"^^xsd:double, \"INF\"^^xsd:double" "")
                    ("\"abc\", \"-INF\"^^xsd:double" "abc")
                    ("\"abc\", \"-INF\"^^xsd:double, 3" "")
                    ("\"abc\", \"INF\"^^xsd:double" "")
                    ("\"abc\", 2, \"NaN\"^^xsd:double" "")
                    ("\"abc\", 2, \"-INF\"^^xsd:double" "")
                    ("\"abc\", 0, 2" "a")
                    ("\"abc\", 1.5, 1.4" "b")
                    ("\"abc\", 2" "bc")))
      (let ((m (first (first (sparql-via-algebra
                              g (format nil "PREFIX xsd: <~A> SELECT (SUBSTR(~A) AS ?m) {}"
                                        *sev-xsd* (first case)))))))
        (is (equal (list (second case) (sev-xsd "string"))
                   (and m (list (ariadne::lit-val m) (ariadne::rdf-literal-datatype m))))
            "SUBSTR(~A)" (first case))))
    (let ((m (first (first (sparql-via-algebra
                            g (format nil "PREFIX xsd: <~A> SELECT (SUBSTR(\"abc\"@en, 2, \"INF\"^^xsd:double) AS ?m) {}"
                                      *sev-xsd*))))))
      (is (equal '("bc" "en") (and m (list (ariadne::lit-val m) (ariadne::rdf-literal-language m))))))))

(test sparql-decimal-beyond-double-range
  "A computed non-integer xsd:decimal beyond the double range is held as
its exact lexical form, as the importers keep such a decimal, and a
decimal like that in data is a number: it compares, computes and
rounds exactly, and the same value computed and in data is the same
term. Before, the computed decimal was unbound and the one in data was
not numeric. An integer-derived literal, which the importers also keep
as a string, is numeric for isNumeric and ABS (before: false, no value)"
  (let* ((e200 (format nil "1~A" (make-string 200 :initial-element #\0)))
         (e400 (format nil "1~A" (make-string 400 :initial-element #\0)))
         ;; (10^200 + 0.5)^2 = 10^400 + 10^200 + 0.25
         (square (format nil "1~A1~A.25" (make-string 199 :initial-element #\0)
                         (make-string 200 :initial-element #\0)))
         (g (make-graph :name "sev-bigdec-string")))
    (import-turtle g (format nil "@prefix ex: <~A> . ex:big ex:d ~A.5 ." *sev-ns* e400))
    (flet ((value (select &optional (where ""))
             (first (first (sev-query g where :select (format nil "(~A AS ?m)" select))))))
      (let ((m (value (format nil "(~A.5 * ~A.5)" e200 e200))))
        (is (ariadne::rdf-literal-p m))
        (is (equal (sev-xsd "decimal") (and m (ariadne::rdf-literal-datatype m))))
        (is (equal square (ariadne::lit-val m)) "the value is the lexical form, as imported")
        (is (equal square (and m (ariadne::literal-lexical-form m)))))
      (is (equal (format nil "~A.25" e200)
                 (ariadne::lit-val (value (format nil "STR(~A.5 * ~A.5 - ~A)" e200 e200 e400)))))
      (is (eq t (sparql-via-algebra g (format nil "ASK { FILTER(~A.5 * ~A.5 > ~A) }" e200 e200 e400))))
      (let ((data (triple-object (first (get-triples g :subject (sev-iri "big"))))))
        (is (equal (format nil "~A.5" e400) (ariadne::lit-val data)) "LIT-VAL in data unchanged")
        (is (eq data (value "(?v + 0)" "ex:big ex:d ?v")) "computed and data value are one term"))
      (is (equal (format nil "~A1" (subseq e400 0 400))
                 (ariadne::lit-val (value "STR(ROUND(?v))" "ex:big ex:d ?v"))))
      (is (equal '(t) (mapcar #'ariadne::lit-val (first (sev-query g "ex:big ex:d ?v" :select "(isNumeric(?v) AS ?m)")))))
      (is (eq t (sparql-via-algebra g (format nil "PREFIX ex: <~A> ASK { ex:big ex:d ?v FILTER(?v > 1) }" *sev-ns*))))
      (is (equal '(t) (mapcar #'ariadne::lit-val
                              (first (sparql-via-algebra
                                      g (format nil "SELECT (isNumeric(\"12\"^^<~A>) AS ?m) {}" (sev-xsd "short"))))))
          "an integer-derived literal kept as a string is numeric")
      (is (equal (list 12 (sev-xsd "integer"))
                 (let ((m (first (first (sparql-via-algebra
                                         g (format nil "SELECT (ABS(\"-12\"^^<~A>) AS ?m) {}" (sev-xsd "short")))))))
                   (and m (list (ariadne::lit-val m) (ariadne::rdf-literal-datatype m)))))
          "ABS of an xsd:short is the xsd:integer 12, as XPath gives the base type"))))

;;; ==========================================================================
;;; Evaluation cost. Each test counts the triple lookups (GET-TRIPLES calls)
;;; one query makes, which is deterministic, unlike time. The limits are
;;; several times the current count; before the fixes the counts grew with
;;; the square of the graph size (at N = 100: thousands to tens of
;;; thousands of lookups for one or two result rows).
;;; (2026-12-29-filter-after-join, 2026-12-30-pushdown-splits-bgp)
;;; ==========================================================================

(defclass sev-counting-graph (ariadne::graph)
  ((lookups :initform 0 :accessor sev-lookups))
  (:documentation "A graph that counts GET-TRIPLES calls."))

(defmethod get-triples :around ((g sev-counting-graph) &key subject predicate object)
  (declare (ignore subject predicate object))
  (incf (sev-lookups g))
  (call-next-method))

(defun sev-chain-graph (n)
  "N nodes ex:cI with ex:name \"nI\", chained by ex:next."
  (let ((g (make-instance 'sev-counting-graph :name "sev-chain")))
    (dotimes (i n)
      (sev-add g (format nil "c~D" i) "name" (intern-literal (format nil "n~D" i) +xsd-string+))
      (when (> i 0)
        (sev-add g (format nil "c~D" (1- i)) "next" (format nil "c~D" i))))
    g))

(defun sev-family-graph (n)
  "N parents ex:pI, each with children ex:pI-a and ex:pI-b; each child has
ex:index and ex:sym. Only ex:p0 is ex:kind ex:Wanted."
  (let ((g (make-instance 'sev-counting-graph :name "sev-family")))
    (sev-add g "p0" "kind" "Wanted")
    (dotimes (i n)
      (let ((p (format nil "p~D" i)))
        (loop for suffix in '("a" "b")
              for idx from 1
              for c = (format nil "~A-~A" p suffix)
              do (sev-add g p "child" c)
                 (sev-add g c "index" (intern-literal idx +xsd-integer+))
                 (sev-add g c "sym" (if (= idx 1) "KEY" "OTHER")))))
    g))

(defun sev-count-lookups (g where &key (select "?a"))
  "Run the query on counting graph G; return (values row-count lookups)."
  (setf (sev-lookups g) 0)
  (let ((rows (sev-query g where :select select)))
    (values (length rows) (sev-lookups g))))

(defmacro sev-is-cheap (form max-lookups expected-rows)
  `(multiple-value-bind (rows lookups) ,form
     (is (= ,expected-rows rows))
     (is (<= lookups ,max-lookups)
         "~D triple lookups, limit ~D" lookups ,max-lookups)))

(test cost-filter-applied-before-cross-join
  "Two independent filtered patterns are filtered before they are joined"
  (sev-is-cheap (sev-count-lookups (sev-chain-graph 100)
                                   "?a ex:name ?x . FILTER(?x = \"n0\") ?b ex:name ?y . FILTER(?y = \"n1\")")
                10 1))

(test cost-plus-path-from-bound-start
  "?a ex:next+ ?z with ?a bound by an earlier pattern walks from ?a only"
  (sev-is-cheap (sev-count-lookups (sev-chain-graph 100)
                                   "?a ex:name \"n0\" . ?a ex:next+ ?z . ?z ex:name \"n3\"")
                500 1))

(test cost-star-path-from-bound-start
  "?a ex:next* ?z with ?a bound by an earlier pattern walks from ?a only"
  (sev-is-cheap (sev-count-lookups (sev-chain-graph 100)
                                   "?a ex:name \"n0\" . ?a ex:next* ?z . ?z ex:name \"n3\"")
                500 1))

(test cost-path-after-empty-pattern
  "A path after a pattern with no solutions is not evaluated"
  (sev-is-cheap (sev-count-lookups (sev-chain-graph 100)
                                   "?a ex:name \"none\" . ?a ex:next+ ?z . ?z ex:name \"n3\"")
                10 0))

(test cost-filter-does-not-split-bgp
  "A FILTER on a variable bound in the middle of a chain of patterns does
not split the chain into separately evaluated parts"
  (dolist (filter-place '(:middle :end))
    (sev-is-cheap (sev-count-lookups
                   (sev-family-graph 100)
                   (format nil "?p ex:kind ex:Wanted . ?p ex:child ?k . ?k ex:sym ?ks ; ex:index ?ki . ~A ?p ex:child ?v . ?v ex:index ?vi . ~A"
                           (if (eq filter-place :middle) "FILTER(?ks IN (ex:KEY))" "")
                           (if (eq filter-place :end) "FILTER(?ks IN (ex:KEY))" ""))
                   :select "?p ?v")
                  100 2)))

;;; ==========================================================================
;;; FILTER (NOT) EXISTS is evaluated once per distinct value of the
;;; variables in its group, not once per row (2026-12-30-exists-per-row)
;;; ==========================================================================

(defun sev-parent-graph (n &key (class 'sev-counting-graph))
  "One parent ex:p of type ex:P with N items ex:cI, chained by ex:child
from ex:p, so ex:p ex:child+ reaches all of them."
  (let ((g (make-instance class :name "sev-parent")))
    (sev-add g "p" "type" "P")
    (dotimes (i n)
      (let ((c (format nil "c~D" i)))
        (sev-add g "p" "item" c)
        (sev-add g (if (zerop i) "p" (format nil "c~D" (1- i))) "child" c)))
    g))

(test cost-exists-once-per-distinct-binding
  "A NOT EXISTS that only depends on ?p is evaluated once, not once per
?i row, wherever it is written in the group"
  (dolist (where '("?p ex:type ex:P . FILTER NOT EXISTS { ?p ex:child+ ?x . ?x ex:type ex:Absent } ?p ex:item ?i ."
                   "?p ex:type ex:P . ?p ex:item ?i . FILTER NOT EXISTS { ?p ex:child+ ?x . ?x ex:type ex:Absent }"))
    (sev-is-cheap (sev-count-lookups (sev-parent-graph 100) where :select "?i")
                  500 100)))

(test exists-depending-on-row-variable-still-per-row
  "An EXISTS that uses a variable that differs per row gives a result per row"
  (let ((g (make-graph :name "sev-exists-per-row")))
    (dolist (i '("i1" "i2" "i3")) (sev-add g "p" "item" i))
    (sev-add g "i2" "tag" "t")
    (is (equal '(("i2")) (sev-rows g "ex:p ex:item ?i . FILTER EXISTS { ?i ex:tag ?t }" :select "?i")))
    (is (equal '(("i1") ("i3")) (sev-rows g "ex:p ex:item ?i . FILTER NOT EXISTS { ?i ex:tag ?t }" :select "?i")))
    (is (equal '(("i1") ("i3"))
               (sev-rows g "ex:p ex:item ?i . FILTER EXISTS { ex:p ex:item ?j . FILTER(?j != ?i) . FILTER NOT EXISTS { ?i ex:tag ?t } }"
                         :select "?i")))))

(test exists-with-rand-not-cached
  "An EXISTS whose group calls RAND() is evaluated per row: on 200 rows
with RAND() < 0.5, some rows pass and some don't (chance of a false
failure: about 2^-199)"
  (let ((g (make-graph :name "sev-rand")))
    (dotimes (i 200) (sev-add g "p" "item" (format nil "i~D" i)))
    (let ((n (length (sev-query g "ex:p ex:item ?i . FILTER EXISTS { ex:p ex:item ex:i0 FILTER(RAND() < 0.5) }"
                                :select "?i"))))
      (is (< 0 n 200) "~D of 200 rows passed" n))))

;;; ==========================================================================
;;; ORDER BY: several conditions, ASC / DESC, expressions, term kinds
;;; (it used to sort on the first token after ORDER BY only, and compared
;;; keys as printed strings)
;;; ==========================================================================

(defun sev-order-graph ()
  (let ((g (make-graph :name "sev-order")))
    (import-turtle g "@prefix ex: <http://example.org/> .
ex:r1 ex:a 1 ; ex:b \"x\" ; ex:s \"ccc\" .
ex:r2 ex:a 2 ; ex:b \"y\" ; ex:s \"a\" .
ex:r3 ex:a 1 ; ex:b \"z\" ; ex:s \"bb\" .
ex:r4 ex:a 10 ; ex:b \"w\" ; ex:s \"dddd\" .")
    g))

(defun sev-ordered (g where order &key (select "?r") (fn #'sparql-via-algebra) (after ""))
  "Rows of SELECT SELECT WHERE { WHERE } ORDER BY ORDER, in result order, with local names."
  (mapcar (lambda (row) (mapcar #'sev-local row))
          (funcall fn g (format nil "PREFIX ex: <~A> SELECT ~A WHERE { ~A } ORDER BY ~A ~A"
                                *sev-ns* select where order after))))

(test order-by-numbers-not-as-strings
  "Numeric keys sort by value (2 before 10), in both directions"
  (let ((g (sev-order-graph)))
    (is (equal '(("r2") ("r4"))
               (sev-ordered g "?r ex:a ?a FILTER(?a > 1)" "?a")))
    (is (equal '(("r4") ("r2"))
               (sev-ordered g "?r ex:a ?a FILTER(?a > 1)" "DESC(?a)")))))

(test order-by-several-conditions
  "Later conditions break ties of earlier ones, each with its own direction"
  (let ((g (sev-order-graph)))
    (is (equal '(("r3") ("r1") ("r2") ("r4"))
               (sev-ordered g "?r ex:a ?a ; ex:b ?b" "?a DESC(?b)")))
    (is (equal '(("r1") ("r3") ("r2") ("r4"))
               (sev-ordered g "?r ex:a ?a ; ex:b ?b" "ASC(?a) ?b")))
    (is (equal '(("r4") ("r2") ("r1") ("r3"))
               (sev-ordered g "?r ex:a ?a ; ex:b ?b" "DESC(?a) ASC(?b)")))))

(test order-by-expression
  "A condition can be a function call or a bracketted expression"
  (let ((g (sev-order-graph)))
    (is (equal '(("r2") ("r3") ("r1") ("r4"))
               (sev-ordered g "?r ex:s ?s" "STRLEN(?s)")))
    (is (equal '(("r4") ("r1") ("r3") ("r2"))
               (sev-ordered g "?r ex:s ?s" "(-STRLEN(?s))")))
    (is (equal '(("r4") ("r1") ("r3") ("r2"))
               (sev-ordered g "?r ex:s ?s" "DESC(STRLEN(?s))")))))

(test order-by-then-limit-offset
  "LIMIT and OFFSET after several conditions apply to the sorted sequence"
  (let ((g (sev-order-graph)))
    (is (equal '(("r1") ("r2"))
               (sev-ordered g "?r ex:a ?a ; ex:b ?b" "?a DESC(?b)" :after "LIMIT 2 OFFSET 1")))))

(test order-by-term-kinds
  "Unbound sorts first, then blank nodes, IRIs, literals (15.1)"
  (let ((g (make-graph :name "sev-order-kinds")))
    (import-turtle g "@prefix ex: <http://example.org/> .
ex:k1 ex:v \"lit\" . ex:k2 ex:v ex:iri . ex:k3 ex:v _:b . ex:k4 ex:w 1 .")
    (let ((rows (sev-ordered g "?k ?p ?any OPTIONAL { ?k ex:v ?v }" "?v" :select "?k")))
      (is (equal '(("k4") ("k3") ("k2") ("k1")) rows)))
    (let ((rows (sev-ordered g "?k ?p ?any OPTIONAL { ?k ex:v ?v }" "DESC(?v)" :select "?k")))
      (is (equal '(("k1") ("k2") ("k3") ("k4")) rows)))))

(test order-by-through-sparql
  "ariadne:sparql gives the same order (single variable and several conditions)"
  (let ((g (sev-order-graph)))
    (is (equal '(("r1") ("r3") ("r2") ("r4"))
               (sev-ordered g "?r ex:a ?a ; ex:b ?b" "?a ?b" :fn #'sparql)))
    (is (equal '(("r4") ("r2") ("r3") ("r1"))
               (sev-ordered g "?r ex:a ?a ; ex:b ?b" "DESC(?a) DESC(?b)" :fn #'sparql)))))

(test order-by-invalid-condition
  "ORDER BY without a valid condition is a syntax error"
  (signals error (sparql-via-algebra (sev-order-graph) "SELECT ?r WHERE { ?r ?p ?o } ORDER BY"))
  (signals error (sparql-via-algebra (sev-order-graph) "SELECT ?r WHERE { ?r ?p ?o } ORDER BY LIMIT 1")))

(test sparql-minus-operator
  "Binary and unary minus parse with or without spaces (a '-' not
followed by a digit used to be a syntax error, and 3-1 gave no value)"
  (dolist (case '(("3 - 1" 2) ("3-1" 2) ("3 -1" 2) ("10 - 2 - 3" 5) ("- 1" -1) ("-(1 + 2)" -3)
                  ("-STRLEN(\"ab\")" -2) ("2 * -3" -6) ("+5" 5) ("-1" -1)))
    (let ((v (sev-value (first case))))
      (is (eql (second case) (ariadne::lit-val v))
          "~A gave ~S, expected ~A" (first case) v (second case))))
  (let ((g (make-graph :name "sev-minus")))
    (is (= 1 (ariadne::lit-val (sev-value "?x-1" "BIND(2 AS ?x)" g))) "?x-1 is ?x - 1")
    (is (= -2 (ariadne::lit-val (sev-value "-?x" "BIND(2 AS ?x)" g))))
    (is (equal '((1)) (mapcar (lambda (r) (mapcar #'ariadne::lit-val r))
                              (sev-query g "BIND(2 AS ?x) FILTER(-?x < 0) BIND(1 AS ?v)" :select "?v"))))))

;;; ==========================================================================
;;; SPARQL 1.0 syntax and datasets (W3C sparql10 suite)
;;; ==========================================================================

(defun sev-basic-graph ()
  (let ((g (make-graph :name "sev-basic")))
    (import-turtle g "@prefix ex: <http://example.org/> .
ex:x ex:n 123.0 ; ex:i 5 ; ex:l ( 1 ) ; ex:p ex:y .
ex:x ex:q ex:z .")
    g))

(test sparql-dollar-variables
  "$x and ?x are the same variable"
  (let ((g (sev-basic-graph)))
    (is (equal '(("y")) (sev-rows g "ex:x ex:p $v" :select "?v")))
    (is (equal '(("y")) (sev-rows g "ex:x ex:p ?v" :select "$v")))))

(test sparql-dot-after-group
  "A '.' may follow OPTIONAL { }, a { } group, FILTER and BIND"
  (let ((g (sev-basic-graph)))
    (is (equal '(("y" "z"))
               (sev-rows g "ex:x ex:p ?a . OPTIONAL { ex:x ex:q ?b } ." :select "?a ?b")))
    (is (equal '(("y" "z"))
               (sev-rows g "{ ex:x ex:p ?a } . ex:x ex:q ?b ." :select "?a ?b")))
    (is (equal '(("y"))
               (sev-rows g "ex:x ex:p ?a . FILTER(BOUND(?a)) . BIND(1 AS ?one) ." :select "?a")))))

(test sparql-number-tokens
  "123.0. is 123.0 then '.'; +5 in a pattern is a number (the literal
written +5, another term than 5); numbers in a collection match typed
literals"
  (let ((g (sev-basic-graph)))
    (import-turtle g "@prefix ex: <http://example.org/> . ex:x ex:i5 +5 .")
    (is (equal '(("x")) (sev-rows g "?s ex:n 123.0." :select "?s")))
    (is (equal '(("x")) (sev-rows g "?s ex:i5 +5" :select "?s")))
    (is (null (sev-rows g "?s ex:i +5" :select "?s")))
    (is (equal '(("x")) (sev-rows g "?s ex:i ?v FILTER(?v = +5)" :select "?s")))
    (is (equal '(("x")) (sev-rows g "?s ex:l (1)" :select "?s")))))

(test sparql-ask-where-and-prefix-against-base
  "ASK WHERE { } is accepted; PREFIX IRIs resolve against BASE"
  (let ((g (sev-basic-graph)))
    (is (eq t (sparql-via-algebra g "PREFIX ex: <http://example.org/> ASK WHERE { ex:x ex:p ex:y }")))
    (is (eq t (sparql-via-algebra g "BASE <http://example.org/> PREFIX e: <> ASK { e:x e:p e:y }")))))

(test sparql-from-sets-the-dataset
  "FROM makes the default graph the merge of the FROM graphs; FROM NAMED
gives the named graphs; without FROM the graph and named graphs passed in
are used"
  (let ((g (make-graph :name "sev-default"))
        (g1 (make-graph :name "sev-g1"))
        (g2 (make-graph :name "sev-g2")))
    (sev-add g "d" "p" "o")
    (sev-add g1 "a" "p" "o")
    (sev-add g2 "b" "p" "o")
    (let ((named (list (cons "http://g/1" g1) (cons "http://g/2" g2))))
      (flet ((rows (q) (sort (mapcar (lambda (r) (mapcar #'sev-local r))
                                     (sparql-via-algebra g (concatenate 'string "PREFIX ex: <http://example.org/> " q) named))
                             #'string< :key #'prin1-to-string)))
        (is (equal '(("d")) (rows "SELECT ?s { ?s ex:p ex:o }")))
        (is (equal '(("a")) (rows "SELECT ?s FROM <http://g/1> { ?s ex:p ex:o }")))
        (is (equal '(("a") ("b")) (rows "SELECT ?s FROM <http://g/1> FROM <http://g/2> { ?s ex:p ex:o }")))
        (is (equal '(("b" "http://g/2"))
                   (rows "SELECT ?s ?g FROM NAMED <http://g/2> { GRAPH ?g { ?s ex:p ex:o } }")))
        (is (null (rows "SELECT ?s FROM NAMED <http://g/2> { ?s ex:p ex:o }"))
            "FROM NAMED alone leaves the default graph empty")
        (is (eq t (sparql-via-algebra g "ASK FROM <http://g/1> { ?s ?p ?o }" named)))))))

(test turtle-object-list-of-blank-nodes-inside-blank-node
  "[ :q [ ... ] , [ ... ] , [ ... ] ]: every blank node of the object list
belongs to the enclosing blank node (from the third one on they went to
the outer subject)"
  (let ((g (make-graph :name "sev-ttl-bnodes")))
    (import-turtle g "<http://s> <http://p> [ <http://q> [ <http://r> 1 ] , [ <http://r> 2 ] , [ <http://r> 3 ] ] .
<http://s> <http://p2> [ <http://q> 4 ] , [ <http://q> 5 ] , [ <http://q> 6 ] .")
    (is (= 1 (length (get-triples g :subject "http://s" :predicate "http://p"))))
    (is (= 3 (length (get-triples g :predicate "http://q" :subject
                                  (triple-object (first (get-triples g :subject "http://s" :predicate "http://p")))))))
    (is (= 3 (length (get-triples g :subject "http://s" :predicate "http://p2"))))
    (is (= 13 (length (get-triples g))))))

(defun sev-cmp-graph ()
  (let ((g (make-graph :name "sev-cmp")))
    (import-turtle g "@prefix ex: <http://example.org/> . @prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
ex:n ex:v 2 . ex:s ex:v \"b\" . ex:t ex:v \"x\"^^ex:unknown . ex:u ex:v \"y\"^^ex:unknown .
ex:sh ex:v \"3\"^^xsd:short .
ex:d1 ex:d \"2006-08-23\"^^xsd:date . ex:d2 ex:d \"2006-08-23Z\"^^xsd:date . ex:d3 ex:d \"2001-01-01\"^^xsd:date .
ex:t1 ex:dt \"2006-08-23T09:00:00+01:00\"^^xsd:dateTime . ex:t2 ex:dt \"2006-08-23T08:00:00Z\"^^xsd:dateTime .")
    g))

(test sparql-comparison-operator-mapping
  "< and > compare values of the same kind; other pairs are a type error,
so the row is dropped whether or not the comparison is negated"
  (let ((g (sev-cmp-graph)))
    (is (equal '(("n") ("sh")) (sev-rows g "?s ex:v ?v FILTER(?v > 1)")))
    (is (equal '(("s")) (sev-rows g "?s ex:v ?v FILTER(?v > \"a\")")))
    (is (equal '(("n") ("sh")) (sev-rows g "?s ex:v ?v FILTER(!(?v < 1))"))
        "a string or unknown literal compared with a number is an error, not false")
    (is (equal '(("sh")) (sev-rows g "?s ex:v ?v FILTER(?v + 1 = 4)")) "xsd:short is a number")))

(test sparql-equality-unknown-datatypes
  "= and != on literals of an unknown datatype: the same term is equal,
different terms are a type error (neither = nor != holds)"
  (let ((g (sev-cmp-graph)))
    (is (equal '(("t")) (sev-rows g "?s ex:v ?v FILTER(?v = \"x\"^^ex:unknown)")))
    (is (null (sev-rows g "?s ex:v ?v FILTER(?v != \"x\"^^ex:unknown)"))
        "t is the same term; every other literal is not known to differ from it")
    (is (equal '(("n") ("sh")) (sev-rows g "?s ex:v ?v FILTER(?v != \"b\")"))
        "a number differs from a string; an unknown-datatype literal is an error")
    (is (equal '(("n") ("s") ("sh") ("t") ("u")) (sev-rows g "?s ex:v ?v FILTER(?v != \"x\"@en)"))
        "a language-tagged literal differs from any literal without a tag")))

(test sparql-date-comparison
  "xsd:date and xsd:dateTime compare by time instant; a value without a
timezone is indeterminate when within 14 hours of one with a timezone"
  (let ((g (sev-cmp-graph)))
    (is (equal '(("d1") ("d2")) (sev-rows g "?s ex:d ?v FILTER(?v > \"2006-08-22\"^^<http://www.w3.org/2001/XMLSchema#date>)")))
    (is (equal '(("d3")) (sev-rows g "?s ex:d ?v FILTER(?v < \"2006-08-22Z\"^^<http://www.w3.org/2001/XMLSchema#date>)")))
    (is (equal '(("t1") ("t2")) (sev-rows g "?s ex:dt ?v FILTER(?v = \"2006-08-23T08:00:00Z\"^^<http://www.w3.org/2001/XMLSchema#dateTime>)"))
        "09:00+01:00 is 08:00Z")))

(test sparql-sameterm-isuri-langmatches-regex-x
  "sameTerm and isURI are implemented; langMatches(lang(?x), \"*\") needs a
language tag; REGEX accepts the x flag"
  (let ((g (make-graph :name "sev-builtins")))
    (import-turtle g "@prefix ex: <http://example.org/> . ex:a ex:p ex:b , \"s\" , \"t\"@en , \"ac\" .")
    (is (equal '(("b")) (sev-rows g "ex:a ex:p ?o FILTER sameTerm(?o, ex:b)" :select "?o")))
    (is (equal '(("b")) (sev-rows g "ex:a ex:p ?o FILTER isURI(?o)" :select "?o")))
    (is (= 1 (length (sev-rows g "ex:a ex:p ?o FILTER langMatches(lang(?o), \"*\")" :select "?o"))))
    (is (= 1 (length (sev-rows g "ex:a ex:p ?o FILTER regex(?o, \" a c \", \"x\")" :select "?o"))))))

(test sparql-blank-node-in-pattern-is-a-variable
  "_:b in a WHERE pattern matches any node and is not returned by SELECT *"
  (let ((g (make-graph :name "sev-bnode-var")))
    (sev-add g "a" "p" "b")
    (is (equal '(("b")) (sev-rows g "_:x ex:p ?o" :select "?o")))
    (is (equal '(("b")) (sev-rows g "_:x ex:p ?o" :select "*")))
    (is (equal '(("b")) (sev-rows g "_:x ex:p ?o" :select "REDUCED ?o")))))

(test rdf-xml-nested-parse-type-resource
  "rdf:parseType=\"Resource\" nests; :string-literals stores plain literals
as xsd:string literals"
  (let ((g (make-graph :name "sev-rdfxml"))
        (xml "<?xml version=\"1.0\"?><rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" xmlns:x=\"http://x/\">
<rdf:Description rdf:about=\"http://x/s\"><x:p rdf:parseType=\"Resource\"><x:q rdf:parseType=\"Resource\"><x:r rdf:datatype=\"http://www.w3.org/2001/XMLSchema#integer\">1</x:r></x:q><x:n>Alice</x:n></x:p></rdf:Description></rdf:RDF>"))
    (import-rdf-xml g xml)
    (let* ((b1 (triple-object (first (get-triples g :subject "http://x/s" :predicate "http://x/p"))))
           (b2 (triple-object (first (get-triples g :subject b1 :predicate "http://x/q")))))
      (is (eql 1 (ariadne::lit-val (triple-object (first (get-triples g :subject b2 :predicate "http://x/r"))))))
      (is (equal "Alice" (triple-object (first (get-triples g :subject b1 :predicate "http://x/n"))))
          "plain literals stay Lisp strings by default"))
    (let ((h (make-graph :name "sev-rdfxml2")))
      (import-rdf-xml h xml :string-literals t)
      (is (rdf-literal-p (triple-object (first (get-triples h :predicate "http://x/n"))))))))

(test sparql-collections-and-blank-nodes-anywhere
  "Collections and [ ] nest in subject and object position; ( ) is rdf:nil;
a [ ... ] or ( ... ) with content may stand alone"
  (let ((g (make-graph :name "sev-coll")))
    (import-turtle g "@prefix ex: <http://example.org/> .
( ex:a ) ex:p ( [ ex:q 1 ] 57 ) . () ex:r 2 . ex:s ex:t [ ex:u [ ex:v 3 ] ] .")
    (is (= 1 (length (sev-query g "( ex:a ) ex:p ( [ ex:q 1 ] 57 )" :select "*"))))
    (is (equal '((2)) (mapcar (lambda (r) (mapcar #'ariadne::lit-val r)) (sev-query g "() ex:r ?n" :select "?n"))))
    (is (= 1 (length (sev-query g "( ex:a ) ex:p ?o" :select "?o"))))
    (is (= 1 (length (sev-query g "ex:s ex:t [ ex:u [ ex:v ?n ] ]" :select "?n"))))
    (is (= 1 (length (sev-query g "[ ex:u [ ex:v 3 ] ]" :select "*"))) "[ ... ] alone")))

(test sparql-syntax-errors-now-rejected
  "Invalid queries the parser used to accept"
  (let ((g (make-graph :name "sev-syntax")))
    (dolist (q '("SELECT *"
                 "SELECT * { <a> <b> <c> <d> <e> <f> . }"
                 "SELECT * { ?s ?p ?o FILTER ?o }"
                 "SELECT * { OPTIONAL FILTER (?x) }"
                 "SELECT * { <a> _:b <c> }"
                 "SELECT * { <a> <b> _:x FILTER(_:x) }"
                 "SELECT * { [] . }"
                 "SELECT * { _:a ?p ?v . OPTIONAL { _:a ?q 1 } }"
                 "ASK { _:a <p> ?h { ?s <m> ?h } UNION { ?h <n> ?s } _:a <q> ?x }"
                 "CONSTRUCT"))
      (let ((rejected (handler-case (progn (sparql-via-algebra g q) nil) (error () t))))
        (is-true rejected "accepted: ~A" q)))))

(test sparql-syntax-now-accepted
  "Valid queries the parser used to reject"
  (let ((g (sev-basic-graph)))
    (dolist (q '("PREFIX ex: <http://example.org/> SELECT * { ex:x ex:p ?o ; FILTER(BOUND(?o)) }"
                 "PREFIX ex: <http://example.org/> SELECT * { ?s ?p ?o FILTER ex:f(?s, ?o) }"
                 "SELECT * { ( ( ) ) }"
                 "SELECT * { ( [] [] ) }"))
      (let ((err (handler-case (progn (sparql-via-algebra g q) nil) (error (e) (princ-to-string e)))))
        (is (null err) "rejected: ~A (~A)" q err)))))

(test sparql-construct-template-blank-node-lists
  "[ ... ] in a CONSTRUCT template, as subject (alone) or object, nested"
  (let ((g (make-graph :name "sev-ct")))
    (sev-add g "a" "p" "b")
    (let ((r (sparql-via-algebra g "PREFIX ex: <http://example.org/> CONSTRUCT { [ ex:s ?s ; ex:o ?o ] . ?s ex:q [ ex:v ?o , [ ex:w 1 ] ] } WHERE { ?s ex:p ?o }")))
      (is (= 6 (length r)))
      (is (= 1 (count (sev-iri "a") r :key #'third :test #'equal)))
      (is (= 1 (count (sev-iri "q") r :key #'second :test #'equal))))))

(test sparql-filter-in-nested-group-of-optional
  "OPTIONAL { { P FILTER(F) } }: F is evaluated inside the inner group, so
it can't see variables bound outside the OPTIONAL"
  (let ((g (make-graph :name "sev-opt-scope")))
    (sev-add g "b1" "title" (intern-literal "T1" ariadne::+xsd-string+))
    (sev-add g "b1" "price" (intern-literal 10 ariadne::+xsd-integer+))
    (is (equal '((nil))
               (sev-rows g "?b ex:title ?t OPTIONAL { { ?b ex:price ?p FILTER(?t = \"T1\") } }" :select "?p")))
    (is (equal '((10))
               (mapcar (lambda (r) (mapcar #'ariadne::lit-val r))
                       (sev-query g "?b ex:title ?t OPTIONAL { ?b ex:price ?p FILTER(?t = \"T1\") }" :select "?p")))
        "a FILTER of the OPTIONAL's own group sees the outer variables")))

(test sparql-ebv-unknown-datatype-is-error
  "FILTER(?x) on a literal of an unknown datatype is an error (dropped,
also under !)"
  (let ((g (make-graph :name "sev-ebv")))
    (import-turtle g "@prefix ex: <http://example.org/> . ex:a ex:p \"foo\"^^ex:unknown . ex:b ex:p true .")
    (is (equal '(("b")) (sev-rows g "?s ex:p ?v FILTER(?v)")))
    (is (null (sev-rows g "?s ex:p ?v FILTER(!?v)")))))

;;; ==========================================================================
;;; Literals written in a non-canonical lexical form are distinct terms
;;; (W3C SPARQL 1.0 open-eq-01, str-1, sameTerm-*, distinct, eq-graph-*)
;;; ==========================================================================

(defun sev-lexical-graph ()
  (let ((g (make-graph :name "sev-lexical")))
    (import-turtle g "@prefix ex: <http://example.org/> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
ex:i1 ex:p \"1\"^^xsd:integer . ex:i2 ex:p \"01\"^^xsd:integer .
ex:d1 ex:p \"1.0e0\"^^xsd:double . ex:d2 ex:p \"1.0\"^^xsd:double .
ex:b1 ex:q \"1\"^^xsd:boolean . ex:b2 ex:q true . ex:b3 ex:q \"yes\"^^xsd:boolean .")
    g))

(test sparql-str-keeps-lexical-form
  "STR gives the lexical form the literal was written with"
  (let ((g (sev-lexical-graph)))
    (is (equal '(("01"))
               (mapcar (lambda (r) (mapcar #'ariadne::lit-val r))
                       (sev-query g "ex:i2 ex:p ?v" :select "(STR(?v) AS ?s)"))))
    (is (equal '(("i1") ("i2"))
               (sev-rows g "?s ex:p ?v FILTER(?v = 1 && DATATYPE(?v) = <http://www.w3.org/2001/XMLSchema#integer>)")))
    (is (equal '(("i1")) (sev-rows g "?s ex:p ?v FILTER(STR(?v) = \"1\")")))))

(test sparql-same-term-vs-equal-on-lexical-forms
  "01 and 1 are = (same value) but not sameTerm; a pattern matches only the
literal written the same way"
  (let ((g (sev-lexical-graph)))
    (is (equal '(("i1")) (sev-rows g "?s ex:p 1")))
    (is (equal '(("i2")) (sev-rows g "?s ex:p 01")))
    (is (equal '(("i2")) (sev-rows g "?s ex:p \"01\"^^<http://www.w3.org/2001/XMLSchema#integer>")))
    (is (null (sev-rows g "?s ex:p \"001\"^^<http://www.w3.org/2001/XMLSchema#integer>")))
    (is (equal '(("i1")) (sev-rows g "?s ex:p ?v FILTER(sameTerm(?v, 1))")))
    (is (equal '(("d1") ("d2") ("i2"))
               (sev-rows g "ex:i1 ex:p ?a . ?s ex:p ?v FILTER(?a = ?v && !sameTerm(?a, ?v))")))))

(test sparql-distinct-keeps-lexical-forms-apart
  "SELECT DISTINCT keeps 1.0e0 and 1.0 (and 1 and 01) apart"
  (let ((g (sev-lexical-graph)))
    (is (= 4 (length (sev-query g "?s ex:p ?v" :select "DISTINCT ?v"))))))

(test sparql-boolean-lexical-forms
  "\"1\"^^xsd:boolean = true but is not sameTerm true; an ill-typed boolean
is neither equal to true nor sameTerm"
  (let ((g (sev-lexical-graph)))
    (is (equal '(("b1") ("b2")) (sev-rows g "?s ex:q ?v FILTER(?v = true)")))
    (is (equal '(("b2")) (sev-rows g "?s ex:q ?v FILTER(sameTerm(?v, true))")))
    (is (equal '(("b2")) (sev-rows g "?s ex:q true")))
    (is (equal '(("b1") ("b2")) (sev-rows g "?s ex:q ?v FILTER(?v)")))))

(test sparql-exponent-number-is-double
  "A number with an exponent in a query (2e0, 1.0E3) is an xsd:double, as
in Turtle data"
  (let ((g (sev-lexical-graph)))
    (is (equal '(("http://www.w3.org/2001/XMLSchema#double"))
               (sev-query g "" :select "(DATATYPE(2e0) AS ?d)")))
    (is (equal '(("http://www.w3.org/2001/XMLSchema#double"))
               (sev-query g "" :select "(DATATYPE(1.0E3 + 1) AS ?d)")))
    (is (equal '(("http://www.w3.org/2001/XMLSchema#decimal"))
               (sev-query g "" :select "(DATATYPE(2.0) AS ?d)")))
    (is (equal '(("d1")) (sev-rows g "?s ex:p 1.0e0")))
    (is (equal '((0.0d0))
               (mapcar (lambda (r) (mapcar #'ariadne::lit-val r))
                       (sev-query g "" :select "(1 -1e0 AS ?d)")))
        "-1e0 after an operand is subtracted")))

(defun sev-join-graph ()
  (let ((g (make-graph :name "sev-join")))
    (import-turtle g "@prefix ex: <http://example.org/> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
ex:a ex:p \"01\"^^xsd:integer . ex:b ex:q 1 . ex:c ex:p 1 .
ex:t1 ex:r \"1\"^^xsd:boolean . ex:t2 ex:s true . ex:t3 ex:r true .
ex:l1 ex:la \"chat\"@en . ex:l2 ex:lb \"chat\"@fr . ex:l3 ex:lb \"chat\"@en .")
    ;; bare Lisp values, as add-triple stores them
    (add-triple g (sev-iri "n1") (sev-iri "m") 7)
    (add-triple g (sev-iri "n2") (sev-iri "k") 7)
    g))

(test sparql-joins-keep-lexical-forms-apart
  "Joins between groups, OPTIONAL, MINUS, VALUES and EXISTS compare
literals as RDF terms, as a single BGP does: \"01\"^^xsd:integer doesn't
join 1, \"1\"^^xsd:boolean doesn't join true, \"chat\"@en doesn't join
\"chat\"@fr"
  (let ((g (sev-join-graph)))
    (is (equal '(("c" "b")) (sev-rows g "?x ex:p ?v . ?y ex:q ?v" :select "?x ?y")))
    (is (equal '(("c" "b")) (sev-rows g "{?x ex:p ?v} {?y ex:q ?v}" :select "?x ?y")))
    (is (equal '(("a" nil) ("c" "b"))
               (sev-rows g "?x ex:p ?v OPTIONAL {?y ex:q ?v}" :select "?x ?y")))
    (is (equal '(("a")) (sev-rows g "?x ex:p ?v MINUS {?y ex:q ?v}" :select "?x")))
    (is (equal '(("c")) (sev-rows g "?x ex:p ?v VALUES ?v { 1 }" :select "?x")))
    (is (equal '(("a")) (sev-rows g "?x ex:p ?v VALUES ?v { 01 }" :select "?x")))
    (is (equal '(("c")) (sev-rows g "?x ex:p ?v FILTER EXISTS {?y ex:q ?v}" :select "?x")))
    (is (equal '(("t3" "t2")) (sev-rows g "{?x ex:r ?v} {?y ex:s ?v}" :select "?x ?y")))
    (is (equal '(("l1" "l3")) (sev-rows g "{?x ex:la ?v} {?y ex:lb ?v}" :select "?x ?y")))))

(test sparql-joins-bare-values-by-value
  "A bare Lisp value in data still joins the same value from a query or
from another bare value"
  (let ((g (sev-join-graph)))
    (is (equal '(("n1")) (sev-rows g "{?x ex:m ?v} {BIND(7 AS ?v)}" :select "?x")))
    (is (equal '(("n1" "n2")) (sev-rows g "{?x ex:m ?v} {?y ex:k ?v}" :select "?x ?y")))
    (is (equal '(("n1")) (sev-rows g "?x ex:m ?v VALUES ?v { 7 }" :select "?x")))))

(test sparql-group-by-keeps-lexical-forms-apart
  "GROUP BY puts \"01\"^^xsd:integer and 1 in different groups"
  (let ((g (sev-join-graph)))
    (is (equal '(("01" 1) ("1" 1))
               (sort (mapcar (lambda (r) (list (literal-lexical-form (first r)) (ariadne::lit-val (second r))))
                             (sparql-via-algebra
                              g "PREFIX ex: <http://example.org/>
SELECT ?v (COUNT(*) AS ?n) WHERE { ?x ex:p ?v } GROUP BY ?v"))
                     #'string< :key #'first)))))

(test sparql-large-double-in-query
  "A double too large for a single float (1e40) is read in a query as in
Turtle data, and a number beyond the double range (1e400) is the same
literal the Turtle importer makes, which compares as INF (XSD 1.1 rounds
it to the infinity)"
  (let ((g (make-graph :name "sev-big")))
    (import-turtle g "@prefix ex: <http://example.org/> . ex:a ex:p 1e40 . ex:b ex:p 1e400 .")
    (is (equal '(("a")) (sev-rows g "?s ex:p 1e40")))
    (is (equal '(("b")) (sev-rows g "?s ex:p 1e400")))
    (is (equal '(("a") ("b")) (sev-rows g "?s ex:p ?v FILTER(?v > 1e39)")))
    (is (equal '(("b")) (sev-rows g "?s ex:p ?v FILTER(?v > 1e308)")))
    (is (equal '((1.0d40))
               (mapcar (lambda (r) (mapcar #'ariadne::lit-val r))
                       (sev-query g "" :select "(1e40 AS ?d)"))))))

;;; ==========================================================================
;;; HAVING conditions that are an aggregate alone, a variable or a constant
;;; are filtered on their effective boolean value (HAVING (COUNT(*))
;;; returned no groups, SPARQL 1.1 section 18.2.4.1)
;;; ==========================================================================

(defun sev-having-graph ()
  (let ((g (make-graph :name "sev-having")))
    (sev-add g "a" "v" (intern-literal "1" +xsd-integer+))
    (sev-add g "a" "w" (intern-literal "2" +xsd-integer+))
    (sev-add g "b" "v" (intern-literal "0" +xsd-integer+))
    (sev-add g "c" "v" (intern-literal "x" +xsd-string+))
    g))

(defun sev-having-rows (g modifiers &key (select "?s") (where "?s ?p ?o") (fn #'sparql-via-algebra))
  "Sorted rows, with local names, of SELECT SELECT WHERE { WHERE } MODIFIERS on G."
  (sort (mapcar (lambda (row) (mapcar (lambda (v) (sev-local (if (rdf-literal-p v) (ariadne::lit-val v) v)))
                                      row))
                (funcall fn g (format nil "PREFIX ex: <~A> SELECT ~A WHERE { ~A } ~A"
                                      *sev-ns* select where modifiers)))
        #'string< :key #'prin1-to-string))

(test having-aggregate-alone
  "HAVING (COUNT(*)), with or without brackets, keeps every group with a
nonzero count, and HAVING (SUM(?o)) the groups whose sum is nonzero (a sum
of 0 is false, a sum over a string an error)"
  (let ((g (sev-having-graph)))
    (is (equal '(("a") ("b") ("c")) (sev-having-rows g "GROUP BY ?s HAVING (COUNT(*))")))
    (is (equal '(("a") ("b") ("c")) (sev-having-rows g "GROUP BY ?s HAVING COUNT(*)")))
    (is (equal '(("a") ("b") ("c")) (sev-having-rows g "GROUP BY ?s HAVING (COUNT(*))" :fn #'sparql)))
    (is (equal '(("a")) (sev-having-rows g "GROUP BY ?s HAVING (SUM(?o))")))
    (is (equal '(("a")) (sev-having-rows g "GROUP BY ?s HAVING (COUNT(DISTINCT ?p) - 1)")))))

(test having-aggregate-in-comparison-and-several-conditions
  "HAVING with a comparison on an aggregate, and with several conditions,
each of which a group must meet"
  (let ((g (sev-having-graph)))
    (is (equal '(("a")) (sev-having-rows g "GROUP BY ?s HAVING (COUNT(*) > 1)")))
    (is (equal '(("b")) (sev-having-rows g "GROUP BY ?s HAVING (SUM(?o) >= 0) (COUNT(*) < 2)")))
    (is (equal '(("a")) (sev-having-rows g "GROUP BY ?s HAVING (COUNT(*)) (SUM(?o))")))
    (is (null (sev-having-rows g "GROUP BY ?s HAVING (SUM(?o) > 0) (COUNT(*) < 2)")))))

(test having-aggregate-also-selected
  "An aggregate in HAVING that is also in SELECT, or only in HAVING,
filters the groups and the SELECT aggregate keeps its value"
  (let ((g (sev-having-graph)))
    (is (equal '(("a" 2) ("b" 1) ("c" 1))
               (sev-having-rows g "GROUP BY ?s HAVING (COUNT(?o))" :select "?s (COUNT(?o) AS ?n)")))
    (is (equal '(("a" 2))
               (sev-having-rows g "GROUP BY ?s HAVING (SUM(?o))" :select "?s (COUNT(?o) AS ?n)")))))

(test having-constant-condition
  "HAVING (true) keeps every group and HAVING (false) none"
  (let ((g (sev-having-graph)))
    (is (equal '(("a") ("b") ("c")) (sev-having-rows g "GROUP BY ?s HAVING (true)")))
    (is (null (sev-having-rows g "GROUP BY ?s HAVING (false)")))))

(test having-aggregate-without-group-by
  "Without GROUP BY, HAVING (COUNT(*)) keeps the one group when the
pattern matches and drops it when the count is 0"
  (let ((g (sev-having-graph)))
    (is (equal '((4)) (sev-having-rows g "HAVING (COUNT(*))" :select "(COUNT(*) AS ?n)")))
    (is (null (sev-having-rows g "HAVING (COUNT(*))" :select "(COUNT(*) AS ?n)"
                               :where "?s ex:none ?o")))))
