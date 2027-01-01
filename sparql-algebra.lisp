;;;; sparql-algebra.lisp
;;;; SPARQL Algebra — tree representation and recursive evaluator
;;;; Per W3C SPARQL 1.1 Section 18

(in-package #:ariadne)

;;; ============================================================
;;; Algebra node types (Section 18.5)
;;; ============================================================

(defstruct (alg-bgp (:constructor make-bgp (triples))) triples)
(defstruct (alg-join (:constructor make-join (left right))) left right)
(defstruct (alg-left-join (:constructor make-left-join (left right expr))) left right expr)
(defstruct (alg-filter (:constructor make-alg-filter (expr pattern))) expr pattern)
(defstruct (alg-union (:constructor make-alg-union (left right))) left right)
(defstruct (alg-minus (:constructor make-alg-minus (left right))) left right)
(defstruct (alg-extend (:constructor make-alg-extend (pattern var expr))) pattern var expr)
(defstruct (alg-graph (:constructor make-alg-graph (name pattern))) name pattern)
(defstruct (alg-path (:constructor make-alg-path (subject path-expr object))) subject path-expr object)
(defstruct (alg-service (:constructor make-alg-service (url patterns))) url patterns)
(defstruct (alg-table (:constructor make-alg-table (vars rows))) vars rows)
(defstruct (alg-project (:constructor make-alg-project (vars pattern))) vars pattern)
(defstruct (alg-distinct (:constructor make-alg-distinct (pattern))) pattern)
(defstruct (alg-slice (:constructor make-alg-slice (pattern start length))) pattern start length)
(defstruct (alg-order (:constructor make-alg-order (conditions pattern))) conditions pattern)
;; Group(exprlist, Ω) → {key→Ω_k} — Section 18.5.1
(defstruct (alg-group (:constructor make-alg-group (keys pattern))) keys pattern)
;; Aggregation(exprlist, func, scalarvals, {key→Ω}) → {key→value} — Section 18.5.1
(defstruct (alg-aggregation (:constructor make-alg-aggregation
                                (exprlist func scalarvals distinct-p group-node)))
  exprlist func scalarvals distinct-p group-node)
;; AggregateJoin(A1,...,An) — Section 18.5.1
(defstruct (alg-agg-join (:constructor make-agg-join (aggregations group-node)))
  aggregations group-node)
;; VARS: the variables written anywhere in the EXISTS group, or :UNKNOWN.
;; A superset of the variables the EXISTS result depends on, so the
;; result can be cached per solution by their values (EVAL-FILTER-EXPR-ALG).
(defstruct (alg-exists (:constructor make-alg-exists (pattern negated &optional (vars :unknown))))
  pattern negated vars)
(defstruct (alg-subquery (:constructor make-alg-subquery (query))) query)

;;; ============================================================
;;; Evaluator (Section 18.6)
;;; ============================================================

(defun eval-algebra (node graph dataset)
  "Evaluate algebra NODE against GRAPH (active graph) in DATASET.
   Returns a list of solution mappings (alists)."
  (etypecase node
    (null         (list nil))  ; empty pattern = Ω0
    (alg-bgp     (eval-bgp-alg (alg-bgp-triples node) graph))
    (alg-join     (eval-join-dispatch (alg-join-left node) (alg-join-right node) graph dataset))
    (alg-left-join (eval-left-join-alg
                    (eval-algebra (alg-left-join-left node) graph dataset)
                    (eval-algebra (alg-left-join-right node) graph dataset)
                    (alg-left-join-expr node) graph dataset))
    (alg-filter   (eval-filter-node
                   (alg-filter-expr node)
                   (eval-algebra (alg-filter-pattern node) graph dataset)
                   graph dataset))
    (alg-union    (append
                   (eval-algebra (alg-union-left node) graph dataset)
                   (eval-algebra (alg-union-right node) graph dataset)))
    (alg-minus    (eval-minus-node
                   (eval-algebra (alg-minus-left node) graph dataset)
                   (eval-algebra (alg-minus-right node) graph dataset)))
    (alg-extend   (eval-extend-node
                   (eval-algebra (alg-extend-pattern node) graph dataset)
                   (alg-extend-var node) (alg-extend-expr node) graph dataset))
    (alg-graph    (eval-graph-node node dataset))
    (alg-path     (mapcar (lambda (mu)  ; a NIL end is the boolean false in data
                            (mapcar (lambda (b) (if (cdr b) b (cons (car b) *sparql-false*))) mu))
                          (eval-path-node node graph)))
    (alg-service  (eval-service-node node))
    (alg-table    (eval-table-node node))
    (alg-project  (eval-project-node
                   (eval-algebra (alg-project-pattern node) graph dataset)
                   (alg-project-vars node)))
    (alg-distinct (remove-duplicates
                   (eval-algebra (alg-distinct-pattern node) graph dataset)
                   :test #'equal))
    (alg-slice    (let ((omega (eval-algebra (alg-slice-pattern node) graph dataset)))
                    (eval-slice-node omega (alg-slice-start node) (alg-slice-length node))))
    (alg-order    (eval-order-node
                   (eval-algebra (alg-order-pattern node) graph dataset)
                   (alg-order-conditions node)))
    (alg-group    (error "alg-group should not be evaluated directly; use via alg-agg-join"))
    (alg-aggregation (error "alg-aggregation should not be evaluated directly; use via alg-agg-join"))
    (alg-agg-join (eval-agg-join-node node graph dataset))
    (alg-subquery (eval-algebra (alg-subquery-query node) graph dataset))))

;;; ============================================================
;;; Compatible mappings & merge (Section 18.3)
;;; ============================================================

(defun mappings-compatible-p (mu1 mu2)
  "Two solution mappings are compatible if shared variables have equal values."
  (dolist (b1 mu1 t)
    (let ((b2 (assoc (car b1) mu2)))
      (when (and b2 (cdr b1) (cdr b2))
        (unless (rdf-term-equal-p (cdr b1) (cdr b2))
          (return nil))))))

(defun rdf-term-equal-p (a b)
  "Are the values A and B of a shared variable the same RDF term, for
joins, OPTIONAL, MINUS, VALUES and EXISTS? Two literals are the same term
when they have the same value, datatype, kept lexical form
(RDF-LITERAL-LEXICAL) and language tag (compared case-insensitively), as
in a single BGP: \"01\"^^xsd:integer is not 1, \"1\"^^xsd:boolean is not
true, \"1\"^^xsd:int is not \"1\"^^xsd:integer and \"chat\"@en is not
\"chat\"@fr. A bare Lisp value in data (a string, T / NIL, a number) is
compared by value with another bare value or with a literal that has no
kept lexical form."
  (flet ((kept-lexical-p (x) (and (rdf-literal-p x) (rdf-literal-lexical x))))
    (or (equal a b)
        (and a b
             (if (and (rdf-literal-p a) (rdf-literal-p b))
                 (and (equal (rdf-literal-value a) (rdf-literal-value b))
                      (equal (rdf-literal-datatype a) (rdf-literal-datatype b))
                      (equal (rdf-literal-lexical a) (rdf-literal-lexical b))
                      (string-equal (or (rdf-literal-language a) "")
                                    (or (rdf-literal-language b) "")))
                 (and (not (kept-lexical-p a)) (not (kept-lexical-p b))
                      (equal (lit-val a) (lit-val b))))))))

(defun merge-solutions (mu1 mu2)
  "merge(μ1, μ2) = μ1 ∪ μ2 for compatible mappings."
  (let ((result (copy-alist mu1)))
    (dolist (b mu2 result)
      (unless (assoc (car b) result)
        (push b result)))))

;;; ============================================================
;;; Algebra operators
;;; ============================================================

(defun eval-bgp-alg (triples graph)
  "BGP matching — reuses the pattern matcher. Booleans in data may be
stored as T / NIL or as xsd:boolean literals, so a boolean constant in a
pattern is matched against both: it is replaced by a fresh variable whose
value is then checked (SPARQL-SAME-TERM-P, so \"1\"^^xsd:boolean does not
match true) and dropped. A boolean literal written in a non-canonical form
is matched as it is. A NIL value in a match is the boolean false (NIL
can't be unbound there) and becomes *SPARQL-FALSE*."
  (if (null triples)
      (list nil)
      (let ((checks nil) (n 0))
        (let* ((rewritten
                 (mapcar (lambda (tp)
                           (if (and (sparql-boolean-term-p (third tp))
                                    (not (and (rdf-literal-p (third tp)) (rdf-literal-lexical (third tp)))))
                               (let ((v (intern (format nil "?_BOOL~D" (incf n)) :ariadne)))
                                 (push (cons v (third tp)) checks)
                                 (list (first tp) (second tp) v))
                               tp))
                         triples))
               (envs (match-patterns-with-envs graph rewritten (list nil))))
          (loop for mu in envs
                when (every (lambda (c)
                              (let ((val (cdr (assoc (car c) mu))))
                                (and (sparql-boolean-term-p val)
                                     (sparql-same-term-p val (cdr c)))))
                            checks)
                  collect (loop for b in mu
                                unless (assoc (car b) checks)
                                  collect (if (null (cdr b)) (cons (car b) *sparql-false*) b)))))))

(defun per-solution-path-op-p (path-expr)
  "Top-level path operators that EVAL-JOIN-DISPATCH may evaluate once per
left solution with that solution's endpoint values substituted in: +
and INV+ (no zero-length step), and * and ? (ZEROORONE), whose
zero-length step EVAL-JOIN-PATH-PER-SOLUTION handles with the nodes(G)
check. ALT, SEQ, INV, NEG and RANGE can wrap a zero-length step at any
depth, so they keep the plain join."
  (and (consp path-expr)
       (member (symbol-name (first path-expr)) '("+" "INV+" "*" "?" "ZEROORONE")
               :test #'string-equal)))

(defun graph-node-p (g term)
  "Is TERM in nodes(G), i.e. the subject or object of some triple of G?"
  (or (nth-value 1 (gethash term (graph-s g)))
      (nth-value 1 (gethash term (graph-o g)))))

(defun eval-join-path-per-solution (omega1 path graph dataset)
  "Join(OMEGA1, PATH), evaluating PATH once per distinct pair of endpoint
values from OMEGA1 instead of once unbound. Gives the same solutions as
EVAL-JOIN-ALG on the unbound evaluation (SPARQL 1.1 section 18.4):

- When both endpoints of PATH are variables, the zero-length step of *
  and ? only ranges over nodes(G). A substituted endpoint value would
  look like a constant, and a constant always matches itself, even when
  it is not in the graph. A value that is not in nodes(G) has no edges
  either, so for that left solution the join is empty, and it is
  skipped without evaluating.
- Only IRI/blank-node strings are substituted. The plain join compares
  terms with RDF-TERM-EQUAL-P, which is looser than the EQUAL lookups of
  the path evaluator; a left solution with another kind of endpoint
  value is joined against the unbound evaluation, computed at most once.
- Results are cached by endpoint values, so left solutions that share
  values do not walk the same path again."
  (let* ((s (alg-path-subject path))
         (o (alg-path-object path))
         (both-vars (and (variable-p s) (variable-p o)))
         (cache (make-hash-table :test 'equal))
         (unbound-omega :unevaluated)
         (results nil))
    (dolist (mu1 omega1 (nreverse results))
      (let* ((sv (subst-var-in-term s mu1))
             (ov (subst-var-in-term o mu1))
             (new-vals (loop for term in (list s o)
                             for val in (list sv ov)
                             when (and (variable-p term) (not (variable-p val)))
                               collect val))
             (omega2
               (cond
                 ((notevery #'stringp new-vals)
                  (when (eq unbound-omega :unevaluated)
                    (setf unbound-omega (eval-algebra path graph dataset)))
                  unbound-omega)
                 ((and both-vars
                       (notevery (lambda (v) (graph-node-p graph v)) new-vals))
                  nil)
                 (t
                  (let ((key (list sv ov)))
                    (multiple-value-bind (hit found) (gethash key cache)
                      (if found
                          hit
                          (setf (gethash key cache)
                                (eval-algebra (substitute-algebra path mu1)
                                              graph dataset)))))))))
        (dolist (mu2 omega2)
          (when (mappings-compatible-p mu1 mu2)
            (push (merge-solutions mu1 mu2) results)))))))

(defun eval-join-dispatch (left-node right-node graph dataset)
  "Evaluate Join(left-node, right-node).
- Join(empty, R) is empty, so R is not evaluated when the left side has
  no solutions.
- When R is a property path (PER-SOLUTION-PATH-OP-P) with a variable
  endpoint that the first left solution binds, R is evaluated per left
  solution with that binding substituted (EVAL-JOIN-PATH-PER-SOLUTION):
  an indexed walk from a known node instead of a walk from every node
  of the graph.
- Otherwise both sides are evaluated on their own and joined."
  (let ((omega1 (eval-algebra left-node graph dataset)))
    (cond
      ((null omega1) nil)
      ((and (alg-path-p right-node)
            (per-solution-path-op-p (alg-path-path-expr right-node))
            (let ((s (alg-path-subject right-node))
                  (o (alg-path-object right-node))
                  (mu1 (first omega1)))
              (or (and (variable-p s) (assoc s mu1))
                  (and o (variable-p o) (assoc o mu1)))))
       (eval-join-path-per-solution omega1 right-node graph dataset))
      (t (eval-join-alg omega1 (eval-algebra right-node graph dataset))))))

(defun eval-join-alg (omega1 omega2)
  "Join(Ω1, Ω2)"
  (let ((results nil))
    (dolist (mu1 omega1 (nreverse results))
      (dolist (mu2 omega2)
        (when (mappings-compatible-p mu1 mu2)
          (push (merge-solutions mu1 mu2) results))))))

(defun eval-left-join-alg (omega1 omega2 expr graph dataset)
  "LeftJoin(Ω1, Ω2, expr)"
  (let ((results nil))
    (dolist (mu1 omega1 (nreverse results))
      (let ((matched nil))
        (dolist (mu2 omega2)
          (when (mappings-compatible-p mu1 mu2)
            (let ((merged (merge-solutions mu1 mu2)))
              (when (eval-filter-expr-alg expr merged graph dataset)
                (push merged results)
                (setf matched t)))))
        (unless matched
          (push mu1 results))))))

(defvar *exists-cache* nil
  "While EVAL-FILTER-NODE filters a solution sequence: an EQ hash table
from ALG-EXISTS node to an EQUAL hash table from EXISTS-CACHE-KEY to the
EXISTS result.")

(defun exists-cache-key (vars mu graph)
  "Active graph and the values of VARS in MU, for caching an EXISTS
result. NIL stands for unbound."
  (cons graph (mapcar (lambda (v) (cdr (assoc v mu))) vars)))

(defun eval-filter-node (expr omega graph dataset)
  "Filter(expr, Ω). An EXISTS in EXPR is evaluated once per distinct
combination of values of the variables written in its group, not once
per solution: solutions that agree on those values get the same result.
Rows in Ω are often many copies of the same values for those variables,
e.g. FILTER NOT EXISTS { ?p ... } after a pattern that multiplies the
?p rows."
  (let ((*exists-cache* (make-hash-table :test 'eq)))
    (remove-if-not
     (lambda (mu) (eval-filter-expr-alg expr mu graph dataset))
     omega)))

(defun eval-exists-uncached (expr mu graph dataset)
  (let* ((inner (alg-exists-pattern expr))
         (subst-inner (substitute-algebra inner mu))
         (result (eval-algebra subst-inner graph dataset)))
    (let ((found (some (lambda (mu2) (mappings-compatible-p mu mu2)) result)))
      (if (alg-exists-negated expr) (not found) found))))

(defun eval-filter-expr-alg (expr mu graph dataset)
  "Evaluate a filter expression against a solution mapping.
   Handles EXISTS/NOT-EXISTS via recursive algebra evaluation."
  (cond
    ((eq expr t) t)
    ((null expr) t)
    ((alg-exists-p expr)
     (let ((vars (alg-exists-vars expr)))
       (if (and *exists-cache* (listp vars))
           (let ((table (or (gethash expr *exists-cache*)
                            (setf (gethash expr *exists-cache*)
                                  (make-hash-table :test 'equal))))
                 (key (exists-cache-key vars mu graph)))
             (multiple-value-bind (hit found) (gethash key table)
               (if found
                   hit
                   (setf (gethash key table)
                         (eval-exists-uncached expr mu graph dataset)))))
           (eval-exists-uncached expr mu graph dataset))))
    ;; Any other expression, with EXISTS sub-expressions (if any) resolved
    ;; to T/NIL first. ||, && and ! are left to SAFE-EVAL, which applies
    ;; the SPARQL error rules (an error is not the same as false).
    ((and (consp expr) (some #'alg-exists-p (flatten-expr expr)))
     ;; Evaluate by recursively resolving EXISTS sub-expressions first
     (let ((resolved (resolve-exists-in-expr expr mu graph dataset)))
       (handler-case
           (sparql-ebv (safe-eval (subst-vars resolved mu)))
         (error () nil))))
    (t (handler-case
           (let ((val (safe-eval (subst-vars expr mu))))
             (sparql-ebv val))
         (error () nil)))))

(defun flatten-expr (expr)
  "Collect all atoms and structs from an expression tree."
  (cond ((null expr) nil)
        ((atom expr) (list expr))
        ((typep expr 'structure-object) (list expr))
        (t (mapcan #'flatten-expr expr))))

(defun resolve-exists-in-expr (expr mu graph dataset)
  "Replace EXISTS structs in expr with their boolean results."
  (cond ((null expr) nil)
        ((alg-exists-p expr)
         (sparql-bool (eval-filter-expr-alg expr mu graph dataset)))
        ((atom expr) expr)
        (t (cons (resolve-exists-in-expr (car expr) mu graph dataset)
                 (resolve-exists-in-expr (cdr expr) mu graph dataset)))))

(defun sparql-ebv (val)
  "Effective Boolean Value (Section 17.2.2)."
  (cond
    ((null val) nil)
    ((eq val t) t)
    ((and (numberp val) (or (xsd-nan-p val) (zerop val))) nil)
    ((numberp val) t)
    ((and (stringp val) (zerop (length val))) nil)
    ((stringp val) t)
    ;; Numbers (also integer-derived types held as lexical strings),
    ;; booleans and strings have an EBV; another datatype is a type error
    ((and (rdf-literal-p val) (sparql-numeric-type val))
     (let ((n (sparql-exact-number val))) (not (or (xsd-nan-p n) (zerop n)))))
    ((and (rdf-literal-p val)
          (equal (rdf-literal-datatype val) +xsd-boolean+)
          (stringp (rdf-literal-value val)))
     ;; An ill-typed boolean ("yes"^^xsd:boolean) has EBV false (17.2.2)
     nil)
    ((and (rdf-literal-p val)
          (let ((dt (rdf-literal-datatype val)))
            (or (rdf-literal-language val) (null dt)
                (member dt (list +xsd-string+ +xsd-boolean+ +rdf-langstring+) :test #'equal))))
     (sparql-ebv (rdf-literal-value val)))
    ((rdf-literal-p val)
     (sparql-type-error "no effective boolean value for ~S" val))
    (t t)))


(defun substitute-algebra (node mu)
  "Substitute bindings from μ into algebra node (Section 18.6 substitute)."
  (etypecase node
    (null nil)
    (alg-bgp (make-bgp (mapcar (lambda (tp)
                                 (list (subst-var-in-term (first tp) mu)
                                       (subst-var-in-term (second tp) mu)
                                       (subst-var-in-term (third tp) mu)))
                               (alg-bgp-triples node))))
    (alg-join (make-join (substitute-algebra (alg-join-left node) mu)
                        (substitute-algebra (alg-join-right node) mu)))
    (alg-left-join (make-left-join (substitute-algebra (alg-left-join-left node) mu)
                                   (substitute-algebra (alg-left-join-right node) mu)
                                   (subst-vars (alg-left-join-expr node) mu)))
    (alg-filter (make-alg-filter (subst-vars (alg-filter-expr node) mu)
                                 (substitute-algebra (alg-filter-pattern node) mu)))
    (alg-union (make-alg-union (substitute-algebra (alg-union-left node) mu)
                               (substitute-algebra (alg-union-right node) mu)))
    (alg-minus (make-alg-minus (substitute-algebra (alg-minus-left node) mu)
                               (substitute-algebra (alg-minus-right node) mu)))
    (alg-graph (make-alg-graph (subst-var-in-term (alg-graph-name node) mu)
                               (substitute-algebra (alg-graph-pattern node) mu)))
    (alg-path (make-alg-path (subst-var-in-term (alg-path-subject node) mu)
                             (alg-path-path-expr node)
                             (subst-var-in-term (alg-path-object node) mu)))
    (alg-extend (make-alg-extend (substitute-algebra (alg-extend-pattern node) mu)
                                 (alg-extend-var node) (subst-vars (alg-extend-expr node) mu)))
    (alg-table node)
    (alg-service node)
    ;; A subquery: see INJECT-INTO-SUBQUERY
    (alg-project (let ((bound (remove-if-not #'cdr mu)))
                   (if bound (inject-into-subquery node bound) node)))
    (alg-distinct (let ((bound (remove-if-not #'cdr mu)))
                    (if bound (inject-into-subquery node bound) node)))
    (alg-slice (let ((bound (remove-if-not #'cdr mu)))
                 (if bound (inject-into-subquery node bound) node)))
    ;; ORDER BY, GROUP BY: only at the top of a subquery. Without a
    ;; projection above them (SELECT *), every variable is projected.
    ((or alg-order alg-agg-join)
     (let ((bound (remove-if-not #'cdr mu)))
       (if bound (inject-into-subquery node bound) node)))
    ((or alg-group alg-subquery) node)
    (alg-exists (make-alg-exists (substitute-algebra (alg-exists-pattern node) mu)
                                 (alg-exists-negated node)
                                 (alg-exists-vars node)))))

(defun inject-into-subquery (node mu)
  "substitute(NODE, MU) for a subquery NODE inside EXISTS (SPARQL 1.1
section 18.6): every variable bound in MU is restricted to its value.
Replacing a variable by its value where SPARQL requires a variable (the
projection, GROUP BY keys, aggregate arguments, AS) gives no valid
algebra, so the values are joined in as inline data at the subquery's
WHERE level instead, below grouping, aggregation, ordering and LIMIT,
and the variables stay variables everywhere above it. The WHERE pattern
is also substituted, so it is matched with the values known (an indexed
lookup instead of a scan). For a subquery without GROUP BY this gives
the same EXISTS results as substituting through the projection, which is
what Ariadne did before.

This follows the SPARQL 1.1 text, under which a variable the subquery
does not project is also restricted. The SPARQL CG proposal SEP-0007
would leave those alone."
  (let ((table (make-alg-table (mapcar #'car mu) (list (mapcar #'cdr mu)))))
    (labels ((inject (n)
               (typecase n
                 (alg-project (make-alg-project (alg-project-vars n) (inject (alg-project-pattern n))))
                 (alg-distinct (make-alg-distinct (inject (alg-distinct-pattern n))))
                 (alg-slice (make-alg-slice (inject (alg-slice-pattern n))
                                            (alg-slice-start n) (alg-slice-length n)))
                 (alg-order (make-alg-order (alg-order-conditions n) (inject (alg-order-pattern n))))
                 (alg-extend (make-alg-extend (inject (alg-extend-pattern n))
                                              (alg-extend-var n) (alg-extend-expr n)))
                 (alg-filter (make-alg-filter (alg-filter-expr n) (inject (alg-filter-pattern n))))
                 (alg-agg-join
                  (let* ((old (alg-agg-join-group-node n))
                         (new (make-alg-group (alg-group-keys old) (inject (alg-group-pattern old)))))
                    (make-agg-join
                     (mapcar (lambda (pair)
                               (let ((a (cdr pair)))
                                 (cons (car pair)
                                       (make-alg-aggregation (alg-aggregation-exprlist a)
                                                             (alg-aggregation-func a)
                                                             (alg-aggregation-scalarvals a)
                                                             (alg-aggregation-distinct-p a)
                                                             new))))
                             (alg-agg-join-aggregations n))
                     new)))
                 (t (make-join table (substitute-algebra n mu))))))
      (inject node))))

(defun subst-var-in-term (term mu)
  "If term is a variable bound in μ, return its value; otherwise return term."
  (if (variable-p term)
      (let ((b (assoc term mu)))
        (if (and b (cdr b)) (cdr b) term))
      term))
(defun eval-minus-node (omega1 omega2)
  "Minus(Ω1, Ω2) — Section 18.5 definition."
  (remove-if
   (lambda (mu1)
     (some (lambda (mu2)
             (and (mappings-compatible-p mu1 mu2)
                  ;; Additional restriction: domains must overlap
                  (let ((dom1 (remove nil (mapcar #'car mu1)))
                        (dom2 (remove nil (mapcar #'car mu2))))
                    (intersection dom1 dom2 :test #'equal))))
           omega2))
   omega1))

(defvar *sparql-extend-vars* nil
  "While a query is evaluated: an EQ hash set of the variables Extend
(BIND, SELECT expressions) has bound so far.")
(defvar *sparql-bnode-tables* nil
  "While a query is evaluated: an EQ hash table from a solution (see
SPARQL-SOLUTION-BNODE-TABLE) to its BNODE(str) table.")

(defun sparql-solution-bnode-table (mu)
  "The BNODE(str) table of solution MU. Consecutive Extend nodes add their
bindings at the front of MU, so MU without its leading Extend bindings is
the same object for all of them: that tail identifies the solution."
  (when *sparql-bnode-tables*
    (let ((tail mu))
      (loop while (and tail (gethash (car (first tail)) *sparql-extend-vars*))
            do (setf tail (rest tail)))
      (or (gethash tail *sparql-bnode-tables*)
          (setf (gethash tail *sparql-bnode-tables*) (make-hash-table :test 'equal))))))

(defun eval-extend-node (omega var expr graph dataset)
  "Extend(Ω, var, expr). When expr raises an error or has no value, μ is
kept without a binding for var (SPARQL 1.1 section 18.5, Extend), so a
later pattern can still bind it. EXISTS in expr is evaluated per μ."
  (let ((has-exists (some #'alg-exists-p (flatten-expr expr))))
    (when *sparql-extend-vars* (setf (gethash var *sparql-extend-vars*) t))
    (mapcar (lambda (mu)
              (if (assoc var mu)
                  mu ; undefined when var in dom(μ)
                  (multiple-value-bind (val ok)
                      (handler-case
                          (let ((*sparql-bnodes* (sparql-solution-bnode-table mu)))
                          (values (safe-eval (subst-vars (if has-exists
                                                             (resolve-exists-in-expr expr mu graph dataset)
                                                             expr)
                                                         mu))
                                  t))
                        (error () (values nil nil)))
                    (if (and ok val) (acons var val mu) mu))))
            omega)))

(defun eval-project-node (omega vars)
  "Project(Ω, PV)"
  (mapcar (lambda (mu)
            (remove-if-not (lambda (b) (member (car b) vars :test #'equal)) mu))
          omega))

(defun eval-slice-node (omega start length)
  "Slice(Ω, start, length)"
  (let ((seq (nthcdr (or start 0) omega)))
    (if length
        (subseq seq 0 (min length (length seq)))
        seq)))

(defun eval-order-node (omega conditions)
  "OrderBy(Ω, conditions) (15.1). A condition is a variable, an
expression, or (ASC e) / (DESC e). Keys are compared as RDF terms
(SPARQL-TERM<: unbound first, then blank nodes, IRIs, literals); a key
whose expression raises an error counts as unbound. Ties keep their
order (stable sort)."
  (let ((conds (mapcar (lambda (c)
                         (if (and (consp c) (symbolp (car c))
                                  (member (symbol-name (car c)) '("ASC" "DESC") :test #'string-equal))
                             (cons (if (sym-name-equal (car c) "DESC") :desc :asc) (second c))
                             (cons :asc c)))
                       conditions)))
    (stable-sort (copy-list omega)
                 (lambda (a b)
                   (dolist (c conds nil)
                     (let ((va (eval-order-key (cdr c) a))
                           (vb (eval-order-key (cdr c) b)))
                       (when (eq (car c) :desc) (rotatef va vb))
                       (cond ((sparql-term< va vb) (return t))
                             ((sparql-term< vb va) (return nil)))))))))

(defun eval-order-key (cond mu)
  (if (variable-p cond)
      (lookup-binding cond mu)
      (handler-case (let ((*sparql-semantics* t)) (safe-eval (subst-vars cond mu)))
        (error () nil))))

(defun eval-table-node (node)
  "Inline data — VALUES."
  (let ((vars (alg-table-vars node)))
    (mapcar (lambda (row)
              (loop for var in vars for val in row
                    when val collect (cons var val)))
            (alg-table-rows node))))

(defun eval-graph-node (node dataset)
  "GRAPH evaluation (Section 18.6)."
  (let ((name (alg-graph-name node))
        (pattern (alg-graph-pattern node)))
    (if (variable-p name)
        (let ((results nil))
          (dolist (ng (dataset-named-graphs dataset) results)
            (let ((sub (eval-algebra pattern (cdr ng) dataset)))
              (dolist (mu sub)
                (let ((existing (assoc name mu)))
                  (if (and existing (cdr existing))
                      ;; Variable already bound — check compatibility
                      (when (equal (cdr existing) (car ng))
                        (push mu results))
                      ;; Not bound — add binding
                      (push (acons name (car ng) mu) results)))))))
        (let ((g (dataset-get-graph dataset name)))
          (if g (eval-algebra pattern g dataset) nil)))))


(defun eval-service-node (node)
  "SERVICE <url> { patterns } — federated query via HTTP.
   Reuses query-remote-sparql from the old engine."
  (let* ((url (alg-service-url node))
         (patterns (alg-service-patterns node))
         (vars (collect-variables patterns))
         (query-str (patterns-to-sparql patterns vars))
         (remote-results (query-remote-sparql url query-str)))
    (mapcar (lambda (row)
              (mapcar #'cons vars row))
            remote-results)))
(defun eval-path-node (node graph)
  "Property path — delegates to existing path evaluator.
   Handles unbound start/target by iterating graph nodes."
  (let* ((s (alg-path-subject node))
         (o (alg-path-object node))
         (pe (alg-path-path-expr node))
         (op (first pe))
         (bound-s (not (variable-p s)))
         (bound-o (and o (not (variable-p o)))))
    (cond
      ;; Both bound or start bound: call directly
      (bound-s
       (let ((pairs (execute-path graph s op pe (if bound-o o nil)))
             (results nil)
             ;; Sequence/alt paths preserve multiplicity; *, ?, + deduplicate
             (dedup (member (symbol-name op) '("*" "?" "+" "ZEROORONE") :test #'string-equal)))
         (dolist (pair pairs results)
           (let ((mu nil))
             (when (variable-p s) (push (cons s (car pair)) mu))
             (when (and o (variable-p o)) (push (cons o (cdr pair)) mu))
             (if dedup
                 (pushnew mu results :test #'equal)
                 (push mu results))))))
      ;; Unbound start, bound target: try target + all nodes
      (bound-o
       (let ((starts (cons o (all-nodes graph)))
             (results nil))
         (dolist (start (remove-duplicates starts :test #'equal))
           (let ((pairs (execute-path graph start op pe o)))
             (dolist (pair pairs)
               (let ((mu nil))
                 (when (variable-p s) (push (cons s (car pair)) mu))
                 (when (variable-p o) (push (cons o (cdr pair)) mu))
                 (pushnew mu results :test #'equal)))))
         results))
      ;; Both unbound: all nodes as starts. With the same variable at both
      ;; ends (?x P ?x), a solution can bind it only once, so only pairs
      ;; whose start and end are the same node are solutions.
      (t
       (let ((results nil)
             (same-var (eq s o)))
         (dolist (start (all-nodes graph))
           (let ((pairs (execute-path graph start op pe nil)))
             (dolist (pair pairs)
               (cond
                 (same-var
                  (when (equal (car pair) (cdr pair))
                    (pushnew (list (cons s (car pair))) results :test #'equal)))
                 (t
                  (let ((mu nil))
                    (when (variable-p s) (push (cons s (car pair)) mu))
                    (when (variable-p o) (push (cons o (cdr pair)) mu))
                    (pushnew mu results :test #'equal)))))))
         results)))))

(defun eval-group-node (node graph dataset)
  "Group(exprlist, Ω) → hash {key → list-of-solutions}.
   Section 18.5.1: Group evaluates exprlist against each μ to produce keys."
  (let* ((omega (eval-algebra (alg-group-pattern node) graph dataset))
         (keys (alg-group-keys node))
         (groups (make-hash-table :test 'equal)))
    (dolist (mu omega)
      (let ((key (mapcar (lambda (k)
                           (if (variable-p k)
                               (lookup-binding k mu)
                               (handler-case (safe-eval (subst-vars k mu))
                                 (error () :error))))
                         keys)))
        (push mu (gethash key groups))))
    ;; Per spec: implicit grouping (constant key like 1) always produces
    ;; at least one group, even if Ω is empty
    (when (and (null omega)
               (every (lambda (k) (not (variable-p k))) keys))
      (let ((key (mapcar (lambda (k) (handler-case (safe-eval k) (error () k))) keys)))
        (setf (gethash key groups) nil)))
    groups))

(defun eval-aggregation (agg-node graph dataset)
  "Aggregation(exprlist, func, scalarvals, {key→Ω}) → hash {key → scalar}.
   Section 18.5.1."
  (let* ((grouped (eval-group-node (alg-aggregation-group-node agg-node) graph dataset))
         (exprlist (alg-aggregation-exprlist agg-node))
         (func (alg-aggregation-func agg-node))
         (scalarvals (alg-aggregation-scalarvals agg-node))
         (distinct-p (alg-aggregation-distinct-p agg-node))
         (result (make-hash-table :test 'equal)))
    (maphash
     (lambda (key omega-k)
       ;; M(Ω) = { ListEval(exprlist, μ) | μ in Ω }
       (let ((m (mapcar (lambda (mu)
                          (mapcar (lambda (e)
                                    (if (and (symbolp e) (sym-name-equal e "*"))
                                        mu  ; COUNT(*) special case
                                        (handler-case
                                            (let ((v (if (variable-p e)
                                                         (lookup-binding e mu)
                                                         (safe-eval (subst-vars e mu)))))
                                              v)
                                          (error () :error))))
                                  exprlist))
                        omega-k)))
         ;; Apply DISTINCT if specified
         (when distinct-p
           (setf m (remove-duplicates m :test #'equal)))
         ;; F(Ω) = func(M(Ω), scalarvals)
         (setf (gethash key result)
               (apply-set-function func m scalarvals (length omega-k)))))
     grouped)
    result))

(defun sparql-sum (vals)
  "Sum of numeric terms VALS with SPARQL type promotion; \"0\"^^xsd:integer
for no values; an error for a non-numeric value."
  (let ((*sparql-semantics* t))
    (reduce (lambda (acc v) (sparql-arithmetic '+ (list acc v)))
            vals :initial-value (intern-literal 0 +xsd-integer+))))

(defun sparql-term-rank (x)
  "ORDER BY order of term kinds (15.1): unbound, blank nodes, IRIs, literals."
  (cond ((null x) 0)
        ((and (stringp x) (> (length x) 1) (string= "_:" x :end2 2)) 1)
        ((and (stringp x) (not (rdf-literal-p x))) 2)
        (t 3)))

(defun sparql-term< (a b)
  "Total order of terms for MIN / MAX: by kind (SPARQL-TERM-RANK), numbers
by value (NaN before every other number), then by lexical form."
  (let ((ra (sparql-term-rank a)) (rb (sparql-term-rank b)))
    (if (/= ra rb)
        (< ra rb)
        (let ((na (sparql-numeric-type a)) (nb (sparql-numeric-type b)))
          (cond ((and na nb) (multiple-value-bind (x y) (sparql-promoted-values a b na nb)
                               (cond ((xsd-nan-p x) (not (xsd-nan-p y)))
                                     ((xsd-nan-p y) nil)
                                     (t (< x y)))))
                (na t)
                (nb nil)
                (t (string< (sparql-lexical-form a) (sparql-lexical-form b))))))))

(defun apply-set-function (func m scalarvals group-size)
  "Apply a SPARQL set function. Section 18.5.1.1-8.
   M is a list of value-lists (from ListEval). Flatten first."
  (let* ((flat (loop for row in m append row))
         ;; Remove errors
         (clean (remove :error flat))
         (fname (if (symbolp func) (symbol-name func) func)))
    (cond
      ;; COUNT — Section 18.5.1.2
      ((string-equal fname "COUNT")
       ;; Special case: COUNT(*) uses group size
       (if (and (first (first m)) (not (atom (first (first m)))))
           group-size  ; COUNT(*) — m contains full solution mappings
           (length clean)))
      ;; SUM, AVG, MIN, MAX — Sections 18.5.1.3-6. An error in an
      ;; input value makes the aggregate an error (no value); an unbound
      ;; input is skipped. Values keep their RDF type.
      ((member fname '("SUM" "AVG" "MIN" "MAX") :test #'string-equal)
       (let ((vals (remove nil flat)))
         (handler-case
             (cond
               ((member :error vals) nil)
               ((string-equal fname "SUM") (sparql-sum vals))
               ((string-equal fname "AVG")
                (if vals
                    (sparql-arithmetic '/ (list (sparql-sum vals) (intern-literal (length vals) +xsd-integer+)))
                    (intern-literal 0 +xsd-integer+)))
               ((null vals) nil)          ; MIN({}) and MAX({}) are errors
               ((string-equal fname "MIN") (reduce (lambda (a b) (if (sparql-term< b a) b a)) vals))
               (t (reduce (lambda (a b) (if (sparql-term< a b) b a)) vals)))
           (error () nil))))
      ;; GROUP_CONCAT — Section 18.5.1.7: a simple literal
      ((string-equal fname "GROUP_CONCAT")
       (let ((sep (or (cdr (assoc "separator" scalarvals :test #'string-equal)) " "))
             (strs (mapcar #'sparql-lexical-form (remove nil clean))))
         (intern-literal (format nil "~{~A~}" (loop for (s . rest) on strs collect s when rest collect sep))
                         +xsd-string+)))
      ;; SAMPLE — Section 18.5.1.8
      ((string-equal fname "SAMPLE")
       (first clean))
      (t (error "Unknown aggregate: ~A" func)))))

(defun eval-agg-join-node (node graph dataset)
  "AggregateJoin(A1,...,An) — Section 18.5.1.
   Combines multiple aggregation results into solution mappings."
  (let* ((aggs (alg-agg-join-aggregations node))
         (group-node (alg-agg-join-group-node node))
         (grouped (eval-group-node group-node graph dataset))
         (group-keys (alg-group-keys group-node))
         (results nil))
    (if (null aggs)
        ;; GROUP BY without aggregates — one row per group key
        (maphash
         (lambda (key _)
           (declare (ignore _))
           (let ((mu nil))
             (loop for k in group-keys for v in key do
               (when (variable-p k) (push (cons k v) mu)))
             (push mu results)))
         grouped)
        ;; With aggregates — evaluate each, combine
        (let ((agg-results (mapcar (lambda (a)
                                     (cons (car a) (eval-aggregation (cdr a) graph dataset)))
                                   aggs)))
          ;; Gather all keys from the group
          (maphash
           (lambda (key _)
             (declare (ignore _))
             (let ((mu nil))
               ;; Add group key bindings
               (loop for k in group-keys for v in key do
                 (when (variable-p k) (push (cons k v) mu)))
               ;; Add aggregate bindings
               (dolist (ar agg-results)
                 (let ((val (gethash key (cdr ar))))
                   (push (cons (car ar) val) mu)))
               (push mu results)))
           grouped)))
    results))

;;; ============================================================
;;; Dataset abstraction
;;; ============================================================

(defun make-dataset (default-graph &optional named-graphs)
  "Create a dataset: (default-graph . ((name . graph) ...))"
  (cons default-graph named-graphs))

(defun dataset-default-graph (ds) (car ds))
(defun dataset-named-graphs (ds) (cdr ds))
(defun dataset-get-graph (ds name)
  (cdr (assoc name (cdr ds) :test #'equal)))

;;; ============================================================
;;; Translation: parsed query → algebra tree (Section 18.2.2)
;;; ============================================================

(defun translate-query (parsed-expr)
  "Translate a parsed SPARQL query into an algebra tree.
   Returns (values algebra-node query-form vars)."
  (let* ((form (first parsed-expr))  ; SELECT, ASK, CONSTRUCT, etc.
         (form-name (symbol-name form)))
    (cond
      ((or (string-equal form-name "SELECT")
           (string-equal form-name "SELECT-DISTINCT"))
       (translate-select parsed-expr))
      ((string-equal form-name "ASK")
       (translate-ask parsed-expr))
      ((string-equal form-name "CONSTRUCT")
       (translate-construct parsed-expr))
      ((string-equal form-name "DESCRIBE")
       (values parsed-expr :describe nil))
      (t (error "Unknown query form: ~A" form)))))

(defun translate-select (expr)
  "Translate SELECT query. Returns (values algebra :select vars)."
  (let* ((form (first expr))
         (vars (second expr))
         (body (cddr expr))
         (distinct-p (sym-name-equal form "SELECT-DISTINCT"))
         ;; Extract clauses
         (where-clause nil)
         (group-by nil)
         (group-exprs nil)
         (having nil)
         (order-by nil)
         (limit-n nil)
         (offset-n nil)
         (projections nil)
         (values-clause nil))
    (dolist (clause body)
      (let ((tag (and (consp clause) (first clause))))
        (when tag
          (cond
            ((sym-name-equal tag "WHERE") (setf where-clause (rest clause)))
            ((sym-name-equal tag "PROJECT")
             (push (list (second clause) (third clause)) projections))
            ((sym-name-equal tag "GROUP-BY") (setf group-by (second clause)))
            ((sym-name-equal tag "GROUP-BY-MULTI") (setf group-by (second clause)))
            ((sym-name-equal tag "GROUP-BY-EXPR")
             (setf group-by (second clause))
             (push (list (second clause) (third clause)) group-exprs))
            ((sym-name-equal tag "HAVING")
             (setf having (second clause)))
            ((sym-name-equal tag "ORDER-BY") (setf order-by (second clause)))
            ((sym-name-equal tag "LIMIT") (setf limit-n (second clause)))
            ((sym-name-equal tag "OFFSET") (setf offset-n (second clause)))
            ((sym-name-equal tag "VALUES") (setf values-clause (rest clause)))
            ;; OPTIONAL, UNION, MINUS etc. are inside WHERE
            ;; FILTER is top-level — append to WHERE for translate-group
            ((sym-name-equal tag "FILTER")
             (dolist (f (rest clause))
               (setf where-clause (append where-clause (list (list 'filter f))))))
            ))))
    ;; Step 1: Translate the WHERE group graph pattern
    ;; All group elements (triples, OPTIONAL, MINUS, UNION, etc.) are in where-clause in parse order
    (let ((pattern (translate-group where-clause)))
      ;; Step 2: GROUP BY expressions — add Extend nodes
      (dolist (ge (nreverse group-exprs))
        (setf pattern (make-alg-extend pattern (first ge) (second ge))))
      ;; Step 3: Implicit grouping if aggregates used without GROUP BY
      (when (and (null group-by)
                 (or (some (lambda (p) (contains-aggregate-p (second p))) projections)
                     (and having (contains-aggregate-p having))))
        (setf group-by (list 1)))
      ;; Step 4: GROUP BY + Aggregation + AggregateJoin (Section 18.2.4.1)
      (when group-by
        (let* ((group-keys (if (listp group-by) group-by (list group-by)))
               (group-node (make-alg-group group-keys pattern))
               (agg-pairs nil)
               (agg-counter 0)
               (extend-pairs nil))
          ;; For each aggregate in projections, create an Aggregation node
          (dolist (proj projections)
            (let ((alias (first proj))
                  (expr (second proj)))
              (when (aggregate-expr-p expr)
                (incf agg-counter)
                (let* ((fn-name (symbol-name (car expr)))
                       (distinct-p (search "DISTINCT" fn-name))
                       (base-fn (if distinct-p
                                    (subseq fn-name 0 (search "-DISTINCT" fn-name))
                                    fn-name))
                       (agg-var (cadr expr))
                       (sep (caddr expr))
                       (scalarvals (when sep (list (cons "separator"
                                                        (if (rdf-literal-p sep)
                                                            (rdf-literal-value sep)
                                                            sep)))))
                       (exprlist (if (and (symbolp agg-var) (sym-name-equal agg-var "*"))
                                     (list '*)
                                     (list agg-var)))
                       (agg (make-alg-aggregation exprlist base-fn scalarvals distinct-p group-node)))
                  (push (cons alias agg) agg-pairs)))))
          ;; Non-aggregate projections that reference group vars → Extend
          ;; later. Aggregates nested inside them, e.g. (MIN(?p) + MAX(?p)) / 2,
          ;; become Aggregation nodes too, like those in HAVING.
          (dolist (proj projections)
            (unless (aggregate-expr-p (second proj))
              (multiple-value-bind (new-e new-pairs new-c)
                  (replace-aggregates-with-vars (second proj) group-node agg-pairs agg-counter)
                (setf agg-pairs new-pairs agg-counter new-c)
                (push (list (first proj) new-e) extend-pairs))))
          ;; Also scan HAVING for aggregates and create Aggregation nodes
          ;; (HAVING is the parser's list of conditions, HavingCondition+)
          (when having
            (let ((new-having nil))
              (dolist (h having)
                (multiple-value-bind (new-h new-pairs new-c)
                    (replace-aggregates-with-vars h group-node agg-pairs agg-counter)
                  (setf agg-pairs new-pairs agg-counter new-c)
                  (push new-h new-having)))
              (setf having (nreverse new-having))))
          (if agg-pairs
              ;; Build AggregateJoin
              (progn
                (setf pattern (make-agg-join (nreverse agg-pairs) group-node))
                ;; Apply Extend for non-aggregate projections
                (dolist (ep (nreverse extend-pairs))
                  (setf pattern (make-alg-extend pattern (first ep) (translate-filter-expr (second ep))))))
              ;; GROUP BY without aggregates — just group and take one per group
              (setf pattern (make-agg-join nil group-node)))))
      ;; Step 5: HAVING, one Filter per condition. HAVING is always the list
      ;; of conditions, and a condition can be an atom (a variable, a
      ;; constant, or the variable an aggregate alone became above)
      (dolist (h having)
        (setf pattern (make-alg-filter h pattern)))
      ;; Step 6: Post-query VALUES
      (when values-clause
        (let ((table (make-alg-table (first values-clause) (second values-clause))))
          (setf pattern (make-join pattern table))))
      ;; Step 7: SELECT expressions (Extend for non-grouped computed columns),
      ;; in source order (PROJECTIONS is already in source order), so an
      ;; expression can use a variable bound by an earlier one
      (when (null group-by)
        (dolist (proj projections)
          (unless (aggregate-expr-p (second proj))
            (setf pattern (make-alg-extend pattern (first proj) (translate-filter-expr (second proj)))))))
      ;; Step 8: Solution modifiers
      (when order-by
        (setf pattern (make-alg-order (if (listp order-by) order-by (list order-by)) pattern)))
      ;; Projection
      (let ((pv (if (or (eq vars '*) (equal vars '("*")))
                     nil  ; SELECT * — no projection
                     vars)))
        (when pv
          (setf pattern (make-alg-project pv pattern))))
      ;; DISTINCT
      (when distinct-p
        (setf pattern (make-alg-distinct pattern)))
      ;; OFFSET/LIMIT
      (when (or offset-n limit-n)
        (setf pattern (make-alg-slice pattern
                                      (when offset-n (if (numberp offset-n) offset-n (parse-integer (princ-to-string offset-n))))
                                      (when limit-n (if (numberp limit-n) limit-n (parse-integer (princ-to-string limit-n)))))))
      (values pattern :select vars))))

(defun sparql-solution-modifier-clause-p (clause)
  "Is CLAUSE of a parsed query a solution modifier (GROUP BY, HAVING,
ORDER BY, LIMIT, OFFSET) or a VALUES clause after the WHERE clause?"
  (and (consp clause) (symbolp (car clause))
       (member (symbol-name (car clause))
               '("GROUP-BY" "GROUP-BY-MULTI" "GROUP-BY-EXPR" "GROUP-BY-EXPR-ONLY"
                 "HAVING" "ORDER-BY" "LIMIT" "OFFSET" "VALUES")
               :test #'string-equal)))

(defun translate-ask (expr)
  "Translate ASK query. With solution modifiers or VALUES after the WHERE
clause, the solutions are those of SELECT * with the same clauses."
  (when (some #'sparql-solution-modifier-clause-p (rest expr))
    (return-from translate-ask
      (values (translate-select (list* 'select (list "*") (rest expr))) :ask nil)))
  (let* ((body (rest expr))
         (where-clause nil)
         (filters nil))
    (dolist (clause body)
      (let ((tag (and (consp clause) (first clause))))
        (cond
          ((and tag (sym-name-equal tag "WHERE")) (setf where-clause (rest clause)))
          ((and tag (sym-name-equal tag "FILTER")) (setf filters (rest clause)))
          ((and tag (sym-name-equal tag "BIND")) nil) ; handled in WHERE
          )))
    (let ((pattern (translate-group (append where-clause
                                           (mapcar (lambda (f) (list 'filter f)) filters)))))
      (values pattern :ask nil))))

(defun translate-construct (expr)
  "Translate CONSTRUCT query. With solution modifiers or VALUES after the
WHERE clause, the solutions are those of SELECT * with the same clauses."
  (let ((template (second expr))
        (where-clause nil))
    (when (some #'sparql-solution-modifier-clause-p (cddr expr))
      (return-from translate-construct
        (values (translate-select (list* 'select (list "*") (cddr expr))) :construct template)))
    (dolist (clause (cddr expr))
      (when (and (consp clause) (sym-name-equal (first clause) "WHERE"))
        (setf where-clause (rest clause))))
    (let ((pattern (translate-group where-clause)))
      (values pattern :construct template))))

;;; ============================================================
;;; Translate Group Graph Pattern (Section 18.2.2.6)
;;; ============================================================

(defun group-syntax-vars (elements)
  "Variables written anywhere in the parsed group ELEMENTS, including
nested groups, subqueries and filters, or :UNKNOWN if the group calls
RAND, UUID, STRUUID or BNODE, which return a new value per call. A
superset of the variables the group's EXISTS result can depend on (see
ALG-EXISTS-VARS)."
  (let ((vars nil))
    (labels ((walk (x)
               (cond ((variable-p x) (pushnew x vars :test #'eq))
                     ((consp x)
                      (when (and (symbolp (car x))
                                 (member (symbol-name (car x)) '("RAND" "UUID" "STRUUID" "BNODE")
                                         :test #'string-equal))
                        (return-from group-syntax-vars :unknown))
                      (walk (car x))
                      (walk (cdr x))))))
      (walk elements))
    (nreverse vars)))

(defun filter-free-vars (expr)
  "Collect every SPARQL variable mentioned anywhere in a filter expression,
for the filter-pushdown eligibility check in TRANSLATE-GROUP. Only
meaningful for expressions that don't embed an ALG-EXISTS node (checked
separately by the caller): an EXISTS's own locally-bound variables aren't
free in the outer scope, and telling those apart from genuinely-correlated
ones needs real analysis, so a filter containing EXISTS/NOT-EXISTS is
simply never considered for pushdown."
  (cond ((null expr) nil)
        ((variable-p expr) (list expr))
        ((atom expr) nil)
        (t (append (filter-free-vars (car expr)) (filter-free-vars (cdr expr))))))

(defun element-safe-bound-vars (e)
  "Variables that group element E binds in every solution it produces, for
the filter-pushdown check in TRANSLATE-GROUP: plain triples and
property-path triples only. VALUES can leave a variable unbound (UNDEF),
and so can BIND when its expression raises an error; OPTIONAL, MINUS,
UNION, GRAPH, EXISTS/NOT-EXISTS, SUBQUERY, nested GROUP and SERVICE are
left out too. A filter that needs a variable bound only by one of those
is applied at the end of the group, as without pushdown."
  (cond
    ;; Property path triple: (s (path-op ...) o)
    ((and (consp e) (= 3 (length e))
          (consp (second e)) (symbolp (first (second e))))
     (remove-if-not #'variable-p (list (first e) (third e))))
    ;; Plain triple pattern
    ((and (consp e) (= 3 (length e)))
     (remove-if-not #'variable-p e))
    (t nil)))

(defun translate-group (elements)
  "Translate a group graph pattern into an algebra node.
   Implements the algorithm from Section 18.2.2.6.

   FILTERs are pushed down to the earliest point in this same group where
   all of their variables are already bound by a preceding triple,
   property-path triple (ELEMENT-SAFE-BOUND-VARS).
   Applying a filter there instead of at the end of the group can only
   discard the same rows sooner: a FILTER's truth value depends only on
   the bindings it mentions, not on where it is written or evaluated, so
   this never changes the result, it only avoids building large
   intermediate joins that the filter would have pruned anyway. A filter
   that embeds EXISTS/NOT-EXISTS, or whose variables are only bound by
   something not in that safe list (OPTIONAL, UNION, GRAPH, ...), is
   applied at the end of the group exactly as before pushdown existed."
  (when (null elements) (return-from translate-group nil))
  (let ((filters nil)
        (pushdown-candidates nil)
        (g nil))  ; starts as empty pattern (nil = Ω0)
    ;; First pass: collect FILTERs (they apply to the whole group)
    ;; and translate EXISTS/NOT-EXISTS within them
    (let ((non-filter-elements nil))
      (dolist (e elements)
        (if (and (consp e) (symbolp (car e)) (sym-name-equal (car e) "FILTER"))
            (dolist (f (rest e))
              (push (translate-filter-expr f) pushdown-candidates))
            (push e non-filter-elements)))
      (setf non-filter-elements (nreverse non-filter-elements))
      (setf pushdown-candidates (nreverse pushdown-candidates))
      ;; For each element, the variables mentioned anywhere in the elements
      ;; strictly after it — used below to avoid splitting a run of triples
      ;; that would otherwise stay in one BGP just to apply a filter early.
      (let ((suffix-vars-list
              (let ((acc nil) (result nil))
                (dolist (e (reverse non-filter-elements))
                  (push acc result)
                  (setf acc (union (filter-free-vars e) acc :test #'eq)))
                result)))
      ;; Second pass: process each element in order
      ;; Adjacent triple patterns are collected into a single BGP (Section 18.2.2.5)
      (let ((pending-triples nil)
            (pending-vars nil)
            (bound-vars nil))
        (flet ((flush-bgp ()
                 (when pending-triples
                   (setf g (make-join g (make-bgp (nreverse pending-triples))))
                   (setf pending-triples nil)
                   (setf pending-vars nil))))
      (loop for e in non-filter-elements
            for later-vars in suffix-vars-list
            do
        (cond
          ;; OPTIONAL {P}
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "OPTIONAL"))
           (flush-bgp)
           (let* ((inner (translate-group (rest e)))
                  ;; If inner is Filter(F, A) — extract F for LeftJoin. Only a
                  ;; FILTER of the OPTIONAL's own group: one from a nested
                  ;; { ... FILTER } only looks like that after simplification
                  ;; and must not see the variables outside its group.
                  (own-filter-p (some (lambda (x) (and (consp x) (symbolp (car x))
                                                       (sym-name-equal (car x) "FILTER")))
                                      (rest e)))
                  (filter-expr (when (and own-filter-p (alg-filter-p inner)) (alg-filter-expr inner)))
                  (inner-pattern (if filter-expr (alg-filter-pattern inner) inner)))
             (setf g (make-left-join g inner-pattern (or filter-expr t)))))
          ;; MINUS {P}
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "MINUS"))
           (flush-bgp)
           (setf g (make-alg-minus g (translate-group (rest e)))))
          ;; BIND (expr AS var)
          ((and (consp e) (symbolp (car e))
                (or (sym-name-equal (car e) "BIND")
                    (sym-name-equal (car e) "INLINE-BIND")))
           (flush-bgp)
           (setf g (make-alg-extend g (second e) (translate-filter-expr (third e)))))
          ;; VALUES
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "VALUES"))
           (flush-bgp)
           (let ((table (make-alg-table (second e) (third e))))
             (setf g (make-join g table))))
          ;; UNION
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "UNION"))
           (flush-bgp)
           (let ((branches (rest e)))
             (let ((u (translate-group (first branches))))
               (dolist (b (rest branches))
                 (setf u (make-alg-union u (translate-group b))))
               (setf g (make-join g u)))))
          ;; GRAPH
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "GRAPH"))
           (flush-bgp)
           (let* ((name (second e))
                  (body (third e))
                  (inner (translate-group (if (and (consp body) (consp (first body)))
                                             body (list body)))))
             (setf g (make-join g (make-alg-graph name inner)))))
          ;; NOT-EXISTS (as pattern, not in filter)
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "NOT-EXISTS"))
           (flush-bgp)
           (push (make-alg-exists (translate-group (rest e)) t (group-syntax-vars (rest e))) filters))
          ;; EXISTS (as pattern, not in filter)
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "EXISTS"))
           (flush-bgp)
           (push (make-alg-exists (translate-group (rest e)) nil (group-syntax-vars (rest e))) filters))
          ;; SUBQUERY
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "SUBQUERY"))
           (flush-bgp)
           (multiple-value-bind (sub-alg) (translate-query (second e))
             (setf g (make-join g sub-alg))))
          ;; Nested GROUP { ... }
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "GROUP"))
           (flush-bgp)
           (setf g (make-join g (translate-group (rest e)))))
          ;; SERVICE <url> { patterns }
          ((and (consp e) (symbolp (car e)) (sym-name-equal (car e) "SERVICE"))
           (flush-bgp)
           (setf g (make-join g (make-alg-service (second e) (third e)))))
          ;; Property path pattern: (s (path-op ...) o)
          ((and (consp e) (= 3 (length e))
                (consp (second e)) (symbolp (first (second e))))
           (flush-bgp)
           (setf g (make-join g (make-alg-path (first e) (second e) (third e)))))
          ;; Triple pattern — collect into pending BGP
          ((and (consp e) (= 3 (length e)))
           (push e pending-triples)
           (dolist (v (remove-if-not #'variable-p e)) (pushnew v pending-vars :test #'eq)))
          ;; Unknown — skip
          (t nil))
        ;; Filter pushdown: apply any pending candidate whose variables are
        ;; now all bound, as soon as possible after this element — but only
        ;; if flushing the still-pending triples now wouldn't cut them off
        ;; from a later element that also needs one of their variables
        ;; (that would turn one jointly-matched, binding-threaded BGP into
        ;; two independently-evaluated, nested-loop-joined ones, each
        ;; missing the other's constraints — see 2026-12-30
        ;; pushdown-splits-bgp).
        (dolist (v (element-safe-bound-vars e)) (pushnew v bound-vars :test #'eq))
        (when (and pushdown-candidates (null (intersection pending-vars later-vars :test #'eq)))
          (let ((still-pending nil))
            (dolist (f pushdown-candidates)
              (if (and (not (some #'alg-exists-p (flatten-expr f)))
                       (subsetp (filter-free-vars f) bound-vars :test #'eq))
                  (progn (flush-bgp) (setf g (make-alg-filter f g)))
                  (push f still-pending)))
            (setf pushdown-candidates (nreverse still-pending)))))
      ;; Flush any remaining pending triples
      (flush-bgp)))))
    ;; Apply any FILTER-clause filters that never became eligible for
    ;; pushdown (e.g. they reference a variable only OPTIONAL/UNION binds,
    ;; or they embed EXISTS/NOT-EXISTS)
    (dolist (f pushdown-candidates)
      (setf g (make-alg-filter f g)))
    ;; Apply EXISTS/NOT-EXISTS-as-pattern filters (always at the end, as before)
    (dolist (f (nreverse filters))
      (setf g (make-alg-filter f g)))
    ;; Simplification: Join(nil, A) → A
    (simplify-algebra g)))

(defun simplify-algebra (node)
  "Simplification step (Section 18.2.2.8): remove joins with empty BGP."
  (cond
    ((null node) nil)
    ((alg-join-p node)
     (let ((l (alg-join-left node))
           (r (alg-join-right node)))
       (cond
         ((null l) r)
         ((null r) l)
         ((and (alg-bgp-p l) (null (alg-bgp-triples l))) r)
         ((and (alg-bgp-p r) (null (alg-bgp-triples r))) l)
         (t node))))
    (t node)))

(defun translate-filter-expr (expr)
  "Translate filter expression, converting EXISTS/NOT-EXISTS patterns."
  (cond
    ((atom expr) expr)
    ((and (symbolp (car expr)) (sym-name-equal (car expr) "NOT-EXISTS"))
     (make-alg-exists (translate-group (rest expr)) t (group-syntax-vars (rest expr))))
    ((and (symbolp (car expr)) (sym-name-equal (car expr) "EXISTS"))
     (make-alg-exists (translate-group (rest expr)) nil (group-syntax-vars (rest expr))))
    ;; A subquery or quoted form is not an expression to translate
    ((and (symbolp (car expr))
          (member (symbol-name (car expr)) '("SUBQUERY" "QUOTE") :test #'string-equal))
     expr)
    ;; Any other compound expression: EXISTS can appear in any argument
    ;; (IF, comparisons, function calls), not only under ! && ||
    (t (mapcar #'translate-filter-expr expr))))

(defun contains-aggregate-p (expr)
  "Does EXPR call an aggregate anywhere?"
  (or (aggregate-expr-p expr)
      (and (consp expr) (some #'contains-aggregate-p expr))))

(defun aggregate-expr-p (expr)
  "Check if expression is an aggregate function call."
  (and (consp expr) (symbolp (car expr))
       (member (symbol-name (car expr))
               '("COUNT" "SUM" "AVG" "MIN" "MAX" "GROUP_CONCAT" "SAMPLE"
                 "COUNT-DISTINCT" "SUM-DISTINCT" "AVG-DISTINCT" "MIN-DISTINCT"
                 "MAX-DISTINCT" "GROUP_CONCAT-DISTINCT" "SAMPLE-DISTINCT"
                 "GROUP-CONCAT" "GROUP-CONCAT-DISTINCT")
               :test #'string-equal)))

(defun replace-aggregates-with-vars (expr group-node agg-pairs counter)
  "Walk expr, replace aggregate calls with temp variables, push Aggregation nodes.
   Returns (values new-expr new-agg-pairs new-counter)."
  (cond
    ((atom expr) (values expr agg-pairs counter))
    ((aggregate-expr-p expr)
     (incf counter)
     (let* ((temp-var (intern (format nil "?_HAVING_AGG~A" counter)))
            (fn-name (symbol-name (car expr)))
            (distinct-p (search "DISTINCT" fn-name))
            (base-fn (if distinct-p
                         (subseq fn-name 0 (search "-DISTINCT" fn-name))
                         fn-name))
            (agg-var (cadr expr))
            (sep (caddr expr))
            (scalarvals (when sep (list (cons "separator"
                                              (if (rdf-literal-p sep) (rdf-literal-value sep) sep)))))
            (exprlist (if (and (symbolp agg-var) (sym-name-equal agg-var "*"))
                          (list '*) (list agg-var)))
            (agg (make-alg-aggregation exprlist base-fn scalarvals distinct-p group-node)))
       (push (cons temp-var agg) agg-pairs)
       (values temp-var agg-pairs counter)))
    (t (multiple-value-bind (new-car ap1 c1)
           (replace-aggregates-with-vars (car expr) group-node agg-pairs counter)
         (multiple-value-bind (new-cdr ap2 c2)
             (replace-aggregates-with-vars (cdr expr) group-node ap1 c1)
           (values (cons new-car new-cdr) ap2 c2))))))

(defun replace-agg-in-expr (expr group-node agg-pairs counter)
  "Convenience wrapper — returns only the new expression, mutates agg-pairs via setf."
  (multiple-value-bind (new-expr new-pairs new-counter)
      (replace-aggregates-with-vars expr group-node agg-pairs counter)
    ;; We need to propagate the side effects back. Use a trick:
    ;; Return the new expr. Caller must capture new pairs/counter.
    ;; Actually, since we can't mutate the caller's bindings, let's just
    ;; return all three and have the caller destructure.
    (values new-expr new-pairs new-counter)))

;;; ============================================================
;;; New entry point: sparql-via-algebra
;;; ============================================================

(defun sparql-hidden-variable-p (v)
  "Is V a variable the parser made up ([] and collections, blank node
labels in patterns), which SELECT * doesn't return?"
  (let ((n (symbol-name v)))
    (some (lambda (p) (and (> (length n) (length p)) (string= p n :end2 (length p))))
          '("?_ANON" "?_COLL" "?_BN_"))))

(defun sparql-merge-dataset-graphs (iris named-graphs)
  "The RDF merge of the graphs named IRIS in NAMED-GRAPHS (13.2.2): one
graph alone is used as is; with several, blank nodes are kept apart
per graph."
  (let ((graphs (loop for iri in iris
                      for g = (cdr (assoc iri named-graphs :test #'equal))
                      when g collect g)))
    (if (= 1 (length graphs))
        (first graphs)
        (let ((merged (make-graph :name "sparql-from-merge")))
          (loop for g in graphs
                for i from 0
                do (let ((bnodes (make-hash-table :test 'equal)))
                     (flet ((term (x)
                              (if (blank-node-p x)
                                  (or (gethash x bnodes)
                                      (setf (gethash x bnodes) (format nil "_:m~D~A" i (subseq x 2))))
                                  x)))
                       (dolist (tr (get-triples g))
                         (add-triple merged (term (triple-subject tr)) (triple-predicate tr)
                                     (term (triple-object tr)))))))
          merged))))

(defun sparql-solutions (graph query-string &optional named-graphs)
  "Parse and evaluate QUERY-STRING. Returns (values solutions form vars
algebra), where SOLUTIONS are the solution mappings (alists from variable
to value) before projection to rows; FORM is :select, :ask, :construct or
:describe (DESCRIBE is not evaluated: SOLUTIONS is NIL and ALGEBRA is the
parsed query). VARS is the projection, the CONSTRUCT template, or * ."
  (let ((*package* (find-package :ariadne)))
    (sparql-evaluate-parsed (parse-sparql query-string) graph named-graphs)))

(defun sparql-evaluate-parsed (parsed graph &optional named-graphs)
  "Evaluate PARSED, a query expression as PARSE-SPARQL returns it, against
the default graph GRAPH and NAMED-GRAPHS, an alist (iri . graph). Returns
the same values as SPARQL-SOLUTIONS. SPARQL-UPDATE uses it for the WHERE
part of update operations."
  (let* ((*package* (find-package :ariadne))
         (from-clause (find-if (lambda (c) (and (consp c) (symbolp (car c))
                                                (sym-name-equal (car c) "FROM")))
                               (cddr parsed)))
         (named-clause (find-if (lambda (c) (and (consp c) (symbolp (car c))
                                                 (sym-name-equal (car c) "FROM-NAMED")))
                                (cddr parsed)))
         ;; FROM / FROM NAMED replace the dataset (13.2): the default graph
         ;; is the merge of the FROM graphs (empty without FROM), and the
         ;; named graphs are the FROM NAMED ones. IRIs are looked up in
         ;; NAMED-GRAPHS; an IRI not found there is an empty graph.
         (active-graph (if (or from-clause named-clause)
                           (sparql-merge-dataset-graphs (second from-clause) named-graphs)
                           graph))
         (ds (make-dataset active-graph
                           (if (or from-clause named-clause)
                               (loop for iri in (second named-clause)
                                     collect (cons iri (or (cdr (assoc iri named-graphs :test #'equal))
                                                           (make-graph :name iri))))
                               named-graphs))))
    (multiple-value-bind (algebra form vars) (translate-query parsed)
      (if (eq form :describe)
          (values nil form vars algebra)
          (values (let ((*sparql-semantics* t)
                        (*sparql-extend-vars* (make-hash-table :test 'eq))
                        (*sparql-bnode-tables* (make-hash-table :test 'eq)))
                    (eval-algebra algebra active-graph ds))
                  form vars algebra)))))

(defun sparql-template-term-resolver (mu &optional (new-bnode #'sparql-new-bnode))
  "A function that instantiates a CONSTRUCT or INSERT template term for
the solution MU. Blank nodes of the template ([], _:x and collection
cells, which the parser turns into ?_ variables or keeps as _:x) become
a blank node made by NEW-BNODE, the same one for the same template blank
node within MU and a new one for each call of this function (16.2)."
  (let ((row-bnodes nil))
    (lambda (term)
      (let ((v (subst-vars term mu)))
        (if (or (and (variable-p v)
                     (let ((n (symbol-name v)))
                       (and (> (length n) 1) (char= (char n 1) #\_))))
                (and (stringp v) (not (rdf-literal-p v)) (stringp term)
                     (> (length v) 1) (string= "_:" v :end2 2)))
            (or (cdr (assoc v row-bnodes :test #'equal))
                (let ((bn (funcall new-bnode)))
                  (push (cons v bn) row-bnodes)
                  bn))
            v)))))

(defun sparql-via-algebra (graph query-string &optional named-graphs)
  "Execute a SPARQL query using the algebra evaluator.
   NAMED-GRAPHS is an alist of (name . graph) pairs."
  (let ((*package* (find-package :ariadne)))
    (multiple-value-bind (results form vars algebra)
        (sparql-solutions graph query-string named-graphs)
      (case form
        (:describe (execute-describe graph algebra))
        (t
           (case form
             (:ask (not (null results)))
             (:select
           ;; Project to result rows
           (if (or (eq vars '*) (equal vars '("*")))
               (mapcar (lambda (mu)
                         (mapcar #'cdr (remove-if (lambda (b) (or (null (cdr b))
                                                                  (sparql-hidden-variable-p (car b))))
                                                  mu)))
                       results)
               (mapcar (lambda (mu)
                         (mapcar (lambda (v) (lookup-binding v mu)) vars))
                       results)))
          (:construct
           ;; Template instantiation
           (let ((tmpl (if (and vars (consp (first vars)) (= 3 (length (first vars))))
                           vars (list vars)))
                 (bnode-counter 0))
             (let ((triples nil))
               (dolist (mu results (remove-duplicates (nreverse triples) :test #'equal))
                 ;; Fresh blank nodes for each result row (16.2)
                 (let ((resolver (sparql-template-term-resolver mu)))
                   (flet ((resolve-term (term) (funcall resolver term)))
                     (dolist (tp tmpl)
                       (let ((s (resolve-term (first tp)))
                             (p (resolve-term (second tp)))
                             (o (resolve-term (third tp))))
                         (when (and s p o (not (variable-p s)) (not (variable-p p)) (not (variable-p o)))
                           (push (list s p o) triples))))))))))))))))

