;;;; query.lisp
;;;; SPARQL-like query DSL

(in-package #:ariadne)

;;; ==========================================================================
;;; Query Engine
;;; ==========================================================================

(defun sym-name-equal (sym name)
  "Compare a symbol's name to a string, case-insensitively."
  (and (symbolp sym) (string-equal (symbol-name sym) name)))

(defmethod query ((g graph) expr)
  "Execute a query expression against graph G."
  (let ((form (first expr)))
    (cond
      ((sym-name-equal form "ASK") (execute-ask g expr))
      ((sym-name-equal form "CONSTRUCT") (execute-construct g expr))
      ((sym-name-equal form "DESCRIBE") (execute-describe g expr))
      ((or (sym-name-equal form "SELECT")
           (sym-name-equal form "SELECT-DISTINCT"))
       (execute-select g expr))
      (t (error "Unknown query form: ~A" form)))))

;;; ==========================================================================
;;; ASK
;;; ==========================================================================

(defun execute-ask (g expr)
  "ASK returns T if the WHERE pattern has at least one match (after filters)."
  (let ((body (cdr expr))
        (where-patterns nil)
        (filters nil)
        (binds nil))
    (dolist (clause body)
      (let ((tag (first clause)))
        (cond
          ((sym-name-equal tag "WHERE") (setf where-patterns (rest clause)))
          ((sym-name-equal tag "FILTER") (setf filters (rest clause)))
          ((sym-name-equal tag "BIND") (push (rest clause) binds)))))
    (let ((envs (if where-patterns
                    (match-with-paths g (expand-property-paths g where-patterns))
                    (list nil))))
      (dolist (bind (nreverse binds))
        (setf envs (apply-bind envs (first bind) (second bind))))
      (when filters
        (let ((*query-graph* g))
          (setf envs (apply-filters envs filters))))
      (not (null envs)))))

;;; ==========================================================================
;;; CONSTRUCT
;;; ==========================================================================

(defun execute-construct (g expr)
  "CONSTRUCT generates triples from query results."
  (let ((template (second expr))
        (body (cddr expr))
        (where-patterns nil)
        (target-graph nil))
    (dolist (clause body)
      (let ((tag (first clause)))
        (cond
          ((sym-name-equal tag "WHERE") (setf where-patterns (rest clause)))
          ((sym-name-equal tag "INTO") (setf target-graph (second clause))))))
    (let ((envs (match-with-paths g (expand-property-paths g where-patterns)))
          (results nil))
      ;; Template: list of triples from SPARQL, or single triple from s-expr API
      (let ((tmpl (if (and (= 3 (length template))
                       (not (consp (first template))))
                      (list template)  ; single triple → wrap
                      template)))      ; already list of triples
        (dolist (env envs)
          (dolist (tp tmpl)
            (let ((s (subst-vars (first tp) env))
                  (p (subst-vars (second tp) env))
                  (o (subst-vars (third tp) env)))
              (when (and s p o (not (variable-p s)) (not (variable-p p)) (not (variable-p o)))
                (push (list s p o) results)
                (when target-graph
                  (add-triple target-graph s p o)))))))
      (remove-duplicates (nreverse results) :test #'equal))))

;;; ==========================================================================
;;; DESCRIBE
;;; ==========================================================================

(defun execute-describe (g expr)
  "DESCRIBE returns all triples about a resource."
  (let ((resource (second expr))
        (mode (third expr)))
    (if (and mode (sym-name-equal mode "SUBJECT"))
        (get-triples g :subject resource)
        ;; Default: triples where resource is subject OR object
        (let ((as-subject (get-triples g :subject resource))
              (as-object (get-triples g :object resource)))
          (remove-duplicates (append as-subject as-object))))))

;;; ==========================================================================
;;; SELECT
;;; ==========================================================================

(defun execute-select (g expr)
  "Execute a SELECT query."
  (let* ((select-clause (first expr))
         (vars (second expr))
         (body (cddr expr))
         (where-patterns nil)
         (optional-groups nil)
         (union-clauses nil)
         (filters nil)
         (binds nil)
         (not-exists-patterns nil)
         (exists-patterns nil)
         (minus-clauses nil)
         (values-clause nil)
         (graph-clause nil)
         (projections nil)
         (group-var nil)
         (group-exprs nil)
         (having-clause nil)
         (order-var nil)
         (limit-n nil)
         (offset-n nil)
         (distinct-p (sym-name-equal select-clause "SELECT-DISTINCT")))
    ;; Parse clauses
    (dolist (clause body)
      (let ((tag (first clause)))
        (cond
          ((sym-name-equal tag "WHERE") (setf where-patterns (rest clause)))
          ((sym-name-equal tag "OPTIONAL") (push (rest clause) optional-groups))
          ((sym-name-equal tag "UNION") (setf union-clauses (rest clause)))
          ((sym-name-equal tag "FILTER") (setf filters (rest clause)))
          ((sym-name-equal tag "BIND") (push (rest clause) binds))
          ((sym-name-equal tag "NOT-EXISTS") (setf not-exists-patterns (rest clause)))
          ((sym-name-equal tag "EXISTS") (setf exists-patterns (rest clause)))
          ((sym-name-equal tag "MINUS")
           (let* ((parts (rest clause))
                  (pats (remove-if (lambda (p) (and (consp p) (sym-name-equal (car p) "FILTER"))) parts))
                  (f (find-if (lambda (p) (and (consp p) (sym-name-equal (car p) "FILTER"))) parts))
                  (filts (when f (rest f))))
             (push (list pats filts) minus-clauses)))
          ((sym-name-equal tag "VALUES") (setf values-clause (rest clause)))
          ((sym-name-equal tag "GRAPH")
           (setf graph-clause (rest clause)))
          ((sym-name-equal tag "PROJECT") (push (rest clause) projections))
          ((sym-name-equal tag "GROUP-BY") (setf group-var (second clause)))
          ((sym-name-equal tag "GROUP-BY-MULTI") (setf group-var (second clause)))
          ((sym-name-equal tag "GROUP-BY-EXPR")
           (setf group-var (second clause))
           (push (list (second clause) (third clause)) group-exprs))
          ((sym-name-equal tag "HAVING")
           (let ((h (second clause)))
             ;; Normalize: single expr → list of one, list of exprs → as-is
             (setf having-clause (if (and (consp h) (consp (first h)))
                                     h (list h)))))
          ((sym-name-equal tag "ORDER-BY") (setf order-var (second clause)))
          ((sym-name-equal tag "LIMIT") (setf limit-n (second clause)))
          ((sym-name-equal tag "OFFSET") (setf offset-n (second clause))))))
    ;; Expand property paths in where-patterns
    (setf where-patterns (expand-property-paths g where-patterns))
    ;; Execute pattern matching
    (let ((envs (cond
                 (union-clauses (execute-union g union-clauses))
                 (graph-clause
                  (let* ((graph-name (first graph-clause))
                         (graph-patterns (second graph-clause))
                         (patterns-to-use (or graph-patterns where-patterns)))
                    (match-in-graph g patterns-to-use graph-name)))
                 (where-patterns (match-with-paths g where-patterns))
                 (t (list nil)))))
      ;; Apply optional patterns
      (dolist (opt-pats (nreverse optional-groups))
        (setf envs (apply-optional g envs opt-pats)))
      ;; Apply NOT EXISTS
      (when not-exists-patterns
        (setf envs (apply-not-exists g envs not-exists-patterns)))
      ;; Apply EXISTS (keep only envs where pattern matches)
      (when exists-patterns
        (setf envs (remove-if-not
                    (lambda (env)
                      (match-patterns-with-envs g exists-patterns (list env)))
                    envs)))
      ;; Apply MINUS (each clause independently)
      (dolist (mc (nreverse minus-clauses))
        (setf envs (apply-minus g envs (first mc) (second mc))))
      ;; Apply VALUES
      (when values-clause
        (setf envs (apply-values-clause envs values-clause)))
      ;; Apply BIND
      (dolist (bind (nreverse binds))
        (setf envs (apply-bind envs (first bind) (second bind))))
      ;; Apply filters (resolve subqueries in filter expressions first)
      (when filters
        (let ((*query-graph* g)
              (resolved-filters (mapcar (lambda (f) (resolve-subquery-in-filter g f)) filters)))
          (setf envs (apply-filters envs resolved-filters))))

      ;; Apply projections (SELECT (expr AS ?var))
      (dolist (proj projections)
        (let ((alias (first proj))
              (expr (second proj)))
          (if (and (consp expr) (member (car expr)
                                        '(COUNT SUM AVG MIN MAX GROUP_CONCAT SAMPLE
                                          COUNT-DISTINCT SUM-DISTINCT AVG-DISTINCT MIN-DISTINCT
                                          MAX-DISTINCT GROUP_CONCAT-DISTINCT SAMPLE-DISTINCT)
                                        :test #'sym-name-equal))
              ;; Aggregate without GROUP BY: compute over all results
              (unless group-var
                (let* ((agg-var (cadr expr))
                       (sep (caddr expr))
                       (values (if (sym-name-equal agg-var "*")
                                   envs
                                   (mapcar (lambda (env) (lookup-binding agg-var env)) envs)))
                       (agg-result (compute-aggregate (car expr) values sep)))
                  (setf envs (list (list (cons alias agg-result))))))
              ;; Non-aggregate: compute per row like BIND
              (setf envs (apply-bind envs alias expr)))))
      ;; GROUP BY + aggregation
      (when group-var
        ;; Apply GROUP BY expressions (compute and bind alias)
        (dolist (ge group-exprs)
          (setf envs (mapcar (lambda (env)
                               (let ((val (handler-case
                                              (safe-eval (subst-vars (second ge) env))
                                            (error () nil))))
                                 (acons (first ge) val env)))
                             envs)))
        (return-from execute-select
          (execute-group-by envs group-var vars having-clause projections)))
      ;; Project variables
      (let ((results (project-results vars envs)))
        (when distinct-p
          (setf results (remove-duplicates results :test #'equal)))
        (when order-var
          (let ((var-idx (if (eq vars '*) 0
                             (position order-var vars))))
            (when var-idx
              (setf results (sort results #'result-less-than
                                  :key (lambda (r) (nth var-idx r)))))))
        (when offset-n
          (setf results (nthcdr offset-n results)))
        (when limit-n
          (setf results (subseq results 0 (min limit-n (length results)))))
        results))))

(defun result-less-than (a b)
  (cond
    ((and (numberp a) (numberp b)) (< a b))
    ((and (stringp a) (stringp b)) (string< a b))
    (t (string< (princ-to-string a) (princ-to-string b)))))

;;; ==========================================================================
;;; Projection
;;; ==========================================================================

(defun project-results (vars envs)
  "Extract selected variables from binding environments."
  (cond
    ((or (eq vars '*) (equal vars '("*")))
     ;; Collect all variable bindings
     (let ((all-vars (remove-duplicates
                      (loop for env in envs nconc (mapcar #'car env))
                      :test #'equal)))
       (mapcar (lambda (env)
                 (mapcar (lambda (v) (lookup-binding v env)) all-vars))
               envs)))
    ;; Aggregation without GROUP BY: (select ((count ?var)) ...) or (select ((max ?var)) ...)
    ((and (= 1 (length vars))
          (listp (first vars))
          (>= (length (first vars)) 2)
          (let ((fn-name (symbol-name (first (first vars)))))
            (member fn-name '("COUNT" "SUM" "AVG" "MIN" "MAX") :test #'string-equal)))
     (let* ((agg-spec (first vars))
            (agg-var (second agg-spec))
            (values (mapcar (lambda (env) (lookup-binding agg-var env)) envs)))
       (list (list (compute-aggregate (first agg-spec) values)))))
    (t
     (mapcar (lambda (env)
               (mapcar (lambda (v) (lookup-binding v env)) vars))
             envs))))

;;; ==========================================================================
;;; FILTER
;;; ==========================================================================

(defun apply-filters (envs filters)
  (remove-if-not
   (lambda (env)
     (every (lambda (f) (eval-filter f env)) filters))
   envs))

(defun eval-filter (filter env)
  (safe-eval (subst-vars filter env)))

(defvar *query-graph* nil "Dynamic binding for graph during filter evaluation.")

(defvar *sparql-semantics* nil
  "True while a SPARQL query is evaluated (SPARQL-SOLUTIONS binds it).
Then SAFE-EVAL follows SPARQL 1.1 section 17: an unbound variable in an
expression is an error, boolean operators return T or *SPARQL-FALSE*,
NOT / && / || / IF use the effective boolean value and the spec's error
rules, and IF and COALESCE evaluate their arguments lazily. When NIL
(the s-expression DSL, QUERY), SAFE-EVAL behaves as before.")

(defvar *sparql-false* (intern-literal nil +xsd-boolean+)
  "The boolean false as a SPARQL value. NIL can't be used: it also means
unbound. LIT-VAL of it is NIL, and its effective boolean value is false.
Data stored as a bare NIL object (Turtle `false`) is read as this value.")

(defun sparql-bool (x)
  "Lisp generalized boolean -> SPARQL boolean value (T or *SPARQL-FALSE*)."
  (if x t *sparql-false*))

(defun sparql-boolean-term-p (x)
  "Is X a boolean as stored in data or produced by SPARQL: T, NIL, or an
xsd:boolean literal with a valid lexical form? An ill-typed one such as
\"yes\"^^xsd:boolean has its lexical string as value and is not."
  (or (eq x t) (null x)
      (and (rdf-literal-p x) (equal (rdf-literal-datatype x) +xsd-boolean+)
           (not (stringp (rdf-literal-value x))))))

(defparameter +sparql-boolean-ops+
  '("=" "/=" "!=" "<" ">" "<=" ">=" "NOT" "AND" "OR" "BOUND" "ISIRI" "ISURI"
    "ISBLANK" "ISLITERAL" "ISNUMERIC" "LANGMATCHES" "CONTAINS" "STRSTARTS"
    "STRENDS" "REGEX" "SAMETERM" "IN" "NOT-IN" "EQUAL" "EQUALP" "EQL"
    "STRING=" "STRING-EQUAL" "NUMBERP" "STRINGP" "INTEGERP" "FLOATP")
  "Operators whose SPARQL value is a boolean.")

(defun sparql-ebv-checked (val)
  "Effective boolean value of VAL for NOT, &&, ||, IF. An unbound variable
is an error."
  (when (variable-p val) (error "SPARQL: unbound variable ~A" val))
  (sparql-ebv val))

(defun sparql-logical (op args)
  "NOT, AND, OR with SPARQL 1.1 section 17.2 error rules. ARGS unevaluated."
  (flet ((ebv (e) (handler-case (if (sparql-ebv-checked (safe-eval e)) t nil)
                    (error () :error))))
    (cond
      ((string-equal op "NOT")
       (let ((v (sparql-ebv-checked (safe-eval (first args)))))
         (sparql-bool (not v))))
      ((string-equal op "OR")
       (let ((a (ebv (first args))))
         (if (eq a t) t
             (let ((b (ebv (second args))))
               (cond ((eq b t) t)
                     ((or (eq a :error) (eq b :error)) (error "SPARQL: error in ||"))
                     (t *sparql-false*))))))
      (t ; AND
       (let ((a (ebv (first args))))
         (if (null a) *sparql-false*
             (let ((b (ebv (second args))))
               (cond ((null b) *sparql-false*)
                     ((or (eq a :error) (eq b :error)) (error "SPARQL: error in &&"))
                     (t t)))))))))

;;; --------------------------------------------------------------------
;;; SPARQL 1.1 section 17.4 function helpers. In SPARQL mode
;;; (*SPARQL-SEMANTICS*) an argument of the wrong type is an error (the
;;; function then has no value); in the DSL the old lenient behaviour
;;; (print the argument) is kept.
;;; --------------------------------------------------------------------

(defun sparql-string-literal-p (x)
  "A string literal: simple literal / xsd:string, or language-tagged."
  (and (rdf-literal-p x) (stringp (rdf-literal-value x))
       (or (rdf-literal-language x)
           (null (rdf-literal-datatype x))
           (equal (rdf-literal-datatype x) +xsd-string+))))

(defun sparql-lang-of (x)
  (and (rdf-literal-p x) (rdf-literal-language x)))

(defun sparql-type-error (fmt &rest args)
  (apply #'error (concatenate 'string "SPARQL type error: " fmt) args))

(defun sparql-str-arg (x &key simple)
  "Lexical form of the string literal X. SIMPLE: X must not have a
language tag."
  (cond ((and (sparql-string-literal-p x)
              (not (and simple (rdf-literal-language x))))
         (rdf-literal-value x))
        (*sparql-semantics*
         (sparql-type-error "~:[string~;simple~] literal expected, got ~S" simple x))
        (t (princ-to-string x))))

(defun sparql-string-like (s x)
  "String literal S with the language tag of X if it has one, else xsd:string."
  (let ((lang (sparql-lang-of x)))
    (if lang (intern-literal s +rdf-langstring+ lang) (intern-literal s +xsd-string+))))

(defun sparql-check-compatible (a b)
  "Argument compatibility (17.4.3.1.3): B has no language tag, or the
same one as A."
  (let ((la (sparql-lang-of a)) (lb (sparql-lang-of b)))
    (when (and *sparql-semantics* lb (not (and la (string-equal la lb))))
      (sparql-type-error "incompatible arguments ~S and ~S" a b))))

(defun sparql-numeric-arg (x)
  "Value of the numeric argument X of ABS, ROUND, CEIL, FLOOR, SUBSTR:
under SPARQL semantics the exact value (SPARQL-EXACT-NUMBER; an INF or
NaN double or float in data is the float infinity or NaN, a decimal or
integer-derived literal kept as a string its exact value), else LIT-VAL
as before."
  (let ((v (lit-val x)))
    (cond ((and *sparql-semantics* (or (realp v) (sparql-number-value x)))
           (sparql-exact-number x))
          ((realp v) v)
          (*sparql-semantics* (sparql-type-error "number expected, got ~S" x))
          (t v))))

(defun sparql-numeric-like (n x)
  "Number N with the numeric datatype of X (ROUND, FLOOR, CEIL, ABS keep
the type of their argument; a type derived from xsd:integer gives
xsd:integer, as XPath takes the base type, and a bare Lisp number has
the datatype DATATYPE gives it), held as the same Lisp type as X's
value. A decimal or double held as a float that doesn't write N exactly
gets N's exact lexical form, so STR, the exporters and later operations
see N: ABS of 0.1234567891 is 0.1234567891, FLOOR of 123456789.5 is
123456789 (the single float 1.2345679e8 is 123456792), ROUND of the
double 123456789.4 is 1.23456789e8. A result the float writes exactly
keeps the float's form (ROUND of 2.5 is 3.0). A decimal held as its
lexical form (beyond the double range) gives a computed decimal
(SPARQL-MAKE-NUMBER)."
  (let* ((v (lit-val x))
         (dt (cond ((not (rdf-literal-p x))
                    (if (realp v) (nth-value 1 (export-literal-parts v)) +xsd-decimal+))
                   ;; XPath: a type derived from a numeric type gives
                   ;; its base type
                   ((member (rdf-literal-datatype x) +xsd-integer-derived+ :test #'equal) +xsd-integer+)
                   (t (rdf-literal-datatype x)))))
    (cond ((and (stringp v) (equal dt +xsd-decimal+) (rationalp n))
           (sparql-make-number n :decimal))
          ((not (floatp v)) (intern-literal n dt))
          (t
           (let* ((f (xsd-float-narrow n (if (typep v 'double-float) 'double-float 'single-float)))
                  (lexical
                    (cond ((not (rationalp n))
                           ;; a double computed from a double held as a
                           ;; single float; INF and NaN keep their form
                           (and (equal dt +xsd-double+) (not (xsd-nan-p n)) (not (xsd-inf-p n))
                                (canonical-lexical-form (float n 1d0))))
                          ((equal dt +xsd-decimal+)
                           (cond ((not (integerp n)) (sparql-decimal-string n))
                                 ;; 3.0 stays; 1.0e7 is no xsd:decimal form
                                 ((and (= f n) (xsd-parse-decimal (canonical-lexical-form f))) nil)
                                 (t (princ-to-string n))))
                          ((equal dt +xsd-double+) (canonical-lexical-form (float n 1d0))))))
             ;; INTERN-LITERAL drops a LEXICAL that is F's own form
             (intern-literal f dt nil lexical))))))

(defun xpath-round (v)
  "fn:round: halves round towards positive infinity (Lisp ROUND rounds
halves to even)."
  (floor (+ v (if (floatp v) (float 1/2 v) 1/2))))

(defun xpath-rounding (fn v)
  "FN (XPATH-ROUND, CEILING or FLOOR) of the number V; an infinite or NaN
float is its own result, as fn:round, fn:ceiling and fn:floor define."
  (if (or (xsd-nan-p v) (xsd-inf-p v)) v (values (funcall fn v))))

(defun xpath-substring (s start &optional length)
  "fn:substring (XPath F&O 3.1, 5.4.3) of the string S: the characters at
1-based positions p with round(START) <= p < round(START) + round(LENGTH),
or round(START) <= p without LENGTH. An INF, -INF or NaN START or LENGTH
takes part as IEEE 754 arithmetic gives: every comparison with NaN is
false, and -INF + INF is NaN, so a NaN START gives \"\", a LENGTH of INF
reaches the end, and a START of -INF with a LENGTH of INF gives \"\"."
  (flet ((rounded (v)
           ;; An integer, or :INF, :-INF, :NAN
           (cond ((xsd-nan-p v) :nan)
                 ((xsd-inf-p v) (if (plusp v) :inf :-inf))
                 (t (xpath-round v)))))
    (let* ((from (rounded start))
           (to (if (null length)
                   :inf
                   (let ((l (rounded length)))
                     (cond ((or (eq from :nan) (eq l :nan)) :nan)
                           ((and (integerp from) (integerp l)) (+ from l))
                           ((and (keywordp from) (keywordp l) (not (eq from l))) :nan)
                           ((keywordp from) from)
                           (t l)))))
           ;; First position taken, and the one after the last
           (a (case from ((:nan :inf) nil) (:-inf 1) (t (max 1 from))))
           (b (case to ((:nan :-inf) nil) (:inf (1+ (length s))) (t (min (1+ (length s)) to)))))
      (if (and a b (< a b)) (subseq s (1- a) (1- b)) ""))))

(defun xpath-regex-scanner (pattern flags)
  "Scanner for an XPath regex PATTERN with FLAGS (s m i x q)."
  (let ((flags (or flags "")))
    (unless (every (lambda (c) (find c "smixq")) flags)
      (sparql-type-error "invalid regex flags ~S" flags))
    (cl-ppcre:create-scanner (if (find #\q flags) (cl-ppcre:quote-meta-chars pattern) pattern)
                             :case-insensitive-mode (and (find #\i flags) t)
                             :single-line-mode (and (find #\s flags) t)
                             :multi-line-mode (and (find #\m flags) t)
                             :extended-mode (and (find #\x flags) t))))

(defun xpath-replacement (replacement)
  "XPath fn:replace replacement string -> cl-ppcre replacement: $N is
group N, \$ and \\ are a literal $ and \."
  (with-output-to-string (out)
    (loop with i = 0 while (< i (length replacement))
          do (let ((c (char replacement i)))
               (cond ((and (char= c #\\) (< (1+ i) (length replacement))
                           (find (char replacement (1+ i)) "$\\"))
                      (when (char= (char replacement (1+ i)) #\\) (write-char #\\ out))
                      (write-char (char replacement (1+ i)) out)
                      (incf i 2))
                     ((char= c #\\)
                      (sparql-type-error "invalid replacement string ~S" replacement))
                     ((char= c #\$)
                      (let ((j (1+ i)))
                        (loop while (and (< j (length replacement)) (digit-char-p (char replacement j)))
                              do (incf j))
                        (when (= j (1+ i)) (sparql-type-error "invalid replacement string ~S" replacement))
                        (format out "\\~A" (subseq replacement (1+ i) j))
                        (setf i j)))
                     (t (write-char c out) (incf i)))))))

(defun resolve-iri-reference (ref base)
  "RFC 3986 section 5.2: resolve REF against BASE (both strings)."
  (labels ((scheme-p (s) (cl-ppcre:scan "^[A-Za-z][A-Za-z0-9+.-]*:" s))
           (parse (s)
             (multiple-value-bind (m r)
                 (cl-ppcre:scan-to-strings "^(?:([^:/?#]+):)?(?://([^/?#]*))?([^?#]*)(?:\\?([^#]*))?(?:#(.*))?$" s)
               (declare (ignore m))
               (coerce r 'list)))
           (remove-dots (path)
             (let ((in path) (out nil))
               (loop while (plusp (length in))
                     do (cond ((cl-ppcre:scan "^\\.\\.?/" in) (setf in (subseq in (1+ (position #\/ in)))))
                              ((cl-ppcre:scan "^/\\.(/|$)" in) (setf in (concatenate 'string "/" (subseq in (min 3 (length in))))))
                              ((cl-ppcre:scan "^/\\.\\.(/|$)" in)
                               (setf in (concatenate 'string "/" (subseq in (min 4 (length in)))))
                               (pop out))
                              ((member in '("." "..") :test #'string=) (setf in ""))
                              (t (let ((end (or (position #\/ in :start 1) (length in))))
                                   (push (subseq in 0 end) out)
                                   (setf in (subseq in end))))))
               (apply #'concatenate 'string (reverse out))))
           (join (scheme auth path query frag)
             (format nil "~@[~A:~]~@[//~A~]~A~@[?~A~]~@[#~A~]" scheme auth path query frag)))
    (if (or (null base) (scheme-p ref))
        ref
        (destructuring-bind (bs ba bp bq bf) (parse base)
          (declare (ignore bf))
          (destructuring-bind (rs ra rp rq rf) (parse ref)
            (declare (ignore rs))
            (cond (ra (join bs ra (remove-dots rp) rq rf))
                  ((string= rp "") (join bs ba bp (or rq bq) rf))
                  ((char= (char rp 0) #\/) (join bs ba (remove-dots rp) rq rf))
                  (t (join bs ba (remove-dots (if (and ba (string= bp ""))
                                                  (concatenate 'string "/" rp)
                                                  (concatenate 'string (subseq bp 0 (1+ (or (position #\/ bp :from-end t) -1))) rp)))
                           rq rf))))))))

(defun xsd-datetime-timezone (lexical)
  "Timezone part of an xsd:dateTime lexical form: \"Z\", \"+hh:mm\",
\"-hh:mm\", or NIL."
  (multiple-value-bind (m r) (cl-ppcre:scan-to-strings "(Z|[+-]\\d\\d:\\d\\d)$" lexical)
    (when m (aref r 0))))

(defun sparql-datetime-arg (x)
  (cond ((and (rdf-literal-p x) (stringp (rdf-literal-value x))
              (member (rdf-literal-datatype x) (list +xsd-datetime+ +xsd-date+) :test #'equal))
         (rdf-literal-value x))
        ((and (not *sparql-semantics*) (stringp (lit-val x))) (lit-val x))
        (t (sparql-type-error "xsd:dateTime expected, got ~S" x))))

(defun sparql-lexical-form (v)
  "Lexical form of a value, for STR: IRIs and strings as they are, a
literal with the lexical form it was written with (LITERAL-LEXICAL-FORM),
booleans as true / false, and a bare Lisp number in the lexical form the
exporters write for it (EXPORT-LITERAL-PARTS): an integer or double float
in its canonical form, a single float or ratio as an xsd:decimal without
an exponent (100000000000000000000.0 for 1.0e20, 3.5 for 7/2)."
  (if (realp v)
      (values (export-literal-parts v))
      (literal-lexical-form v)))

(defparameter +xsd-integer-derived+
  (mapcar (lambda (n) (concatenate 'string "http://www.w3.org/2001/XMLSchema#" n))
          '("integer" "nonPositiveInteger" "negativeInteger" "long" "int" "short" "byte"
            "nonNegativeInteger" "unsignedLong" "unsignedInt" "unsignedShort" "unsignedByte"
            "positiveInteger"))
  "xsd:integer and the datatypes derived from it (XSD 1.1 Part 2, 3.4).")

(defmacro sparql-with-ieee-floats (&body body)
  "Run BODY with the floating-point traps masked that IEEE 754 arithmetic
on infinities and NaN raises in SBCL: a comparison with NaN is false,
INF - INF is NaN, a result too large for its float type is an infinity."
  #+sbcl `(sb-int:with-float-traps-masked (:overflow :invalid :inexact) ,@body)
  #-sbcl `(progn ,@body))

(defun sparql-number-value (x)
  "The number X stands for in SPARQL, or NIL. The importers keep the
lexical string for integer-derived datatypes they don't parse (xsd:short,
xsd:int, ...), for the xsd:double and xsd:float literals INF, +INF,
-INF, NaN and those beyond the float range (1e400), and for xsd:decimal
literals beyond the double range; such a value is parsed here
(XSD-PARSE-FLOAT gives the infinity or NaN, XSD-PARSE-DECIMAL the exact
rational), so that data and LIT-VAL are unchanged."
  (let ((v (lit-val x)))
    (cond ((realp v) v)
          ((not (and (stringp v) (rdf-literal-p x))) nil)
          ((member (rdf-literal-datatype x) +xsd-integer-derived+ :test #'equal)
           (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) v)))
             (and (cl-ppcre:scan "^[+-]?[0-9]+$" s) (parse-integer s))))
          ((equal (rdf-literal-datatype x) +xsd-double+) (xsd-parse-float v 'double-float))
          ((equal (rdf-literal-datatype x) +xsd-float+) (xsd-parse-float v 'single-float))
          ((equal (rdf-literal-datatype x) +xsd-decimal+) (xsd-parse-decimal v))
          (t nil))))

(defun sparql-exact-number (x)
  "The number SPARQL and SHACL compute with for the numeric term X. The
importers store xsd:decimal and xsd:double values as single floats
(LIT-VAL keeps that type for compatibility), so for these two datatypes
the value is read from the literal's lexical form: an xsd:decimal gives
the exact rational it writes (0.1234567891 is 1234567891/10000000000),
an xsd:double the double float nearest to it. The value is read once per
literal and kept in the literal (RDF-LITERAL-EXACT), so a sort or an
aggregate doesn't parse a lexical form again for every comparison. Any
other term gives SPARQL-NUMBER-VALUE: integers, xsd:float literals, bare
Lisp numbers, and a decimal or double whose lexical form can't be read
that way."
  (when (and (rdf-literal-p x) (rdf-literal-exact x))
    ;; Only decimal and double literals held as floats have one
    (return-from sparql-exact-number (rdf-literal-exact x)))
  (let ((v (sparql-number-value x)))
    (if (and (floatp v) (rdf-literal-p x))
        (let ((dt (rdf-literal-datatype x)))
          (flet ((cached (parse)
                   ;; Threads that race here store the same number
                   (or (rdf-literal-exact x)
                       (setf (rdf-literal-exact x) (or (funcall parse) v)))))
            (cond ((equal dt +xsd-decimal+)
                   (cached (lambda () (xsd-parse-decimal (literal-lexical-form x)))))
                  ((and (equal dt +xsd-double+) (typep v 'single-float))
                   (cached (lambda () (xsd-parse-float (literal-lexical-form x) 'double-float))))
                  (t v))))
        v)))

(defparameter +sparql-decimal-digits+ 20
  "Significant digits of a computed xsd:decimal that has no finite decimal
expansion (1 / 3 is 0.33333333333333333333). XSD leaves this precision to
the implementation and requires at least 16 (XSD 1.1) or 18 (XSD 1.0)
digits.")

(defun sparql-decimal-string (r)
  "Lexical form of the computed xsd:decimal R, a rational that is not an
integer: its exact decimal expansion when it has a finite one, else R
rounded half up to +SPARQL-DECIMAL-DIGITS+ significant digits
(RATIONAL-DECIMAL-STRING)."
  (let ((den (denominator r)))
    (loop while (evenp den) do (setf den (/ den 2)))
    (loop while (zerop (mod den 5)) do (setf den (/ den 5)))
    (if (= den 1)
        (rational-decimal-string r)
        (let* ((a (abs r))
               ;; E: digits before the point; 10^(E-1) <= |R| < 10^E
               (e (if (>= a 1)
                      (loop for e from 1 unless (>= a (expt 10 e)) return e)
                      (loop for e from 0 downto -100000 when (>= a (expt 10 (1- e))) return e)))
               (frac (max 0 (- +sparql-decimal-digits+ e)))
               (scaled (floor (+ (* a (expt 10 frac)) 1/2))))
          (rational-decimal-string (* (signum r) (/ scaled (expt 10 frac))))))))

(declaim (inline sparql-datatype-is))
(defun sparql-datatype-is (dt xsd)
  "Is the datatype DT (a string or NIL) the IRI XSD? As EQUAL, but the
lengths are compared first: numeric type dispatch tests a datatype
against several XSD IRIs of different lengths for every comparison in a
sort."
  (and (stringp dt) (= (length dt) (length xsd)) (string= dt xsd)))

(defun sparql-numeric-type (x)
  "Numeric type of X for type promotion (17.3, op:numeric-*): :integer
(xsd:integer and its derived types), :decimal, :float, :double, or NIL."
  (let ((v (sparql-number-value x))
        (dt (and (rdf-literal-p x) (rdf-literal-datatype x))))
    (cond ((not (realp v)) nil)
          ((null dt) (cond ((integerp v) :integer)
                           ((typep v 'double-float) :double)
                           (t :decimal)))
          ((sparql-datatype-is dt +xsd-double+) :double)
          ((sparql-datatype-is dt +xsd-decimal+) :decimal)
          ((sparql-datatype-is dt +xsd-float+) :float)
          ((integerp v) :integer)
          (t nil))))

(defun sparql-make-number (n type)
  "A literal of numeric TYPE with value N (a rational or float). Decimals
are held as single floats, or double floats when too large for a single
float, as the importers store them, with the exact lexical form of N
(SPARQL-DECIMAL-STRING) so that STR, the exporters and later arithmetic
see the exact value; a decimal N that is an integer is held as that
integer, as before. A decimal too large for a double float is held as
its lexical form, as the importers keep such a decimal
(SPARQL-NUMBER-VALUE reads it back exactly)."
  (ecase type
    (:integer (intern-literal n +xsd-integer+))
    (:decimal (let ((r (if (floatp n) (rationalize n) n)))
                (cond ((integerp r) (intern-literal r +xsd-decimal+))
                      ((> (abs r) (rational most-positive-double-float))
                       (intern-literal (sparql-decimal-string r) +xsd-decimal+))
                      (t (intern-literal (if (<= (abs r) (rational most-positive-single-float))
                                             (float r 1.0f0)
                                             (float r 1.0d0))
                                         +xsd-decimal+ nil (sparql-decimal-string r))))))
    (:float (intern-literal (float n 1.0f0) +xsd-float+))
    (:double (intern-literal (float n 1.0d0) +xsd-double+))))

(defun sparql-exact (x type)
  "Value of X for arithmetic and comparison (SPARQL-EXACT-NUMBER): exact
for integers and decimals (a bare float, or a decimal whose lexical form
can't be read, is taken as the shortest rational it stands for), a double
float for a double. An integer or decimal taking part in float or double
arithmetic is rounded to that float type first (XPath numeric type
promotion), an infinity when it is beyond the float range."
  (let ((v (sparql-exact-number x)))
    (cond ((and (member type '(:integer :decimal)) (floatp v)) (rationalize v))
          ((and (member type '(:float :double)) (rationalp v))
           ;; FLOAT, and so contagion in (* 10^42 1.0), signals for an
           ;; integer beyond the float range even with traps masked
           (xsd-round-to-float v (if (eq type :float) 'single-float 'double-float)))
          (t v))))

(defun sparql-numeric-rank (type)
  (position type '(:integer :decimal :float :double)))

(defun xsd-float-narrow (v type)
  "The real V as a float of Lisp TYPE (single-float or double-float), an
infinity of V's sign when V is beyond that float type's range (IEEE 754
rounding, as XPath casting and numeric type promotion use): a rational
through XSD-ROUND-TO-FLOAT, a float converted with the overflow trap
masked."
  (cond ((if (eq type 'double-float) (typep v 'double-float) (typep v 'single-float)) v)
        ;; FLOAT of an integer beyond the float range signals even with
        ;; traps masked
        ((rationalp v) (xsd-round-to-float v type))
        (t #+sbcl (sb-int:with-float-traps-masked (:overflow :underflow :inexact :invalid)
                    (coerce v type))
           #-sbcl (coerce v type))))

(defun sparql-promoted-values (a b &optional (ta (sparql-numeric-type a)) (tb (sparql-numeric-type b)))
  "The values of the numeric terms A and B promoted to their common type
(17.3, XPath numeric type promotion), for = and <: exact rationals for
integers and decimals, single floats when one is an xsd:float and the
other is not a double, else double floats. A value too large for the
float type becomes an infinity, as IEEE 754 rounding gives. TA and TB
are the numeric types of A and B (SPARQL-NUMERIC-TYPE), for a caller
that has them."
  (let* ((x (sparql-exact a ta)) (y (sparql-exact b tb))
         (type (if (> (sparql-numeric-rank ta) (sparql-numeric-rank tb)) ta tb)))
    (case type
      (:float (values (xsd-float-narrow x 'single-float) (xsd-float-narrow y 'single-float)))
      (:double (values (xsd-float-narrow x 'double-float) (xsd-float-narrow y 'double-float)))
      (t (values x y)))))

(defun sparql-arithmetic (op args)
  "+ - * / on numeric literals with SPARQL type promotion. integer /
integer is a decimal; division by zero is an error."
  (let ((types (mapcar #'sparql-numeric-type args)))
    (when (member nil types) (sparql-type-error "number expected in ~A, got ~S" op args))
    (let* ((rank (lambda (ty) (position ty '(:integer :decimal :float :double))))
           (type (reduce (lambda (a b) (if (> (funcall rank a) (funcall rank b)) a b)) types))
           (vals (mapcar (lambda (a) (sparql-exact a type)) args)))
      (when (and (eq op '/) (eq type :integer)) (setf type :decimal))
      (when (and (eq op '/) (rest vals) (some #'zerop (rest vals)))
        (if (member type '(:float :double))
            ;; IEEE 754: x/0 is +-INF, 0/0 is NaN
            (return-from sparql-arithmetic
              (sparql-make-number
               #+sbcl (sb-int:with-float-traps-masked (:divide-by-zero :invalid :inexact)
                        (apply #'/ (mapcar (lambda (v) (float v 1.0d0)) vals)))
               #-sbcl (sparql-type-error "float division by zero")
               type))
            (sparql-type-error "division by zero")))
      (sparql-make-number (sparql-with-ieee-floats (apply (symbol-function op) vals)) type))))

(defun sparql-raw-string-literal-p (x)
  "Is X a Lisp string used as a plain literal? Data added with ADD-TRIPLE
often holds plain literals as Lisp strings, which Ariadne doesn't tell
apart from IRIs; one that has no IRI scheme (and isn't a blank node) is
taken as a literal."
  (and (stringp x) (not (rdf-literal-p x)) (not (blank-node-p x))
       (not (cl-ppcre:scan "^[A-Za-z][A-Za-z0-9+.-]*:" x))))

(defun sparql-comparison-category (x)
  "Kind of X for the operator mapping of =, != and < (17.3): :numeric,
:string (simple literal / xsd:string), :lang, :boolean, :datetime, :date,
:other (a literal of another datatype), or NIL (IRI, blank node)."
  (cond ((sparql-numeric-type x) :numeric)
        ((sparql-boolean-term-p x) :boolean)
        ((sparql-raw-string-literal-p x) :string)
        ((rdf-literal-p x)
         (let ((dt (rdf-literal-datatype x)))
           (cond ((rdf-literal-language x) :lang)
                 ((or (null dt) (equal dt +xsd-string+)) (if (stringp (rdf-literal-value x)) :string :other))
                 ((and (equal dt +xsd-datetime+) (xsd-datetime-instant x)) :datetime)
                 ((and (equal dt +xsd-date+) (xsd-datetime-instant x)) :date)
                 (t :other))))
        (t nil)))

(defun xsd-days-from-civil (y m d)
  "Days from 1970-01-01 to the proleptic Gregorian date Y-M-D."
  (let* ((y (if (<= m 2) (1- y) y))
         (era (floor y 400))
         (yoe (- y (* era 400)))
         (doy (+ (floor (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (1- d)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun xsd-datetime-instant (x)
  "(values seconds timezone-p) of an xsd:dateTime or xsd:date literal X
(seconds since 1970 in UTC, or local time without a timezone), or NIL if
its lexical form is not valid."
  (let ((lex (lit-val x)))
    (when (stringp lex)
      (multiple-value-bind (m r)
          (cl-ppcre:scan-to-strings
           "^(-?\\d{4,})-(\\d\\d)-(\\d\\d)(?:T(\\d\\d):(\\d\\d):(\\d\\d(?:\\.\\d+)?))?(Z|[+-]\\d\\d:\\d\\d)?$"
           lex)
        (when m
          (flet ((n (i) (and (aref r i) (parse-integer (aref r i)))))
            (let* ((secs (if (aref r 5)
                             (let* ((str (aref r 5)) (dot (position #\. str)))
                               (if dot
                                   (+ (parse-integer str :end dot)
                                      (/ (parse-integer str :start (1+ dot)) (expt 10 (- (length str) dot 1))))
                                   (parse-integer str)))
                             0))
                   (tz (aref r 6))
                   (offset (cond ((null tz) 0)
                                 ((string= tz "Z") 0)
                                 (t (* (if (char= (char tz 0) #\-) -1 1)
                                       (+ (* 3600 (parse-integer tz :start 1 :end 3))
                                          (* 60 (parse-integer tz :start 4 :end 6))))))))
              (values (- (+ (* 86400 (xsd-days-from-civil (n 0) (n 1) (n 2)))
                            (* 3600 (or (n 3) 0)) (* 60 (or (n 4) 0)) secs)
                         offset)
                      (not (null tz))))))))))

(defun xsd-datetime-compare (a b)
  "-1, 0 or 1, or :indeterminate (XSD 1.0 3.2.7.4: one value has a
timezone, the other hasn't, and they are less than 14 hours apart)."
  (multiple-value-bind (sa tza) (xsd-datetime-instant a)
    (multiple-value-bind (sb tzb) (xsd-datetime-instant b)
      (flet ((cmp (x y) (cond ((< x y) -1) ((> x y) 1) (t 0))))
        (cond ((eq tza tzb) (cmp sa sb))
              (tza (cond ((< sa (- sb 50400)) -1) ((> sa (+ sb 50400)) 1) (t :indeterminate)))
              (t (cond ((< (+ sa 50400) sb) -1) ((> (- sa 50400) sb) 1) (t :indeterminate))))))))

(defun sparql-same-term-p (a b)
  "sameTerm: the same RDF term. Literals are interned, so two literals are
the same term only when they are EQ: the same value, datatype, language
tag and kept lexical form (\"01\"^^xsd:integer is not the term 1). Bare
Lisp values in data (strings, T / NIL, numbers) are compared with
literals that have no kept lexical form by value, as before."
  (flet ((bare-or-canonical-p (x) (not (and (rdf-literal-p x) (rdf-literal-lexical x)))))
    (or (eq a b)
        (and (stringp a) (stringp b) (not (rdf-literal-p a)) (not (rdf-literal-p b)) (string= a b))
        (and (bare-or-canonical-p a) (bare-or-canonical-p b)
             (or (and (eq (sparql-comparison-category a) :string)
                      (eq (sparql-comparison-category b) :string)
                      (string= (lit-val a) (lit-val b)))
                 (and (sparql-boolean-term-p a) (sparql-boolean-term-p b)
                      (eq (not (lit-val a)) (not (lit-val b))))))
        (and (realp a) (realp b) (eql a b))
        (flet ((bare-number-literal-p (n lit)
                 ;; a bare number in a query or data (1, 1.5) is the
                 ;; canonical literal of the numeric type it stands for
                 (and (realp n) (rdf-literal-p lit) (not (rdf-literal-lexical lit))
                      (eql n (rdf-literal-value lit))
                      (eq (sparql-numeric-type n) (sparql-numeric-type lit)))))
          (or (bare-number-literal-p a b) (bare-number-literal-p b a))))))

(defun sparql-equal (a b)
  "= (17.3): numbers, strings, booleans and dates by value; literals of
other datatypes by RDFterm-equal (17.4.1.7), a type error when they are
not the same term. Literals of different known kinds are not equal.
Signals a type error, else returns T or NIL."
  (let ((ca (sparql-comparison-category a)) (cb (sparql-comparison-category b)))
    (cond ((and ca (eq ca cb) (not (eq ca :other)))
           (ecase ca
             (:numeric (multiple-value-bind (x y) (sparql-promoted-values a b)
                         ;; NaN equals nothing, itself included
                         (sparql-with-ieee-floats (= x y))))
             (:string (string= (lit-val a) (lit-val b)))
             (:lang (and (equal (lit-val a) (lit-val b))
                         (string-equal (rdf-literal-language a) (rdf-literal-language b))))
             (:boolean (eq (not (lit-val a)) (not (lit-val b))))
             ((:datetime :date)
              (let ((c (xsd-datetime-compare a b)))
                (when (eq c :indeterminate) (sparql-type-error "indeterminate date comparison"))
                (= c 0)))))
          ((sparql-same-term-p a b) t)
          ;; A language-tagged literal only equals language-tagged ones
          ;; (rdf:langString is a known datatype), even against a literal
          ;; of an unknown datatype
          ((and ca cb (or (eq ca :lang) (eq cb :lang))) nil)
          ((and ca cb (or (eq ca :other) (eq cb :other)))
           (sparql-type-error "can't compare ~S and ~S" a b))
          (t nil))))

(defun sparql-compare (op a b)
  "< > <= >= (17.3) on numbers, strings, booleans, dateTimes and dates of
the same kind; anything else is a type error. A comparison with NaN is
false (XPath op:numeric-less-than), INF and -INF compare as infinities."
  (let ((ca (sparql-comparison-category a)) (cb (sparql-comparison-category b)))
    (unless (and ca (eq ca cb) (member ca '(:numeric :string :boolean :datetime :date)))
      (sparql-type-error "can't compare ~S and ~S with ~A" a b op))
    (let ((c (ecase ca
               (:numeric (multiple-value-bind (x y) (sparql-promoted-values a b)
                           (when (or (xsd-nan-p x) (xsd-nan-p y))
                             (return-from sparql-compare nil))
                           (cond ((< x y) -1) ((> x y) 1) ((= x y) 0) (t :indeterminate))))
               (:string (let ((x (lit-val a)) (y (lit-val b)))
                          (cond ((string< x y) -1) ((string> x y) 1) (t 0))))
               (:boolean (let ((x (if (lit-val a) 1 0)) (y (if (lit-val b) 1 0)))
                           (cond ((< x y) -1) ((> x y) 1) (t 0))))
               ((:datetime :date) (xsd-datetime-compare a b)))))
      (when (eq c :indeterminate) (sparql-type-error "indeterminate comparison of ~S and ~S" a b))
      (ecase (intern (symbol-name op) :cl)
        (< (< c 0)) (> (> c 0)) (<= (<= c 0)) (>= (>= c 0))))))

(defun xsd-nan-p (x) (and (floatp x) #+sbcl (sb-ext:float-nan-p x) #-sbcl (/= x x)))
(defun xsd-inf-p (x)
  (and (floatp x) (not (xsd-nan-p x)) (> (abs x) most-positive-double-float)))

(defun xpath-decimal-string (r)
  "Canonical decimal lexical form of rational R: no exponent, no trailing
zeros, an integer value without a decimal point (XPath 2.0 casting)."
  (if (integerp r)
      (princ-to-string r)
      (let ((den (denominator r)) (twos 0) (fives 0))
        (loop while (evenp den) do (setf den (/ den 2)) (incf twos))
        (loop while (zerop (mod den 5)) do (setf den (/ den 5)) (incf fives))
        (if (/= den 1)
            (let ((*read-default-float-format* 'double-float)) (princ-to-string (float r 1d0)))
            (let* ((digits (max twos fives))
                   (scaled (abs (* r (expt 10 digits))))
                   (str (format nil "~V,'0D" (1+ digits) scaled)))
              (string-right-trim "0"
                (format nil "~:[~;-~]~A.~A" (minusp r)
                        (subseq str 0 (- (length str) digits))
                        (subseq str (- (length str) digits)))))))))

(defun xpath-float-string (v)
  "fn:string of an xsd:float / xsd:double value (XPath 2.0 casting rules):
decimal notation for 1e-6 <= |v| < 1e6, scientific notation otherwise."
  (cond ((xsd-nan-p v) "NaN")
        ((xsd-inf-p v) (if (plusp v) "INF" "-INF"))
        ((zerop v) (if (minusp (float-sign v)) "-0" "0"))
        ((and (<= 1/1000000 (abs v)) (< (abs v) 1000000)) (xpath-decimal-string (rationalize v)))
        (t (let ((*read-default-float-format* (type-of v)))
             (string-upcase (prin1-to-string v))))))

(defun xsd-decimal-value (s)
  "Exact value of the string S, which matches [+-]?(\\d+(\\.\\d*)?|\\.\\d+)."
  (let* ((start (if (find (char s 0) "+-") 1 0))
         (end (length s))
         (dot (position #\. s :start start))
         (int (if (eql start (or dot end)) 0 (parse-integer s :start start :end (or dot end))))
         (frac-len (if dot (- end dot 1) 0))
         (r (if (plusp frac-len)
                (+ int (/ (parse-integer s :start (1+ dot)) (expt 10 frac-len)))
                int)))
    (if (char= (char s 0) #\-) (- r) r)))

(defun xsd-parse-decimal (s)
  "Exact value of an xsd:decimal lexical form, or NIL."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (when (cl-ppcre:scan "^[+-]?(\\d+(\\.\\d*)?|\\.\\d+)$" s)
      (xsd-decimal-value s))))

(defun xsd-round-to-float (r type)
  "The rational R rounded to the nearest float of Lisp TYPE (single-float
or double-float), an infinity of R's sign when R is at or beyond the
point halfway between the largest float and the next power of two
(IEEE 754 round to nearest, as XSD 1.1 says for xsd:double and
xsd:float)."
  (let ((limit (if (eq type 'double-float)
                   (- (expt 2 1024) (expt 2 970))
                   (- (expt 2 128) (expt 2 103)))))
    (if (>= (abs r) limit)
        (let ((inf (if (eq type 'double-float)
                       #+sbcl sb-ext:double-float-positive-infinity #-sbcl most-positive-double-float
                       #+sbcl sb-ext:single-float-positive-infinity #-sbcl most-positive-single-float)))
          (if (minusp r) (- inf) inf))
        (coerce r type))))

(defun xsd-parse-float (s type)
  "Value of an xsd:float / xsd:double lexical form as a float of Lisp
TYPE, or NIL. The digits are read exactly and rounded once; a value
beyond the float range is an infinity (XSD 1.1), one below the smallest
float is zero. INF, +INF (XSD 1.1), -INF and NaN are the infinities and
NaN."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (cond
      ((member s '("INF" "+INF" "-INF" "NaN") :test #'string=)
       #+sbcl (sb-int:with-float-traps-masked (:invalid :divide-by-zero)
                (let ((z (coerce 0 type)) (one (coerce 1 type)))
                  (cond ((string= s "NaN") (/ z z)) ((string= s "-INF") (/ (- one) z)) (t (/ one z)))))
       #-sbcl nil)
      (t (multiple-value-bind (m r)
             (cl-ppcre:scan-to-strings "^([+-]?(?:\\d+(?:\\.\\d*)?|\\.\\d+))(?:[eE]([+-]?\\d+))?$" s)
           (when m
             (let* ((mantissa (xsd-decimal-value (aref r 0)))
                    (digits (length (aref r 0)))
                    (e (if (aref r 1) (parse-integer (aref r 1)) 0)))
               ;; |MANTISSA| is below 10^DIGITS and, unless 0, at least
               ;; 10^-DIGITS, so an exponent far outside the float range
               ;; gives an infinity or zero without computing 10^E
               (cond ((zerop mantissa) (coerce 0 type))
                     ((> e (+ 400 digits)) (xsd-round-to-float (* (signum mantissa) (expt 10 400)) type))
                     ((< e (- -400 digits)) (coerce 0 type))
                     (t (xsd-round-to-float (* mantissa (expt 10 e)) type))))))))))

(defun sparql-cast (target x)
  "XPath constructor function xsd:TARGET(X) as SPARQL 1.1 section 17.5
allows it; an error if X can't be cast."
  (let* ((ntype (sparql-numeric-type x))
         (boolp (and (sparql-boolean-term-p x) x))
         (strp (and (rdf-literal-p x) (sparql-string-literal-p x) (not (rdf-literal-language x))))
         (iri (and (stringp x) (not (rdf-literal-p x)) (not (and (> (length x) 1) (string= "_:" x :end2 2)))))
         (dtp (and (rdf-literal-p x) (equal (rdf-literal-datatype x) +xsd-datetime+)))
         (lex (and strp (rdf-literal-value x)))
         (num (and ntype (sparql-exact-number x))))
    (flet ((fail () (sparql-type-error "can't cast ~S to xsd:~(~A~)" x target)))
      (cond
        ((string= target "STRING")
         (intern-literal
          (cond (strp lex)
                (iri x)
                (boolp (if (lit-val x) "true" "false"))
                ((member ntype '(:integer :decimal)) (xpath-decimal-string (sparql-exact x ntype)))
                (ntype (xpath-float-string (if (floatp num) num (float num 1d0))))
                (dtp (rdf-literal-value x))
                (t (fail)))
          +xsd-string+))
        ((string= target "INTEGER")
         (cond (strp (let ((s (string-trim " " lex)))
                       (if (cl-ppcre:scan "^[+-]?\\d+$" s)
                           (intern-literal (parse-integer s) +xsd-integer+)
                           (fail))))
               (boolp (intern-literal (if (lit-val x) 1 0) +xsd-integer+))
               (ntype (if (and (floatp num) (or (xsd-nan-p num) (xsd-inf-p num)))
                          (fail)
                          (intern-literal (truncate (sparql-exact x ntype)) +xsd-integer+)))
               (t (fail))))
        ((string= target "DECIMAL")
         (cond (strp (let ((r (xsd-parse-decimal lex))) (if r (sparql-make-number r :decimal) (fail))))
               (boolp (sparql-make-number (if (lit-val x) 1 0) :decimal))
               (ntype (if (and (floatp num) (or (xsd-nan-p num) (xsd-inf-p num)))
                          (fail)
                          (sparql-make-number (sparql-exact x ntype) :decimal)))
               (t (fail))))
        ((member target '("FLOAT" "DOUBLE") :test #'string=)
         (let ((type (if (string= target "DOUBLE") 'double-float 'single-float))
               (dt (if (string= target "DOUBLE") +xsd-double+ +xsd-float+)))
           (cond (strp (let ((f (xsd-parse-float lex type))) (if f (intern-literal f dt) (fail))))
                 (boolp (intern-literal (coerce (if (lit-val x) 1 0) type) dt))
                 ;; beyond the float range: an infinity (XPath casting)
                 (ntype (intern-literal (xsd-float-narrow num type) dt))
                 (t (fail)))))
        ((string= target "BOOLEAN")
         (cond (strp (let ((s (string-trim " " lex)))
                       (cond ((member s '("true" "1") :test #'string=) t)
                             ((member s '("false" "0") :test #'string=) *sparql-false*)
                             (t (fail)))))
               (boolp (sparql-bool (lit-val x)))
               (ntype (sparql-bool (not (or (xsd-nan-p num) (zerop num)))))
               (t (fail))))
        ((string= target "DATETIME")
         (cond (dtp x)
               ((and strp (cl-ppcre:scan "^-?\\d{4,}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\d(\\.\\d+)?(Z|[+-]\\d\\d:\\d\\d)?$"
                                         (string-trim " " lex)))
                (intern-literal (string-trim " " lex) +xsd-datetime+))
               (t (fail))))
        (t (fail))))))

(defvar *sparql-bnode-counter* 0)
(defvar *sparql-bnodes* nil
  "While SPARQL expressions of one solution are evaluated: an EQUAL hash
table from BNODE's string argument to the blank node it returned, so
BNODE(str) gives the same blank node for the same string within one
solution (17.4.2.9).")

(defun sparql-new-bnode ()
  (format nil "_:sparql-bnode-~D" (incf *sparql-bnode-counter*)))

(defun safe-eval (expr)
  "Evaluate EXPR using only whitelisted operations."
  (cond
    ((and *sparql-semantics* (variable-p expr))
     (error "SPARQL: unbound variable ~A" expr))
    ((atom expr) expr)
    ((null (first expr)) (error "Disallowed filter operation: NIL"))
    ((eq (first expr) 'quote) (second expr))
    ;; BOUND looks at its argument without evaluating it
    ((and *sparql-semantics* (symbolp (first expr)) (sym-name-equal (first expr) "BOUND"))
     (let ((a (second expr))) (sparql-bool (not (or (null a) (variable-p a))))))
    ((and *sparql-semantics* (symbolp (first expr))
          (member (symbol-name (first expr)) '("NOT" "AND" "OR") :test #'string-equal))
     (sparql-logical (symbol-name (first expr)) (rest expr)))
    ((and *sparql-semantics* (symbolp (first expr)) (sym-name-equal (first expr) "IF"))
     (if (sparql-ebv-checked (safe-eval (second expr)))
         (safe-eval (third expr))
         (safe-eval (fourth expr))))
    ((and *sparql-semantics* (symbolp (first expr)) (sym-name-equal (first expr) "COALESCE"))
     (dolist (e (rest expr) (error "SPARQL: COALESCE has no value"))
       (multiple-value-bind (v ok) (handler-case (values (safe-eval e) t) (error () (values nil nil)))
         (when (and ok v) (return v)))))
    ;; IN needs special handling — second arg is a list of exprs, not a function call
    ((sym-name-equal (first expr) "IN")
     (let ((val (safe-eval (second expr)))
           (list-vals (mapcar (lambda (e) (handler-case (safe-eval e) (error () :error)))
                              (third expr))))
       (let ((found (member (lit-val val) (mapcar #'lit-val (remove :error list-vals)) :test #'equal)))
         (if *sparql-semantics* (sparql-bool found) found))))
    ((sym-name-equal (first expr) "SUBQUERY")
     (let ((results (query *query-graph* (second expr))))
       (if (and results (= 1 (length results)) (= 1 (length (first results))))
           (caar results)
           results)))
    ((and *sparql-semantics* (symbolp (first expr))
          (member (symbol-name (first expr)) +sparql-boolean-ops+ :test #'string-equal))
     (sparql-bool (safe-eval-call expr)))
    (t (safe-eval-call expr))))

(defun safe-eval-call (expr)
  "SAFE-EVAL of a function call EXPR, with its arguments evaluated first."
  (let ((op (first expr))
        (args (mapcar #'safe-eval (rest expr))))
         (cond
           ((and *sparql-semantics* (member op '(+ - * /)))
            (sparql-arithmetic op args))
           ((member op '(+ - * /))
            (let ((result (apply (symbol-function op) (mapcar #'lit-val args))))
              (if (numberp result)
                  (intern-literal result (if (integerp result) +xsd-integer+ +xsd-decimal+))
                  result)))
           ((member op '(equal equalp eql string= string-equal
                         search string< string>
                         numberp stringp symbolp integerp floatp
                         concatenate))
            (apply (symbol-function op) (mapcar #'lit-val args)))
           ((and *sparql-semantics* (eq op '=)) (sparql-equal (first args) (second args)))
           ((and *sparql-semantics* (or (eq op '/=) (sym-name-equal op "!=")))
            (not (sparql-equal (first args) (second args))))
           ((eq op '=) (equal (lit-val (first args)) (lit-val (second args))))
           ((eq op '/=) (not (equal (lit-val (first args)) (lit-val (second args)))))
           ((sym-name-equal op "!=") (not (equal (lit-val (first args)) (lit-val (second args)))))
           ((and *sparql-semantics* (member (symbol-name op) '("<" ">" "<=" ">=") :test #'string=))
            (sparql-compare op (first args) (second args)))
           ((eq op '<) (shacl-safe-compare #'< #'string< (first args) (second args)))
           ((eq op '>) (shacl-safe-compare #'> #'string> (first args) (second args)))
           ((eq op '<=) (shacl-safe-compare #'<= #'string<= (first args) (second args)))
           ((eq op '>=) (shacl-safe-compare #'>= #'string>= (first args) (second args)))
           ((eq op 'not) (not (first args)))
           ((eq op 'and) (and (first args) (second args)))
           ((eq op 'or) (or (first args) (second args)))
           ;; An unbound variable reaches here unsubstituted, as its ?symbol.
           ((sym-name-equal op "BOUND")
            (let ((a (first args))) (not (or (null a) (variable-p a)))))
           ((sym-name-equal op "ISNUMERIC")
            (let ((x (first args)))
              (or (numberp (lit-val x))
                  ;; INF, -INF, NaN and 1e400 doubles and floats, decimals
                  ;; beyond the double range and integer-derived literals
                  ;; the importers keep as strings (SPARQL-NUMBER-VALUE)
                  (and *sparql-semantics* (realp (sparql-number-value x))))))
           ((sym-name-equal op "ISLITERAL")
            (or (rdf-literal-p (first args))
                (numberp (first args))
                (member (first args) '(t nil))))
           ((sym-name-equal op "SAMETERM") (sparql-same-term-p (first args) (second args)))
           ((or (sym-name-equal op "ISIRI") (sym-name-equal op "ISURI"))
            (let ((v (first args)))
              (and (stringp v) (not (rdf-literal-p v))
                   (not (and (> (length v) 1) (string= "_:" v :end2 2))))))
           ((sym-name-equal op "ISBLANK")
            (let ((v (first args)))
              (and (stringp v) (not (rdf-literal-p v))
                   (>= (length v) 2)
                   (char= #\_ (char v 0)) (char= #\: (char v 1)))))
           ((sym-name-equal op "LANG")
            (let* ((v (first args))
                   (tag (if (rdf-literal-p v) (or (rdf-literal-language v) "") "")))
              (cond ((not *sparql-semantics*) tag)
                    ((or (rdf-literal-p v) (realp v) (sparql-boolean-term-p v))
                     (intern-literal tag +xsd-string+))
                    (t (sparql-type-error "LANG of a non-literal ~S" v)))))
           ((sym-name-equal op "LANGMATCHES")
            (let ((tag (lit-val (first args)))
                  (range (lit-val (second args))))
              (and (stringp tag) (stringp range)
                   (or (and (string= range "*") (plusp (length tag)))
                       (string-equal tag range)
                       (and (> (length tag) (length range))
                            (char= #\- (char tag (length range)))
                            (string-equal (subseq tag 0 (length range)) range))))))
           ((sym-name-equal op "CONCAT")
            (if *sparql-semantics*
                ;; 17.4.3.12: all the same language tag -> that tag, else xsd:string
                (let* ((parts (mapcar #'sparql-str-arg args))
                       (langs (mapcar #'sparql-lang-of args))
                       (lang (and langs (first langs)
                                  (every (lambda (l) (and l (string-equal l (first langs)))) langs)
                                  (first langs)))
                       (s (apply #'concatenate 'string parts)))
                  (if lang (intern-literal s +rdf-langstring+ lang) (intern-literal s +xsd-string+)))
                (intern-literal (apply #'concatenate 'string
                                       (mapcar (lambda (a) (princ-to-string (lit-val a))) args))
                                +xsd-string+)))
           ((sym-name-equal op "CONCATENATE")
            (apply #'concatenate (first args) (rest args)))
           ((sym-name-equal op "STR")
            (let ((v (first args)))
              (when (and *sparql-semantics* (stringp v) (> (length v) 1) (string= "_:" v :end2 2))
                (sparql-type-error "STR of a blank node"))
              (intern-literal (sparql-lexical-form v) +xsd-string+)))
           ((sym-name-equal op "STRLEN")
            (intern-literal (length (sparql-str-arg (first args))) +xsd-integer+))
           ((sym-name-equal op "UCASE")
            (sparql-string-like (string-upcase (sparql-str-arg (first args))) (first args)))
           ((sym-name-equal op "LCASE")
            (sparql-string-like (string-downcase (sparql-str-arg (first args))) (first args)))
           ((sym-name-equal op "SUBSTR")
            (sparql-string-like (xpath-substring (sparql-str-arg (first args))
                                                 (sparql-numeric-arg (second args))
                                                 (and (third args) (sparql-numeric-arg (third args))))
                                (first args)))
           ((sym-name-equal op "CONTAINS")
            (sparql-check-compatible (first args) (second args))
            (not (null (search (sparql-str-arg (second args)) (sparql-str-arg (first args)) :test #'char=))))
           ((sym-name-equal op "STRSTARTS")
            (sparql-check-compatible (first args) (second args))
            (let ((s (sparql-str-arg (first args))) (p (sparql-str-arg (second args))))
              (and (>= (length s) (length p)) (string= s p :end1 (length p)))))
           ((sym-name-equal op "STRENDS")
            (sparql-check-compatible (first args) (second args))
            (let ((s (sparql-str-arg (first args))) (p (sparql-str-arg (second args))))
              (and (>= (length s) (length p))
                   (string= s p :start1 (- (length s) (length p))))))
           ((sym-name-equal op "REPLACE")
            (if *sparql-semantics*
                (let* ((s (sparql-str-arg (first args)))
                       (scanner (xpath-regex-scanner (sparql-str-arg (second args) :simple t)
                                                     (and (fourth args) (sparql-str-arg (fourth args) :simple t))))
                       (replacement (xpath-replacement (sparql-str-arg (third args) :simple t))))
                  (when (cl-ppcre:scan scanner "")
                    (sparql-type-error "REPLACE pattern matches the empty string"))
                  (sparql-string-like (cl-ppcre:regex-replace-all scanner s replacement) (first args)))
                (intern-literal (cl-ppcre:regex-replace-all (lit-val (second args)) (princ-to-string (first args)) (lit-val (third args)))
                                +xsd-string+)))
           ((or (sym-name-equal op "STRBEFORE") (sym-name-equal op "STRAFTER"))
            ;; 17.4.3.7-8: a match keeps the type of the first argument, no
            ;; match gives the simple literal ""
            (sparql-check-compatible (first args) (second args))
            (let* ((s (sparql-str-arg (first args)))
                   (p (sparql-str-arg (second args)))
                   (pos (search p s)))
              (cond ((null pos) (intern-literal "" +xsd-string+))
                    ((sym-name-equal op "STRBEFORE") (sparql-string-like (subseq s 0 pos) (first args)))
                    (t (sparql-string-like (subseq s (+ pos (length p))) (first args))))))
           ((sym-name-equal op "ENCODE_FOR_URI")
            ;; Percent-encode the UTF-8 bytes of everything but unreserved ASCII
            (intern-literal
             (with-output-to-string (out)
               (loop for c across (sparql-str-arg (first args)) do
                 (if (or (char<= #\A c #\Z) (char<= #\a c #\z) (char<= #\0 c #\9)
                         (member c '(#\- #\_ #\. #\~)))
                     (write-char c out)
                     (loop for byte across (babel:string-to-octets (string c) :encoding :utf-8)
                           do (format out "%~2,'0X" byte)))))
             +xsd-string+))
           ((sym-name-equal op "IF")
            (if (first args) (second args) (third args)))
           ((sym-name-equal op "COALESCE")
            (find-if #'identity args))
           ((sym-name-equal op "DATATYPE")
            (let ((v (first args)))
              (cond ((rdf-literal-p v) (or (rdf-literal-datatype v) +xsd-string+))
                    ;; a bare number or boolean has the datatype the
                    ;; exporters write (EXPORT-LITERAL-PARTS): an integer is
                    ;; an xsd:integer, a double an xsd:double, a finite
                    ;; single float or ratio a decimal, as
                    ;; SPARQL-NUMERIC-TYPE takes it (2.0 in a query), an
                    ;; infinite or NaN float an xsd:double
                    ((or (realp v) (member v '(t nil))) (nth-value 1 (export-literal-parts v)))
                    (*sparql-semantics* (sparql-type-error "DATATYPE of a non-literal ~S" v))
                    ((stringp v) +xsd-string+)
                    (t ""))))
           ((or (sym-name-equal op "URI") (sym-name-equal op "IRI"))
            ;; IRI(simple literal) is resolved against the query's BASE
            ;; (the parser passes it as a second argument); IRI(iri) = iri
            (let ((v (first args)) (base (second args)))
              (cond ((sparql-string-literal-p v)
                     (resolve-iri-reference (sparql-str-arg v :simple t) base))
                    ((and (stringp v) (not (rdf-literal-p v))) v)
                    (*sparql-semantics* (sparql-type-error "IRI of ~S" v))
                    (t (princ-to-string v)))))
           ((sym-name-equal op "STRLANG")
            (let ((s (sparql-str-arg (first args) :simple t))
                  (lang (sparql-str-arg (second args) :simple t)))
              (when (and *sparql-semantics* (string= lang ""))
                (sparql-type-error "STRLANG with an empty language tag"))
              (intern-literal s +rdf-langstring+ (string-downcase lang))))
           ((sym-name-equal op "STRDT")
            (let ((s (sparql-str-arg (first args) :simple t))
                  (dt (second args)))
              (when (and *sparql-semantics* (not (and (stringp dt) (not (rdf-literal-p dt)))))
                (sparql-type-error "STRDT datatype must be an IRI, got ~S" dt))
              (convert-typed-literal s (lit-val dt))))
           ((sym-name-equal op "ABS")
            (sparql-numeric-like (abs (sparql-numeric-arg (first args))) (first args)))
           ((sym-name-equal op "ROUND")
            (sparql-numeric-like (xpath-rounding #'xpath-round (sparql-numeric-arg (first args)))
                                 (first args)))
           ((sym-name-equal op "CEIL")
            (sparql-numeric-like (xpath-rounding #'ceiling (sparql-numeric-arg (first args)))
                                 (first args)))
           ((sym-name-equal op "FLOOR")
            (sparql-numeric-like (xpath-rounding #'floor (sparql-numeric-arg (first args)))
                                 (first args)))
           ((sym-name-equal op "YEAR")
            (let ((s (lit-val (first args))))
              (if (stringp s)
                (parse-integer (subseq s 0 (position #\- s)) :junk-allowed t)
                0)))
           ((sym-name-equal op "MONTH")
            (let ((s (lit-val (first args))))
              (if (stringp s) (parse-integer (subseq s 5 7) :junk-allowed t) 0)))
           ((sym-name-equal op "DAY")
            (let ((s (lit-val (first args))))
              (if (stringp s) (parse-integer (subseq s 8 10) :junk-allowed t) 0)))
           ((sym-name-equal op "HOURS")
            (let ((s (lit-val (first args))))
              (if (and (stringp s) (position #\T s))
                (let ((t-pos (position #\T s)))
                  (parse-integer (subseq s (1+ t-pos) (+ t-pos 3)) :junk-allowed t))
                0)))
           ((sym-name-equal op "MINUTES")
            (let ((s (lit-val (first args))))
              (if (and (stringp s) (position #\T s))
                (let ((t-pos (position #\T s)))
                  (parse-integer (subseq s (+ t-pos 4) (+ t-pos 6)) :junk-allowed t))
                0)))
           ((sym-name-equal op "SECONDS")
            ;; xsd:decimal, with the fractional part if any
            (let* ((s (sparql-datetime-arg (first args)))
                   (m (nth-value 1 (cl-ppcre:scan-to-strings "T\\d\\d:\\d\\d:(\\d\\d(?:\\.\\d+)?)" s))))
              (unless m (sparql-type-error "SECONDS of ~S" (first args)))
              (let* ((txt (aref m 0))
                     (dot (position #\. txt))
                     (n (if dot
                            (+ (parse-integer txt :end dot)
                               (/ (parse-integer txt :start (1+ dot)) (expt 10 (- (length txt) dot 1))))
                            (parse-integer txt))))
                (sparql-make-number n :decimal))))
           ((sym-name-equal op "TZ")
            (intern-literal (or (xsd-datetime-timezone (sparql-datetime-arg (first args))) "")
                            +xsd-string+))
           ((sym-name-equal op "TIMEZONE")
            ;; xsd:dayTimeDuration: Z -> PT0S, -08:00 -> -PT8H, +05:30 -> PT5H30M
            (let ((tz (xsd-datetime-timezone (sparql-datetime-arg (first args)))))
              (unless tz (sparql-type-error "TIMEZONE of a dateTime without a timezone"))
              (intern-literal
               (if (string= tz "Z")
                   "PT0S"
                   (let ((h (parse-integer tz :start 1 :end 3))
                         (m (parse-integer tz :start 4 :end 6)))
                     (if (and (zerop h) (zerop m))
                         "PT0S"
                         (format nil "~:[~;-~]PT~[~:;~:*~DH~]~[~:;~:*~DM~]"
                                 (char= (char tz 0) #\-) h m))))
               "http://www.w3.org/2001/XMLSchema#dayTimeDuration")))
           ((member (symbol-name op) '("MD5" "SHA1" "SHA256" "SHA384" "SHA512") :test #'string-equal)
            ;; 17.4.6: of a simple literal or xsd:string, as a hex xsd:string
            (intern-literal
             (ironclad:byte-array-to-hex-string
              (ironclad:digest-sequence (intern (string-upcase (symbol-name op)) :keyword)
                                        (babel:string-to-octets (sparql-str-arg (first args) :simple t)
                                                                :encoding :utf-8)))
             +xsd-string+))
           ((sym-name-equal op "NOW")
            (intern-literal
             (multiple-value-bind (sec min hr day mon yr) (get-decoded-time)
               (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ" yr mon day hr min sec))
             +xsd-datetime+))
           ((sym-name-equal op "RAND") (random 1.0d0))
           ((sym-name-equal op "UUID")
            (format nil "urn:uuid:~8,'0X-~4,'0X-~4,'0X-~4,'0X-~12,'0X"
                    (random (expt 2 32)) (random (expt 2 16)) (random (expt 2 16))
                    (random (expt 2 16)) (random (expt 2 48))))
           ((sym-name-equal op "STRUUID")
            (intern-literal (format nil "~8,'0X-~4,'0X-~4,'0X-~4,'0X-~12,'0X"
                    (random (expt 2 32)) (random (expt 2 16)) (random (expt 2 16))
                    (random (expt 2 16)) (random (expt 2 48)))
                            +xsd-string+))
           ((sym-name-equal op "BNODE")
            ;; BNODE(str): the same blank node for the same string within
            ;; one solution (*SPARQL-BNODES*); BNODE(): a new one each call
            (if (and args *sparql-bnodes*)
                (let ((key (sparql-str-arg (first args) :simple t)))
                  (or (gethash key *sparql-bnodes*)
                      (setf (gethash key *sparql-bnodes*) (sparql-new-bnode))))
                (progn (when args (sparql-str-arg (first args) :simple t))
                       (sparql-new-bnode))))
           ;; XSD cast functions (17.5); the DSL keeps its lenient casts
           ((and *sparql-semantics* (cl-ppcre:scan "^XSD:" (symbol-name op))
                 (member (subseq (symbol-name op) 4)
                         '("STRING" "INTEGER" "DECIMAL" "FLOAT" "DOUBLE" "BOOLEAN" "DATETIME")
                         :test #'string-equal))
            (sparql-cast (string-upcase (subseq (symbol-name op) 4)) (first args)))
           ((cl-ppcre:scan "^XSD:" (symbol-name op))
            (let* ((type (subseq (symbol-name op) 4))
                   (v (lit-val (first args))))
              (flet ((n ()
                       ;; a string from data must not run code: *read-eval* off
                       (if (stringp v)
                           (let ((*read-eval* nil) (*read-base* 10)) (read-from-string v))
                           v)))
                (cond
                  ((string-equal type "STRING") (intern-literal (princ-to-string v) +xsd-string+))
                  ((string-equal type "INTEGER")
                   (intern-literal (truncate (n)) +xsd-integer+))
                  ((string-equal type "DECIMAL")
                   (intern-literal (float (n)) +xsd-decimal+))
                  ((string-equal type "FLOAT")
                   (intern-literal (float (n)) +xsd-float+))
                  ((string-equal type "DOUBLE")
                   (intern-literal (float (n) 1.0d0) +xsd-double+))
                  ((string-equal type "BOOLEAN")
                   (intern-literal (cond ((member v '(t nil)) v)
                                         ((stringp v) (not (or (string= v "") (string= v "0") (string-equal v "false"))))
                                         ((numberp v) (not (zerop v)))
                                         (t nil))
                                   +xsd-boolean+))
                  (t (intern-literal v (concatenate 'string "http://www.w3.org/2001/XMLSchema#" type)))))))
           ((sym-name-equal op "REGEX")
            (if *sparql-semantics*
                (not (null (cl-ppcre:scan (xpath-regex-scanner (sparql-str-arg (second args) :simple t)
                                                               (and (third args) (sparql-str-arg (third args) :simple t)))
                                          (sparql-str-arg (first args)))))
                (apply #'ariadne-regex (mapcar #'lit-val args))))
           ((sym-name-equal op "IF")
            (if (first args) (second args) (third args)))
           ((or (sym-name-equal op "IRI") (sym-name-equal op "URI"))
            (let ((v (lit-val (first args))))
              (if (stringp v) v (princ-to-string v))))
           (t (error "Disallowed filter operation: ~A" op)))))

(defun shacl-safe-compare (num-fn str-fn a b)
  (let ((a (lit-val a)) (b (lit-val b)))
    (cond
      ((and (numberp a) (numberp b)) (funcall num-fn a b))
      ((and (stringp a) (stringp b)) (funcall str-fn a b))
      (t nil))))

(defun ariadne-regex (string pattern &optional mode)
  "Regex match using cl-ppcre."
  (let* ((ci (and mode (or (sym-name-equal mode "CASE-INSENSITIVE-MODE")
                           (and (stringp mode) (search "i" mode)))))
         (scanner (cl-ppcre:create-scanner pattern :case-insensitive-mode ci)))
    (not (null (cl-ppcre:scan scanner string)))))

(defun subst-vars (expr env)
  "Substitute ENV's bindings into EXPR. EXPR may be an arbitrary filter
expression, including an embedded EXISTS/NOT-EXISTS algebra node (an
ALG-EXISTS struct, from FILTER(EXISTS {...}) nested inside another
EXISTS's group); such a node is not a cons, so without this case it
would fall through to the generic atom branch and be returned
unchanged, losing ENV's bindings for any variable the inner EXISTS
shares with the outer one."
  (cond
    ((variable-p expr) (or (lookup-binding expr env) expr))
    ((alg-exists-p expr)
     (make-alg-exists (substitute-algebra (alg-exists-pattern expr) env)
                       (alg-exists-negated expr)
                       (alg-exists-vars expr)))
    ((atom expr) expr)
    (t (mapcar (lambda (x) (subst-vars x env)) expr))))

;;; ==========================================================================
;;; UNION
;;; ==========================================================================

(defun execute-union (g union-clauses)
  (let ((all-envs nil))
    (dolist (clause union-clauses all-envs)
      (when (sym-name-equal (first clause) "WHERE")
        (setf all-envs (append all-envs (match-patterns g (rest clause))))))))

;;; ==========================================================================
;;; OPTIONAL
;;; ==========================================================================

(defun apply-optional (g envs patterns)
  (let ((results nil))
    (dolist (env envs results)
      (let ((extended (match-patterns-with-envs g patterns (list env))))
        (if extended
            (dolist (e extended) (push e results))
            (push env results))))))

(defun match-patterns-with-envs (g patterns envs)
  (let ((current envs))
    (dolist (pattern patterns current)
      (cond
        ((and (consp pattern) (symbolp (car pattern))
              (sym-name-equal (car pattern) "EXISTS"))
         (setf current (remove-if-not
                        (lambda (env)
                          (match-patterns-with-envs g (rest pattern) (list env)))
                        current)))
        ((and (consp pattern) (symbolp (car pattern))
              (sym-name-equal (car pattern) "NOT-EXISTS"))
         (setf current (apply-not-exists g current (rest pattern))))
        ((and (consp pattern) (symbolp (car pattern))
              (sym-name-equal (car pattern) "FILTER"))
         (setf current (remove-if-not
                        (lambda (env)
                          (handler-case
                              (let ((v (safe-eval (subst-vars (second pattern) env))))
                                (and v (not (equal v ""))))
                            (error () nil)))
                        current)))
        ((and (consp pattern) (symbolp (car pattern))
              (sym-name-equal (car pattern) "VALUES"))
         (setf current (apply-values-clause current (rest pattern))))
        (t (let ((new-envs nil))
             (dolist (env current)
               (dolist (m (match-pattern-with-env g pattern env))
                 (push m new-envs)))
             (setf current new-envs)))))))

;;; ==========================================================================
;;; BIND
;;; ==========================================================================

(defun apply-bind (envs var expr)
  "Add a computed binding to each environment."
  (mapcar (lambda (env)
            (let ((value (handler-case (safe-eval (subst-vars expr env))
                           (error () nil))))
              (cons (cons var value) env)))
          envs))

;;; ==========================================================================
;;; NOT EXISTS / MINUS
;;; ==========================================================================

(defun apply-not-exists (g envs patterns)
  "Remove envs where the pattern matches."
  (remove-if
   (lambda (env)
     (match-patterns-with-envs g patterns (list env)))
   envs))

(defun apply-minus (g envs patterns &optional filters)
  "Remove envs where the pattern produces matching bindings for shared variables."
  ;; Separate optional patterns from basic patterns
  (let ((basic nil) (opts nil))
    (dolist (p patterns)
      (if (and (consp p) (symbolp (car p)) (sym-name-equal (car p) "OPTIONAL"))
          (push (rest p) opts)
          (push p basic)))
    (setf basic (nreverse basic))
    (setf opts (nreverse opts))
    ;; Evaluate MINUS patterns independently (not with outer bindings)
    (let ((minus-envs (match-with-paths g basic)))
      (dolist (opt opts)
        (setf minus-envs (apply-optional g minus-envs opt)))
      (when filters
        (setf minus-envs (remove-if-not
                          (lambda (m)
                            (every (lambda (f) (safe-eval (subst-vars f m))) filters))
                          minus-envs)))
      ;; Remove outer envs that have compatible shared bindings with any minus env
      (remove-if
       (lambda (env)
         (some (lambda (m)
                 (let ((shared nil) (compat t))
                   (dolist (b m)
                     (let ((e (assoc (car b) env)))
                       (when (and e (cdr b))
                         (push t shared)
                         (unless (equal (cdr e) (cdr b))
                           (setf compat nil)))))
                   (and shared compat)))
               minus-envs))
       envs))))

;;; ==========================================================================
;;; GROUP BY + Aggregation
;;; ==========================================================================

(defun execute-group-by (envs group-var vars &optional having-clause projections)
  "Group environments by GROUP-VAR (single var or list of vars) and compute aggregations."
  (let ((groups (make-hash-table :test 'equal))
        (multi-p (listp group-var)))
    (dolist (env envs)
      (let ((key (if multi-p
                     (mapcar (lambda (v) (lit-val (lookup-binding v env))) group-var)
                     (lit-val (lookup-binding group-var env)))))
        (push env (gethash key groups))))
    (let ((results nil))
      (maphash
       (lambda (key group-envs)
         ;; Check HAVING before including this group
         (when (or (null having-clause)
                   (eval-having having-clause group-envs vars))
           (let ((row (if multi-p (copy-list key) (list key))))
             (let ((remaining-vars (if multi-p
                                       (nthcdr (length group-var) vars)
                                       (rest vars))))
             (dolist (v remaining-vars)
               (let ((proj (find v projections :key #'first :test #'equal)))
                 (if proj
                     ;; Projected aggregate
                     (let* ((expr (second proj))
                            (agg-var (when (consp expr) (cadr expr)))
                            (sep (when (consp expr) (caddr expr)))
                            (values (when agg-var
                                      (if (sym-name-equal agg-var "*")
                                          group-envs
                                          (mapcar (lambda (env) (lookup-binding agg-var env))
                                                  group-envs)))))
                       (push (if values (compute-aggregate (car expr) values sep) nil) row))
                     ;; Regular variable or old-style (AGG ?var)
                     (if (and (listp v) (>= (length v) 2))
                         (let ((values (mapcar (lambda (env) (lookup-binding (second v) env))
                                               group-envs))
                               (separator (third v)))
                           (push (compute-aggregate (first v) values separator) row))
                         (push (lookup-binding v (first group-envs)) row))))))
             (push (nreverse row) results))))
       groups)
      results)))

(defun eval-having (having-clause group-envs vars)
  "Evaluate a HAVING clause against a group of environments."
  (every
   (lambda (expr)
     (let ((resolved (subst-having-aggregates expr group-envs vars)))
       (eval resolved)))
   having-clause))

(defun subst-having-aggregates (expr group-envs vars)
  "Replace aggregate expressions in HAVING with computed values."
  (cond
    ((atom expr) expr)
    ;; Recognize (count ?var), (sum ?var), etc.
    ((and (symbolp (first expr))
          (member (symbol-name (first expr))
                  '("COUNT" "SUM" "AVG" "MIN" "MAX" "GROUP_CONCAT" "SAMPLE"
                    "COUNT-DISTINCT" "SUM-DISTINCT" "AVG-DISTINCT" "MIN-DISTINCT" "MAX-DISTINCT"
                    "GROUP_CONCAT-DISTINCT" "SAMPLE-DISTINCT")
                  :test #'string-equal)
          (>= (length expr) 2))
     (let* ((agg-var (second expr))
            (values (if (or (sym-name-equal agg-var "*") (not (variable-p agg-var)))
                        group-envs
                        (mapcar (lambda (env) (lookup-binding agg-var env))
                                group-envs))))
       (compute-aggregate (first expr) values (third expr))))
    (t (mapcar (lambda (x) (subst-having-aggregates x group-envs vars)) expr))))

(defun compute-aggregate (fn values &optional separator)
  "Compute an aggregate function over a list of values."
  (let* ((distinct-p (and (symbolp fn) (search "DISTINCT" (symbol-name fn))))
         (base-fn (if distinct-p
                      (intern (subseq (symbol-name fn) 0 (search "-DISTINCT" (symbol-name fn))))
                      fn))
         (vals (if distinct-p (remove-duplicates values :test #'equal) values))
         (nums (remove nil (mapcar (lambda (v) (let ((n (lit-val v))) (when (numberp n) n))) vals))))
    (cond
      ((sym-name-equal base-fn "COUNT") (length vals))
      ((sym-name-equal base-fn "SUM") (reduce #'+ nums :initial-value 0))
      ((sym-name-equal base-fn "AVG")
       (if nums (/ (reduce #'+ nums) (length nums)) 0))
      ((sym-name-equal base-fn "MIN") (when nums (reduce #'min nums)))
      ((sym-name-equal base-fn "MAX") (when nums (reduce #'max nums)))
      ((or (sym-name-equal base-fn "GROUP_CONCAT")
           (sym-name-equal base-fn "GROUP-CONCAT"))
       (let* ((sep (or (when (stringp separator) separator)
                       (when (rdf-literal-p separator) (rdf-literal-value separator))
                       " "))
              (strs (mapcar (lambda (v) (princ-to-string (lit-val v))) vals)))
         (format nil "~{~A~}" (loop for (s . rest) on strs
                                     collect s when rest collect sep))))
      ((sym-name-equal base-fn "SAMPLE")
       (first vals))
      (t (error "Unknown aggregate function: ~A" fn)))))

;;; ==========================================================================
;;; Property Paths
;;; ==========================================================================

(defun expand-property-paths (g patterns)
  (let ((expanded nil))
    (dolist (pattern patterns (nreverse expanded))
      (if (or (subquery-pattern-p pattern)
              (/= 3 (length pattern))
              (and (consp pattern) (symbolp (car pattern))
                   (member (symbol-name (car pattern))
                           '("VALUES" "EXISTS" "NOT-EXISTS" "GRAPH" "FILTER" "OPTIONAL" "MINUS" "INLINE-BIND")
                           :test #'string-equal)))
          (push pattern expanded)
          (destructuring-bind (s p o) pattern
            (if (and (listp p) (symbolp (first p)))
                (push (list s (list :path-expr p) o) expanded)
                (push pattern expanded)))))))

(defun path-pattern-p (pattern)
  "Check if a pattern contains a property path expression."
  (and (listp (second pattern))
       (eq :path-expr (first (second pattern)))))

;;; In execute-select, property paths are handled by expanding them
;;; before calling match-patterns, and applying path patterns after.

(defun match-with-paths (g patterns)
  "Match patterns, handling property paths, subqueries, SERVICE, and inline-bind."
  (let ((simple nil)
        (path-pats nil)
        (subquery-pats nil)
        (service-pats nil)
        (inline-binds nil))
    (dolist (p patterns)
      (cond
        ((and (consp p) (symbolp (car p)) (sym-name-equal (car p) "INLINE-BIND"))
         (push p inline-binds))
        ((and (consp p) (symbolp (car p))
              (or (sym-name-equal (car p) "EXISTS")
                  (sym-name-equal (car p) "NOT-EXISTS")
                  (sym-name-equal (car p) "GRAPH")
                  (sym-name-equal (car p) "VALUES")))
         nil) ; handled after basic matching
        ((service-pattern-p p) (push p service-pats))
        ((path-pattern-p p) (push p path-pats))
        ((subquery-pattern-p p) (push p subquery-pats))
        (t (push p simple))))
    ;; If we have inline-binds, process patterns in order with bind interleaving
    (if inline-binds
        (let ((envs (list nil))
              (pre-bind nil)
              (post-bind nil)
              (found-bind nil))
          ;; Split patterns: before first inline-bind and after
          (dolist (p patterns)
            (if (and (consp p) (symbolp (car p)) (sym-name-equal (car p) "INLINE-BIND"))
                (setf found-bind p)
                (if found-bind
                    (push p post-bind)
                    (push p pre-bind))))
          ;; Match pre-bind patterns
          (when pre-bind
            (setf envs (match-with-paths g (nreverse pre-bind))))
          ;; Apply the bind
          (when found-bind
            (setf envs (apply-bind envs (second found-bind) (third found-bind))))
          ;; Match post-bind patterns with bound envs
          (when post-bind
            (let ((post-pats (nreverse post-bind)))
              (setf envs (let ((results nil))
                           (dolist (env envs (apply #'nconc (nreverse results)))
                             (push (match-patterns-with-envs g post-pats (list env)) results))))))
          envs)
        ;; No inline-binds — original logic
        (progn
          (when simple
            (setf simple (optimize-pattern-order (nreverse simple))))
          ;; Collect inline VALUES to seed initial environments
          (let ((init-envs (list nil)))
            (dolist (p patterns)
              (when (and (consp p) (symbolp (car p)) (sym-name-equal (car p) "VALUES"))
                (setf init-envs (apply-values-inline init-envs (rest p)))))
            (let ((envs (if simple
                            (let ((results nil))
                              (dolist (env init-envs (apply #'nconc (nreverse results)))
                                (push (match-patterns-with-envs g simple (list env)) results)))
                            init-envs)))
              (dolist (pp (nreverse path-pats))
              (setf envs (apply-path-pattern g envs pp)))
            (dolist (sq (nreverse subquery-pats))
              (setf envs (apply-subquery-pattern g envs sq)))
            (dolist (sp (nreverse service-pats))
              (setf envs (apply-service-pattern envs sp)))
            ;; Apply inline EXISTS/NOT-EXISTS/GRAPH
            (dolist (p patterns)
              (when (and (consp p) (symbolp (car p)))
                (cond
                  ((sym-name-equal (car p) "EXISTS")
                   (setf envs (remove-if-not
                               (lambda (env)
                                 (match-patterns-with-envs g (rest p) (list env)))
                               envs)))
                  ((sym-name-equal (car p) "NOT-EXISTS")
                   (setf envs (apply-not-exists g envs (rest p))))
                  ((sym-name-equal (car p) "GRAPH")
                   (setf envs (match-graph-pattern g envs p))))))
            envs))))))

(defun apply-values-inline (envs clause)
  "Apply inline VALUES: inject bindings into environments."
  (let ((var-spec (first clause))
        (data (second clause))
        (results nil))
    (dolist (env envs)
      (dolist (row data)
        (if (variable-p var-spec)
            ;; Single variable
            (let ((val (first row)))
              (when (or (null val)
                        (let ((existing (lookup-binding var-spec env)))
                          (or (null existing) (equal existing val))))
                (push (if val (cons (cons var-spec val) env) env) results)))
            ;; Multiple variables
            (let ((new-env env) (ok t))
              (mapc (lambda (var val)
                      (when val
                        (let ((existing (lookup-binding var new-env)))
                          (cond ((null existing)
                                 (push (cons var val) new-env))
                                ((not (equal existing val))
                                 (setf ok nil))))))
                    var-spec row)
              (when ok (push new-env results))))))
    (nreverse results)))

(defun optimize-pattern-order (patterns)
  "Reorder patterns so more selective ones execute first.
Selectivity = number of bound (non-variable) positions."
  (let ((bound-vars (make-hash-table :test 'equal)))
    ;; Greedy: pick the most selective pattern at each step,
    ;; considering variables bound by previously selected patterns
    (let ((remaining patterns)
          (ordered nil))
      (loop while remaining do
        (let ((best nil)
              (best-score -1))
          (dolist (p remaining)
            (let ((score (pattern-selectivity p bound-vars)))
              (when (> score best-score)
                (setf best p best-score score))))
          (push best ordered)
          (setf remaining (remove best remaining :test #'eq))
          ;; Mark variables in this pattern as bound for subsequent patterns
          (dolist (term (if (= 3 (length best)) best nil))
            (when (variable-p term)
              (setf (gethash term bound-vars) t)))))
      (nreverse ordered))))

(defun pattern-selectivity (pattern bound-vars)
  "Score a pattern's selectivity. Higher = more selective = should run first.
Bound constants score 2, variables already bound by prior patterns score 1, unbound variables score 0."
  (let ((score 0))
    (when (= 3 (length pattern))
      (dolist (term pattern)
        (cond
          ((not (variable-p term)) (incf score 2))  ; constant
          ((gethash term bound-vars) (incf score 1)) ; bound by prior pattern
          (t nil))))                                   ; unbound
    score))

(defun subquery-pattern-p (pattern)
  (and (listp pattern)
       (symbolp (first pattern))
       (sym-name-equal (first pattern) "SUBQUERY")))

(defun apply-path-pattern (g envs pattern)
  "Apply a property path pattern to existing environments."
  (destructuring-bind (s (_ path-expr) o) pattern
    (declare (ignore _))
    (let ((path-op (first path-expr))
          (results nil))
      (dolist (env envs results)
        (let ((rs (resolve s env))
              (ro (resolve o env)))
          (let ((matches (execute-path g rs path-op path-expr ro)))
            (dolist (pair matches)
              (let ((new-env env) (ok t))
                (multiple-value-bind (e success) (unify s (car pair) new-env)
                  (if success (setf new-env e) (setf ok nil)))
                (when ok
                  (multiple-value-bind (e success) (unify o (cdr pair) new-env)
                    (if success (setf new-env e) (setf ok nil))))
                (when ok (push new-env results))))))))))

(defun execute-path (g start op path-expr target)
  "Execute a property path, returning (start . end) pairs."
  (cond
    ((sym-name-equal op "+")
     (transitive-closure g start (second path-expr) target))
    ((sym-name-equal op "?")
     (zero-or-one-path g start (second path-expr) target))
    ((sym-name-equal op "ZEROORONE")
     (zero-or-one-path g start (second path-expr) target))
    ((sym-name-equal op "*")
     (kleene-star-path g start (second path-expr) target))
    ((sym-name-equal op "ALT")
     (alternative-path g start (rest path-expr) target))
    ((sym-name-equal op "RANGE")
     (bounded-path g start (second path-expr) (third path-expr) (fourth path-expr) target))
    ((sym-name-equal op "INV")
     (inverse-path g start (second path-expr) target))
    ((sym-name-equal op "INV+")
     (inverse-transitive g start (second path-expr) target))
    ((sym-name-equal op "SEQ")
     (sequence-path g start (rest path-expr) target))
    ((sym-name-equal op "NEG")
     (negated-property-set g start (second path-expr) target))
    (t (error "Unknown path operator: ~A" op))))

(defun negated-property-set (g start excluded-pred target)
  "Match any predicate EXCEPT the excluded one(s). Exclusions can be strings or (INV string)."
  (let* ((bound-start (and (not (variable-p start)) start))
         (excluded (if (and (listp excluded-pred) (not (sym-name-equal (car excluded-pred) "INV")))
                       excluded-pred (list excluded-pred)))
         (direct-excl (remove-if #'consp excluded))
         (inverse-excl (mapcar #'second (remove-if-not #'consp excluded)))
         (results nil))
    ;; Direct matches (only if there are direct exclusions, or no inverse exclusions)
    (when direct-excl
      (if bound-start
          (dolist (tr (get-triples g :subject bound-start))
            (unless (member (triple-predicate tr) direct-excl :test #'equal)
              (push (cons bound-start (triple-object tr)) results)))
          (dolist (subj (all-subjects g))
            (dolist (tr (get-triples g :subject subj))
              (unless (member (triple-predicate tr) direct-excl :test #'equal)
                (push (cons subj (triple-object tr)) results))))))
    ;; Inverse matches (only if there are inverse exclusions)
    (when inverse-excl
      (if bound-start
          (dolist (tr (get-triples g :object bound-start))
            (unless (member (triple-predicate tr) inverse-excl :test #'equal)
              (push (cons bound-start (triple-subject tr)) results)))
          (dolist (tr (get-triples g))
            (unless (member (triple-predicate tr) inverse-excl :test #'equal)
              (push (cons (triple-object tr) (triple-subject tr)) results)))))
    (if (and target (not (variable-p target)))
        (remove-if-not (lambda (pair) (equal (cdr pair) target)) results)
        results)))

(defun one-hop (g node pred)
  "Get all nodes reachable from NODE via one application of PRED (simple or complex path)."
  (if (and (listp pred) (symbolp (first pred)))
      (mapcar #'cdr (execute-path g node (first pred) pred nil))
      (mapcar #'triple-object (get-triples g :subject node :predicate pred))))

(defun transitive-closure (g start pred target)
  "Find all nodes reachable via one or more hops of PRED."
  (let ((visited (make-hash-table :test 'equal))
        (results nil)
        (bound-start (and (not (variable-p start)) start)))
    (if bound-start
        (labels ((walk (node)
                   (dolist (next (one-hop g node pred))
                     (unless (gethash next visited)
                       (setf (gethash next visited) t)
                       (push (cons bound-start next) results)
                       (walk next)))))
          (walk bound-start))
        (dolist (subj (all-subjects g))
          (let ((sub-visited (make-hash-table :test 'equal)))
            (labels ((walk (node)
                       (dolist (next (one-hop g node pred))
                         (unless (gethash next sub-visited)
                           (setf (gethash next sub-visited) t)
                           (push (cons subj next) results)
                           (walk next)))))
              (walk subj)))))
    (if (and target (not (variable-p target)))
        (remove-if-not (lambda (pair) (equal (cdr pair) target)) results)
        results)))

(defun zero-or-one-path (g start pred target)
  "Zero or one hop: includes the start node itself."
  (let ((bound-start (and (not (variable-p start)) start))
        (bound-target (and target (not (variable-p target)) target))
        (results nil))
    (when bound-start
      (pushnew (cons bound-start bound-start) results :test #'equal)
      (dolist (next (one-hop g bound-start pred))
        (pushnew (cons bound-start next) results :test #'equal)))
    (when (and bound-target (not bound-start))
      ;; Unbound start, bound target: target matches itself + inverse one-hop
      (pushnew (cons bound-target bound-target) results :test #'equal)
      (dolist (tr (get-triples g :object bound-target))
        (when (equal (triple-predicate tr) (if (stringp pred) pred (lit-val pred)))
          (pushnew (cons (triple-subject tr) bound-target) results :test #'equal))))
    (if bound-target
        (remove-if-not (lambda (pair) (equal (cdr pair) bound-target)) results)
        results)))

(defun alternative-path (g start preds target)
  "Match any of the given predicates."
  (let ((bound-start (and (not (variable-p start)) start))
        (results nil))
    (when bound-start
      (dolist (pred preds)
        (if (and (listp pred) (symbolp (first pred)))
            ;; Nested path expression
            (dolist (pair (execute-path g bound-start (first pred) pred nil))
              (push pair results))
            ;; Simple predicate
            (dolist (tr (get-triples g :subject bound-start :predicate pred))
              (push (cons bound-start (triple-object tr)) results)))))
    (if (and target (not (variable-p target)))
        (remove-if-not (lambda (pair) (equal (cdr pair) target)) results)
        results)))

(defun bounded-path (g start pred min-hops max-hops target)
  "Match paths with length between MIN-HOPS and MAX-HOPS."
  (let ((bound-start (and (not (variable-p start)) start))
        (results nil))
    (when bound-start
      (let ((current (list bound-start)))
        (dotimes (hop max-hops)
          (let ((next nil))
            (dolist (node current)
              (dolist (tr (get-triples g :subject node :predicate pred))
                (pushnew (triple-object tr) next :test #'equal)))
            (when (>= (1+ hop) min-hops)
              (dolist (n next)
                (pushnew (cons bound-start n) results :test #'equal)))
            (setf current next)))))
    (if (and target (not (variable-p target)))
        (remove-if-not (lambda (pair) (equal (cdr pair) target)) results)
        results)))

(defun kleene-star-path (g start pred target)
  "Zero or more hops (Kleene star)."
  (let ((bound-start (and (not (variable-p start)) start))
        (results nil))
    (if bound-start
        (progn
          (push (cons bound-start bound-start) results)
          (let ((visited (make-hash-table :test 'equal)))
            (setf (gethash bound-start visited) t)
            (labels ((walk (node)
                       (dolist (next (one-hop g node pred))
                         (unless (gethash next visited)
                           (setf (gethash next visited) t)
                           (push (cons bound-start next) results)
                           (walk next)))))
              (walk bound-start))))
        ;; Unbound start — every node can reach itself + transitive targets
        (let ((all-nodes (all-nodes g)))
          (dolist (node all-nodes)
            (push (cons node node) results)
            (let ((visited (make-hash-table :test 'equal)))
              (setf (gethash node visited) t)
              (labels ((walk (n)
                         (dolist (next (one-hop g n pred))
                           (unless (gethash next visited)
                             (setf (gethash next visited) t)
                             (push (cons node next) results)
                             (walk next)))))
                (walk node))))))
    ;; For zero-length path with an *unbound* start: the target is itself a
    ;; valid starting point (the zero-length hop), so it must be added as a
    ;; candidate. This must NOT run when start is bound: the zero-length
    ;; self-pair for a bound start was already pushed above, and adding
    ;; (target . target) unconditionally here made every bound (start,
    ;; target) pair succeed regardless of whether target is reachable from
    ;; start, because the final filter below only checks cdr = target.
    (when (and (not bound-start) target (not (variable-p target)))
      (pushnew (cons target target) results :test #'equal))
    (if (and target (not (variable-p target)))
        (remove-if-not (lambda (pair) (equal (cdr pair) target)) results)
        results)))

(defun inverse-path (g start pred target)
  "Inverse path: follow edges backwards."
  (let ((bound-start (and (not (variable-p start)) start))
        (results nil))
    (when bound-start
      (if (and (listp pred) (symbolp (first pred)))
          ;; Complex path — find all nodes that reach start via forward path
          (dolist (subj (all-subjects g))
            (let ((fwd (execute-path g subj (first pred) pred nil)))
              (when (find bound-start fwd :key #'cdr :test #'equal)
                (push (cons bound-start subj) results))))
          ;; Simple predicate
          (dolist (tr (get-triples g :predicate pred :object bound-start))
            (push (cons bound-start (triple-subject tr)) results))))
    (if (and target (not (variable-p target)))
        (remove-if-not (lambda (pair) (equal (cdr pair) target)) results)
        results)))

(defun inverse-transitive (g start pred target)
  "Inverse transitive: follow edges backwards, one or more hops."
  (let ((bound-start (and (not (variable-p start)) start))
        (results nil))
    (when bound-start
      (let ((visited (make-hash-table :test 'equal)))
        (labels ((walk (node)
                   (dolist (tr (get-triples g :predicate pred :object node))
                     (let ((next (triple-subject tr)))
                       (unless (gethash next visited)
                         (setf (gethash next visited) t)
                         (push (cons bound-start next) results)
                         (walk next))))))
          (walk bound-start))))
    (if (and target (not (variable-p target)))
        (remove-if-not (lambda (pair) (equal (cdr pair) target)) results)
        results)))

;;; ==========================================================================
;;; VALUES
;;; ==========================================================================

(defun apply-values-clause (envs clause)
  "Filter envs to only those matching VALUES bindings.
CLAUSE is either (?var (val1 val2 ...)) or ((?v1 ?v2) ((a b) (c d) ...))."
  (let ((var-spec (first clause))
        (data (second clause)))
    (if (variable-p var-spec)
        ;; Single variable: (values ?x ("a" "b" "c"))
        (remove-if-not
         (lambda (env)
           (let ((val (lookup-binding var-spec env)))
             (member val data :test #'equal)))
         envs)
        ;; Multiple variables: (values (?x ?y) (("a" "b") ("c" "d")))
        (remove-if-not
         (lambda (env)
           (some (lambda (row)
                   (every (lambda (var val)
                            (or (null val)  ; UNDEF matches anything
                                (equal (lookup-binding var env) val)))
                          var-spec row))
                 data))
         envs))))

;;; ==========================================================================
;;; Subqueries
;;; ==========================================================================

(defun apply-subquery-pattern (g envs pattern)
  "Apply a subquery pattern: (subquery <query-expr>) or (subquery <query-expr> <bind-var>)."
  (let* ((sq-expr (second pattern))
         (bind-var (third pattern))
         (sq-results (query g sq-expr)))
    (if bind-var
        ;; Old format: filter envs by bind-var membership in subquery results
        (let ((sq-values (mapcar (lambda (row)
                                   (if (= 1 (length row)) (first row) row))
                                 sq-results)))
          (remove-if-not
           (lambda (env)
             (member (lookup-binding bind-var env) sq-values :test #'equal))
           envs))
        ;; New format: join subquery results with outer environments
        (let ((sq-vars (when (and (listp sq-expr) (listp (second sq-expr)))
                         (remove-if-not #'variable-p (second sq-expr))))
              (results nil))
          (dolist (env envs)
            (dolist (row sq-results)
              (let ((new-env env) (ok t))
                (loop for var in sq-vars for val in row do
                  (let ((existing (assoc var new-env)))
                    (cond ((null existing) (push (cons var val) new-env))
                          ((equal (lit-val (cdr existing)) (lit-val val)))
                          (t (setf ok nil)))))
                (when ok (push new-env results)))))
          (nreverse results)))))

;;; Subqueries in FILTER — handled by safe-eval recognizing (subquery ...) forms

(defun resolve-subquery-in-filter (g expr)
  "Pre-process filter expressions to resolve embedded subqueries."
  (cond
    ((atom expr) expr)
    ((sym-name-equal (first expr) "SUBQUERY")
     ;; (subquery (select ...)) => the scalar result
     (let ((results (query g (second expr))))
       (if (and results (= 1 (length results)) (= 1 (length (first results))))
           (caar results)
           results)))
    (t (mapcar (lambda (x) (resolve-subquery-in-filter g x)) expr))))

(defun sequence-path (g start predicates target)
  "Sequence path: chain multiple predicates. (seq p1 p2 p3) = p1/p2/p3."
  (let ((bound-start (and (not (variable-p start)) start))
        (results nil))
    (when bound-start
      (let ((current (list bound-start)))
        (dolist (step predicates)
          (let ((next nil))
            (dolist (node current)
              (if (and (listp step) (symbolp (first step)))
                  (dolist (pair (execute-path g node (first step) step nil))
                    (push (cdr pair) next))
                  (dolist (tr (get-triples g :subject node :predicate step))
                    (push (triple-object tr) next))))
            (setf current next)))
        (dolist (end current)
          (push (cons bound-start end) results))))
    (if (and target (not (variable-p target)))
        (remove-if-not (lambda (pair) (equal (cdr pair) target)) results)
        results)))

(defun apply-graph-patterns (g outer-envs graph-patterns graph-name)
  "Match graph-patterns against named graph, joining with outer environments."
  (let ((graph-envs (match-in-graph g graph-patterns graph-name)))
    ;; Join outer and graph environments
    (if (and outer-envs graph-envs)
        (let ((results nil))
          (dolist (oe outer-envs)
            (dolist (ge graph-envs)
              (push (append ge oe) results)))
          (nreverse results))
        graph-envs)))

(defun match-graph-pattern (g envs graph-pat)
  "Handle (GRAPH uri patterns...) by matching in the named graph."
  (let ((graph-name (second graph-pat))
        (inner-patterns (cddr graph-pat)))
    (let ((results nil))
      (dolist (env envs)
        (let* ((resolved-name (if (variable-p graph-name)
                                  (or (lookup-binding graph-name env) graph-name)
                                  graph-name))
               (new-envs (match-in-graph g inner-patterns resolved-name)))
          (dolist (ne new-envs)
            (push (append ne env) results))))
      (nreverse results))))

(defun match-in-graph (g patterns graph-name)
  "Match patterns only against triples in the named graph.
Falls back to default graph if named graph is empty."
  (let ((quads (get-quads g :graph graph-name)))
    (if quads
        (let ((temp (make-graph)))
          (dolist (tr quads)
            (add-triple temp (triple-subject tr) (triple-predicate tr) (triple-object tr)))
          (match-with-paths temp patterns))
        ;; Fallback: query default graph
        (match-with-paths g patterns))))


;;; ==========================================================================
;;; Query Cursor / Pagination
;;; ==========================================================================

(defstruct (query-cursor (:constructor %make-query-cursor))
  results
  (offset 0 :type fixnum)
  (page-size 10 :type fixnum))

(defun make-query-cursor (g expr &key (page-size 10))
  "Create a cursor for paginated query results."
  ;; Strip any existing limit/offset from expr and execute full query
  (let ((clean-expr (remove-if (lambda (clause)
                                 (and (listp clause)
                                      (member (car clause) '(limit offset))))
                               expr)))
    (%make-query-cursor :results (query g clean-expr)
                        :page-size page-size)))

(defun cursor-next (cursor)
  "Return the next page of results from CURSOR."
  (let* ((results (query-cursor-results cursor))
         (offset (query-cursor-offset cursor))
         (size (query-cursor-page-size cursor))
         (page (subseq results
                       (min offset (length results))
                       (min (+ offset size) (length results)))))
    (setf (query-cursor-offset cursor) (+ offset size))
    page))

(defun cursor-done-p (cursor)
  "Return T if all results have been consumed."
  (>= (query-cursor-offset cursor)
      (length (query-cursor-results cursor))))

;;; ==========================================================================
;;; SPARQL SERVICE (federated queries)
;;; ==========================================================================

(defun service-pattern-p (p)
  "Return T if P is a SERVICE pattern."
  (and (listp p) (eq (first p) 'service)))

(defun patterns-to-sparql (patterns vars)
  "Serialize triple patterns and variable list into a SPARQL SELECT string."
  (format nil "SELECT ~{~A ~}WHERE { ~{~A~} }"
          (mapcar (lambda (v) (sparql-variable-text v vars)) vars)
          (mapcar (lambda (pat)
                    (format nil "~A ~A ~A . "
                            (term-to-sparql (first pat) vars)
                            (term-to-sparql (second pat) vars)
                            (term-to-sparql (third pat) vars)))
                  patterns)))

(defun sparql-variable-text (var vars)
  "The SPARQL text of the variable symbol VAR, one of VARS. An upcased
name (?X, as SPARQL-TOKENIZE makes it for ?x) is written in lower case,
as before, unless another of VARS has that lower-case name (|?x|, made
for a query that also spells it ?X); a name with lower-case letters is
written as it is. So distinct variables stay distinct."
  (let* ((name (subseq (symbol-name var) 1))
         (down (string-downcase name)))
    (format nil "?~A"
            (if (or (string/= name (string-upcase name))
                    (some (lambda (v)
                            (and (not (eq v var)) (symbolp v)
                                 (string= (symbol-name v) down :start1 1)))
                          vars))
                name
                down))))

(defun term-to-sparql (term &optional vars)
  "Convert a query term to SPARQL syntax. VARS are the variables of the
query, see SPARQL-VARIABLE-TEXT."
  (cond
    ((and (symbolp term) (char= #\? (char (symbol-name term) 0)))
     (sparql-variable-text term vars))
    ((stringp term) (format nil "<~A>" term))
    (t (format nil "~A" term))))

(defun query-remote-sparql (url sparql-string)
  "Send a SPARQL query to a remote endpoint, return list of binding alists."
  (multiple-value-bind (body status)
      (drakma:http-request url
                           :method :get
                           :parameters (list (cons "query" sparql-string))
                           :accept "application/json")
    (when (/= status 200)
      (return-from query-remote-sparql nil))
    (let* ((json (jzon:parse (if (stringp body) body
                                 (flexi-streams:octets-to-string body :external-format :utf-8))))
           (results (gethash "results" json)))
      (when results
        (map 'list
             (lambda (row)
               (let ((bindings nil))
                 (loop for i from 0 below (length row) do
                   (push (aref row i) bindings))
                 (nreverse bindings)))
             results)))))

(defun collect-variables (patterns)
  "Collect all ?variables from a list of triple patterns."
  (let ((vars nil))
    (dolist (pat patterns)
      (dolist (term pat)
        (when (and (symbolp term) (char= #\? (char (symbol-name term) 0)))
          (pushnew term vars))))
    (nreverse vars)))

(defun apply-service-pattern (envs service-pat)
  "Execute a SERVICE pattern against a remote endpoint and join with local bindings."
  (let* ((url (second service-pat))
         (patterns (third service-pat))
         (svc-vars (collect-variables patterns))
         (result-envs nil))
    (dolist (env envs)
      ;; Substitute bound variables into patterns
      (let ((bound-patterns
              (mapcar (lambda (pat)
                        (mapcar (lambda (term)
                                  (if (and (symbolp term)
                                           (char= #\? (char (symbol-name term) 0))
                                           (assoc term env))
                                      (cdr (assoc term env))
                                      term))
                                pat))
                      patterns)))
        ;; Build query with remaining unbound vars
        (let* ((unbound (remove-if (lambda (v) (assoc v env)) svc-vars))
               (all-vars (or unbound svc-vars))
               (query-str (patterns-to-sparql bound-patterns all-vars))
               (remote-results (query-remote-sparql url query-str)))
          (if remote-results
              (dolist (row remote-results)
                (let ((new-env (copy-list env)))
                  ;; Bind unbound vars from remote results
                  (loop for var in all-vars
                        for val in row
                        do (unless (assoc var new-env)
                             (push (cons var val) new-env)))
                  (push new-env result-envs)))
              ;; No results from remote — this env is dropped (inner join)
              ))))
    (nreverse result-envs)))
