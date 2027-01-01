;;;; sparql-parser.lisp
;;;; Parse SPARQL query strings into Ariadne DSL and execute

(in-package #:ariadne)

(defvar *sparql-anon-counter* 0)

(defun sparql (g query-string)
  "Parse and execute a SPARQL query string against graph G.
Delegates to SPARQL-VIA-ALGEBRA, the algebra evaluator that the W3C
SPARQL 1.1 query tests run against (see docs/conformance.md). Earlier
versions ran the string through the older s-expression query-DSL
interpreter instead,
which never supported a UNION of three or more branches, or a property
path inside FILTER EXISTS / FILTER NOT EXISTS, when reached via the
string parser. See CHANGELOG.md."
  (sparql-via-algebra g query-string))

(defun parse-sparql (str)
  "Parse a SPARQL query string into an Ariadne DSL expression. Signals an
error for a syntax error, including brackets that are not closed, a
query that ends inside a pattern or an expression, and tokens after the
end of the query."
  (let ((tokens (sparql-tokenize str))
        (prefixes (make-hash-table :test 'equal)))
    (sparql-check-brackets tokens)
    (let ((result (sparql-blank-nodes-to-variables (sparql-parse-query tokens prefixes))))
      (validate-sparql result)
      result)))

(defun sparql-check-brackets (tokens)
  "Signal a syntax error unless the ( ) [ ] and { } tokens of TOKENS, as
SPARQL-TOKENIZE returns them, are balanced and properly nested."
  (let ((open nil))
    (dolist (tok tokens)
      (when (stringp tok)
        (cond ((member tok '("(" "[" "{") :test #'string=) (push tok open))
              ((member tok '(")" "]" "}") :test #'string=)
               (let ((opener (cond ((string= tok ")") "(") ((string= tok "]") "[") (t "{"))))
                 (cond ((null open)
                        (error "SPARQL: ~A without a matching ~A" tok opener))
                       ((string/= (car open) opener)
                        (error "SPARQL: ~A where the ~A before it is not closed" tok (car open)))
                       (t (pop open))))))))
    (when open
      (error "SPARQL: the query ends before ~A is closed" (car open)))))

(defun sparql-token-text (toks)
  "The first token of TOKS for an error message, or the end of the query."
  (if toks (format nil "~S" (car toks)) "the end of the query"))

(defun sparql-token-is (tok word)
  "Is the token TOK the punctuation or keyword WORD (compared without case)?"
  (and (stringp tok) (string-equal tok word)))

(defun sparql-expect (toks word what)
  "The tokens after the first token of TOKS, which must be WORD (see
SPARQL-TOKEN-IS); else a syntax error saying that WORD was expected in
WHAT."
  (if (and toks (sparql-token-is (car toks) word))
      (cdr toks)
      (error "SPARQL: expected ~A ~A, got ~A" word what (sparql-token-text toks))))

(defun sparql-check-blank-node-scopes (elements)
  "Signal a syntax error if a blank node label is used in two different
basic graph patterns (19.6). A BGP is a run of triple patterns of one
group; FILTERs don't break it, other group elements do."
  (let ((owner (make-hash-table :test 'equal))
        (next-id 0))
    (labels ((triple-p (e)
               (and (consp e) (= 3 (length e))
                    (not (and (symbolp (car e)) (not (variable-p (car e)))))))
             (tag (e)
               (and (consp e) (symbolp (car e)) (not (variable-p (car e))) (symbol-name (car e))))
             (note (label id)
               (let ((old (gethash label owner)))
                 (cond ((null old) (setf (gethash label owner) id))
                       ((/= old id)
                        (error "SPARQL: blank node ~A is used in two basic graph patterns" label)))))
             (group (elts)
               (let ((id (incf next-id)))
                 (dolist (e elts)
                   (cond ((triple-p e)
                          (dolist (x (list (first e) (third e)))
                            (when (blank-node-p x) (note x id))))
                         ((member (tag e) '("FILTER" "EXISTS" "NOT-EXISTS") :test #'string-equal)
                          (when (member (tag e) '("EXISTS" "NOT-EXISTS") :test #'string-equal)
                            (group (rest e))))
                         (t
                          (setf id (incf next-id))
                          (let ((tg (tag e)))
                            (cond ((member tg '("OPTIONAL" "MINUS" "GROUP") :test #'string-equal)
                                   (group (rest e)))
                                  ((member tg '("GRAPH" "SERVICE") :test #'string-equal)
                                   (group (third e)))
                                  ((string-equal tg "UNION")
                                   (dolist (b (rest e)) (when (consp b) (group (rest b)))))))
                          (setf id (incf next-id))))))))
      (group elements))))

(defun sparql-blank-nodes-to-variables (expr)
  "Blank node labels in the WHERE clause of EXPR (_:b) become variables
?_BN_b that are not returned by SELECT * (18.2.1: blank nodes in a
pattern act as variables). CONSTRUCT templates keep their blank nodes."
  (let ((where (find-if (lambda (c) (and (consp c) (symbolp (car c)) (sym-name-equal (car c) "WHERE")))
                        (cdr expr))))
    (when where (sparql-check-blank-node-scopes (rest where))))
  (labels ((walk (x)
             (cond ((blank-node-p x)
                    (intern (concatenate 'string "?_BN_" (string-upcase (subseq x 2))) :ariadne))
                   ((consp x) (cons (walk (car x)) (walk (cdr x))))
                   (t x))))
    ;; The WHERE clause is the second element of ASK, a later one of
    ;; SELECT and CONSTRUCT (whose second element, the template, is kept)
    (if (consp expr)
        (cons (first expr)
              (mapcar (lambda (c)
                        (if (and (consp c) (symbolp (car c)) (sym-name-equal (car c) "WHERE"))
                            (walk c)
                            c))
                      (rest expr)))
        expr)))

(defun validate-sparql (expr)
  "Validate parsed SPARQL expression per spec. Signals error on invalid queries."
  (when (and (consp expr) (symbolp (first expr)))
    (let ((form (symbol-name (first expr))))
      (when (or (string-equal form "SELECT") (string-equal form "SELECT-DISTINCT"))
        (validate-select expr))
      (when (string-equal form "CONSTRUCT")
        (validate-construct expr))
      ;; Validate subqueries in WHERE
      (let ((where (find-if (lambda (c) (and (consp c) (symbolp (car c))
                                             (string-equal (symbol-name (car c)) "WHERE")))
                            (cddr expr))))
        (when where (validate-group (rest where)))))))

(defun validate-select (expr)
  "Validate SELECT query per spec Section 18.2.4."
  (let* ((vars (second expr))
         (body (cddr expr))
         (group-by-vars nil)  ; simple variable GROUP BY terms
         (group-by-exprs nil) ; expression GROUP BY terms (without AS)
         (has-group-by nil)
         (projections nil)
         (project-exprs nil)  ; (alias . expr) pairs
         (has-aggregate nil))
    ;; Collect clauses
    (dolist (clause body)
      (when (and (consp clause) (symbolp (car clause)))
        (let ((tag (symbol-name (car clause))))
          (cond
            ((string-equal tag "GROUP-BY")
             (setf has-group-by t)
             (let ((v (second clause)))
               (if (symbolp v) (push v group-by-vars) (setf has-group-by t))))
            ((string-equal tag "GROUP-BY-MULTI")
             (setf has-group-by t)
             (dolist (v (if (listp (second clause)) (second clause) (list (second clause))))
               (when (symbolp v) (push v group-by-vars))))
            ((string-equal tag "GROUP-BY-EXPR")
             (setf has-group-by t)
             (push (second clause) group-by-vars))  ; alias variable
            ((string-equal tag "GROUP-BY-EXPR-ONLY")
             (setf has-group-by t)
             (push (second clause) group-by-exprs))
            ((string-equal tag "PROJECT")
             (push (second clause) projections)
             (push (cons (second clause) (third clause)) project-exprs)
             (when (and (consp (third clause)) (symbolp (car (third clause)))
                        (member (symbol-name (car (third clause)))
                                '("COUNT" "SUM" "AVG" "MIN" "MAX" "GROUP_CONCAT" "SAMPLE"
                                  "COUNT-DISTINCT" "SUM-DISTINCT" "AVG-DISTINCT"
                                  "MIN-DISTINCT" "MAX-DISTINCT" "SAMPLE-DISTINCT"
                                  "GROUP-CONCAT" "GROUP-CONCAT-DISTINCT")
                                :test #'string-equal))
               (setf has-aggregate t)))))))
    ;; Rule: SELECT * with GROUP BY is not allowed
    (when (and has-group-by (or (eq vars '*) (equal vars '("*"))))
      (error "SELECT * not allowed with GROUP BY"))
    ;; Rule: with GROUP BY, non-aggregated SELECT variables must be simple GROUP BY vars
    (when has-group-by
      (dolist (v (if (listp vars) vars nil))
        (when (and (symbolp v) (not (member v group-by-vars))
                   (not (member v projections)))
          (error "Variable ~A in SELECT is not in GROUP BY and not aggregated" v))))
    ;; Rule: PROJECT expressions must only use grouped variables or aggregates
    (when has-group-by
      (labels ((check-expr (e)
                 (cond
                   ((symbolp e)
                    (when (and (variable-p e) (not (member e group-by-vars)))
                      (error "Non-grouped variable ~A in SELECT expression" e)))
                   ((consp e)
                    (unless (and (symbolp (car e))
                                 (member (symbol-name (car e))
                                         '("COUNT" "SUM" "AVG" "MIN" "MAX" "GROUP_CONCAT" "SAMPLE"
                                           "COUNT-DISTINCT" "SUM-DISTINCT" "AVG-DISTINCT"
                                           "MIN-DISTINCT" "MAX-DISTINCT" "SAMPLE-DISTINCT"
                                           "GROUP-CONCAT" "GROUP-CONCAT-DISTINCT")
                                         :test #'string-equal))
                      (dolist (sub (cdr e)) (check-expr sub)))))))
        (dolist (pe project-exprs)
          (check-expr (cdr pe)))))
    ;; Rule: mixing aggregates and bare variables without GROUP BY
    (when (and has-aggregate (not has-group-by) (listp vars))
      (dolist (v vars)
        (when (and (symbolp v) (not (member v projections)))
          (error "Variable ~A used with aggregate but no GROUP BY" v))))
    ;; Rule: duplicate aliases
    (let ((seen nil))
      (dolist (p projections)
        (when (member p seen)
          (error "Duplicate alias ~A in SELECT" p))
        (push p seen)))
    ;; Rule: SELECT alias must not conflict with inner subquery projection
    (let ((where (find-if (lambda (c) (and (consp c) (symbolp (car c))
                                           (string-equal (symbol-name (car c)) "WHERE")))
                          body)))
      (when where
        (dolist (e (rest where))
          (when (and (consp e) (symbolp (car e))
                     (string-equal (symbol-name (car e)) "SUBQUERY"))
            (let ((sub-vars (second (second e))))
              (when (listp sub-vars)
                (dolist (p projections)
                  (when (member p sub-vars)
                    (error "SELECT alias ~A conflicts with variable from inner subquery" p)))))))))
    ;; Rule: SELECT variables must be symbols (not strings or lists)
    (when (listp vars)
      (dolist (v vars)
        (unless (or (symbolp v) (stringp v))
          (error "Invalid SELECT variable: ~A" v))
        (when (and (stringp v) (not (string= v "*")))
          (error "Invalid SELECT variable: ~A" v))))))

(defun validate-construct (expr)
  "Validate CONSTRUCT query."
  ;; Check for CONSTRUCT WHERE shorthand: template = WHERE patterns
  ;; In shorthand form, FILTER and GRAPH are not allowed
  (let* ((body (cddr expr))
         (where (find-if (lambda (c) (and (consp c) (symbolp (car c))
                                          (string-equal (symbol-name (car c)) "WHERE")))
                         body))
         (template (second expr)))
    ;; Shorthand: template equals WHERE patterns
    (when (and where template (equal template (list (rest where))))
      ;; This is CONSTRUCT WHERE — check restrictions
      ;; Actually we need to check the original query, not the parsed form
      ;; The parser already strips FILTER from CONSTRUCT WHERE
      ;; So we check if the template has the same patterns as WHERE
      nil)
    ;; Check for FROM in CONSTRUCT WHERE (constructwhere04)
    ;; This is handled by checking if there's a FROM clause
    ))

(defun validate-group (elements)
  "Validate group graph pattern elements per Section 19.6.
   BIND variable must not already be in scope from the SAME group.
   Variables from nested groups and UNION branches propagate into scope."
  (let ((in-scope nil))
    (dolist (e elements)
      (cond
        ;; Triple pattern — variables go in scope
        ((and (consp e) (= 3 (length e)) (not (and (symbolp (car e))
                                                    (member (symbol-name (car e))
                                                            '("FILTER" "OPTIONAL" "MINUS" "UNION" "GRAPH"
                                                              "BIND" "INLINE-BIND" "VALUES" "NOT-EXISTS"
                                                              "EXISTS" "SUBQUERY" "SERVICE" "GROUP")
                                                            :test #'string-equal))))
         (dolist (term e)
           (when (and (symbolp term) (> (length (symbol-name term)) 0)
                      (char= #\? (char (symbol-name term) 0)))
             (pushnew term in-scope))))
        ;; BIND / INLINE-BIND — target variable must not be in scope in THIS group
        ((and (consp e) (symbolp (car e))
              (or (string-equal (symbol-name (car e)) "BIND")
                  (string-equal (symbol-name (car e)) "INLINE-BIND")))
         (let ((var (second e)))
           (when (member var in-scope)
             (error "BIND variable ~A already in scope" var))
           (pushnew var in-scope)))
        ;; Nested GROUP — variables propagate, validate inner scope separately
        ((and (consp e) (symbolp (car e)) (string-equal (symbol-name (car e)) "GROUP"))
         (validate-group (rest e))
         (dolist (v (collect-group-vars (rest e)))
           (pushnew v in-scope)))
        ;; UNION — variables from all branches propagate
        ((and (consp e) (symbolp (car e)) (string-equal (symbol-name (car e)) "UNION"))
         (dolist (branch (rest e))
           (when (consp branch)
             (validate-group (rest branch))
             (dolist (v (collect-group-vars (rest branch)))
               (pushnew v in-scope)))))
        ;; OPTIONAL — validate inner scope, variables propagate
        ((and (consp e) (symbolp (car e)) (string-equal (symbol-name (car e)) "OPTIONAL"))
         (validate-group (rest e))
         (dolist (v (collect-group-vars (rest e)))
           (pushnew v in-scope)))
        ;; Recurse into subqueries
        ((and (consp e) (symbolp (car e)) (string-equal (symbol-name (car e)) "SUBQUERY"))
         (validate-sparql (second e)))))))

(defun collect-group-vars (elements)
  "Collect all variables visible from a group pattern (including nested groups/unions)."
  (let ((vars nil))
    (dolist (e elements vars)
      (cond
        ((and (consp e) (= 3 (length e))
              (not (and (symbolp (car e))
                        (member (symbol-name (car e))
                                '("FILTER" "OPTIONAL" "MINUS" "UNION" "GRAPH"
                                  "BIND" "INLINE-BIND" "VALUES" "NOT-EXISTS"
                                  "EXISTS" "SUBQUERY" "SERVICE" "GROUP")
                                :test #'string-equal))))
         (dolist (term e)
           (when (and (symbolp term) (> (length (symbol-name term)) 0)
                      (char= #\? (char (symbol-name term) 0)))
             (pushnew term vars))))
        ;; BIND/INLINE-BIND — the bound variable is in scope
        ((and (consp e) (symbolp (car e))
              (or (string-equal (symbol-name (car e)) "BIND")
                  (string-equal (symbol-name (car e)) "INLINE-BIND")))
         (pushnew (second e) vars))
        ;; Nested GROUP — variables propagate
        ((and (consp e) (symbolp (car e)) (string-equal (symbol-name (car e)) "GROUP"))
         (dolist (v (collect-group-vars (rest e)))
           (pushnew v vars)))
        ;; UNION — variables from all branches propagate
        ((and (consp e) (symbolp (car e)) (string-equal (symbol-name (car e)) "UNION"))
         (dolist (branch (rest e))
           (when (consp branch)
             (dolist (v (collect-group-vars (rest branch)))
               (pushnew v vars)))))
        ;; OPTIONAL — variables propagate
        ((and (consp e) (symbolp (car e)) (string-equal (symbol-name (car e)) "OPTIONAL"))
         (dolist (v (collect-group-vars (rest e)))
           (pushnew v vars)))
        ;; SUBQUERY — projected variables propagate
        ((and (consp e) (symbolp (car e)) (string-equal (symbol-name (car e)) "SUBQUERY"))
         (let* ((sub (second e))
                (sub-vars (when (consp sub) (second sub))))
           (when (listp sub-vars)
             (dolist (v sub-vars)
               (when (symbolp v) (pushnew v vars))))))))))

;;; ==========================================================================
;;; Tokenizer
;;; ==========================================================================

(defun pn-chars-base-p (c)
  "PN_CHARS_BASE per SPARQL grammar [164]."
  (let ((code (char-code c)))
    (or (<= (char-code #\A) code (char-code #\Z))
        (<= (char-code #\a) code (char-code #\z))
        (<= #x00C0 code #x00D6) (<= #x00D8 code #x00F6)
        (<= #x00F8 code #x02FF) (<= #x0370 code #x037D)
        (<= #x037F code #x1FFF) (<= #x200C code #x200D)
        (<= #x2070 code #x218F) (<= #x2C00 code #x2FEF)
        (<= #x3001 code #xD7FF) (<= #xF900 code #xFDCF)
        (<= #xFDF0 code #xFFFD) (<= #x10000 code #xEFFFF))))

(defun pn-chars-u-p (c)
  "PN_CHARS_U per SPARQL grammar [165]."
  (or (pn-chars-base-p c) (char= c #\_)))

(defun pn-chars-p (c)
  "PN_CHARS per SPARQL grammar [167]."
  (or (pn-chars-u-p c) (char= c #\-)
      (digit-char-p c)
      (let ((code (char-code c)))
        (or (= code #x00B7)
            (<= #x0300 code #x036F)
            (<= #x203F code #x2040)))))

(defun varname-char-p (c)
  "VARNAME character per SPARQL grammar [166]."
  (or (pn-chars-u-p c) (digit-char-p c)
      (let ((code (char-code c)))
        (or (= code #x00B7)
            (<= #x0300 code #x036F)
            (<= #x203F code #x2040)))))

(defparameter *sparql-string-escape-chars* '(#\t #\n #\r #\b #\f #\" #\' #\\ #\u #\U)
  "Characters allowed right after a backslash in a SPARQL string literal,
per the ECHAR ([159]) and UCHAR ([26]) grammar productions.")

(defun validate-string-escapes (s)
  "Validate escapes in a string token. Reject any backslash escape other
than ECHAR/UCHAR ([159]/[26]), and reject \\u/\\U surrogate codepoints."
  (let ((i 0) (len (length s)))
    (loop while (< i len) do
      (if (and (char= #\\ (char s i)) (< (1+ i) len))
          (let ((nc (char s (1+ i))))
            (unless (member nc *sparql-string-escape-chars*)
              (error "SPARQL: invalid escape sequence \\~A in string literal" nc))
            (cond
              ((char= nc #\u)
               (when (< (+ i 6) len)
                 (let ((cp (parse-integer s :start (+ i 2) :end (+ i 6) :radix 16 :junk-allowed t)))
                   (when (and cp (<= #xD800 cp #xDFFF))
                     (error "Invalid surrogate codepoint in string: \\u~4,'0X" cp))))
               (incf i 6))
              ((char= nc #\U)
               (when (< (+ i 10) len)
                 (let ((cp (parse-integer s :start (+ i 2) :end (+ i 10) :radix 16 :junk-allowed t)))
                   (when (and cp (<= #xD800 cp #xDFFF))
                     (error "Invalid surrogate codepoint in string: \\U~8,'0X" cp))))
               (incf i 10))
              (t (incf i 2))))
          (incf i)))))

(defun sparql-string-token-p (tok)
  "True if TOK is a string literal token: '...', \"...\", '''...''' or
\"\"\"...\"\"\", optionally followed by @lang or ^^type."
  (and (stringp tok) (> (length tok) 1)
       (member (char tok 0) '(#\" #\'))))

(defun split-sparql-string-token (tok)
  "Split a string literal token into its raw (still escaped) content and
the suffix after the closing quote (\"\", \"@lang\" or \"^^type\")."
  (let* ((q (char tok 0))
         (len (length tok))
         (long (and (>= len 6) (char= q (char tok 1)) (char= q (char tok 2))))
         (start (if long 3 1))
         (i start))
    (loop while (< i len) do
      (cond
        ((char= (char tok i) #\\) (incf i 2))
        ((and (char= (char tok i) q)
              (or (not long)
                  (and (<= (+ i 3) len) (char= q (char tok (+ i 1))) (char= q (char tok (+ i 2))))))
         (return-from split-sparql-string-token
           (values (subseq tok start i) (subseq tok (+ i (if long 3 1))))))
        (t (incf i))))
    (error "SPARQL: unterminated string literal ~A" tok)))

(defun unescape-sparql-string (s)
  "Unescape the content of a SPARQL string literal per ECHAR/UCHAR
([159]/[26]). Assumes S has already passed VALIDATE-STRING-ESCAPES."
  (let ((out (make-string-output-stream))
        (i 0) (len (length s)))
    (loop while (< i len) do
      (let ((c (char s i)))
        (if (and (char= c #\\) (< (1+ i) len))
            (let ((nc (char s (1+ i))))
              (case nc
                (#\t (write-char #\Tab out) (incf i 2))
                (#\n (write-char #\Newline out) (incf i 2))
                (#\r (write-char #\Return out) (incf i 2))
                (#\b (write-char #\Backspace out) (incf i 2))
                (#\f (write-char #\Page out) (incf i 2))
                (#\" (write-char #\" out) (incf i 2))
                (#\' (write-char #\' out) (incf i 2))
                (#\\ (write-char #\\ out) (incf i 2))
                (#\u (write-char (code-char
                                   (parse-integer s :start (+ i 2) :end (+ i 6) :radix 16))
                                  out)
                     (incf i 6))
                (#\U (write-char (code-char
                                   (parse-integer s :start (+ i 2) :end (+ i 10) :radix 16))
                                  out)
                     (incf i 10))
                (t (error "SPARQL: invalid escape sequence \\~A in string literal" nc))))
            (progn (write-char c out) (incf i)))))
    (get-output-stream-string out)))

(defun sparql-number-token (text)
  "The token for the number TEXT (grammar INTEGER, DECIMAL, DOUBLE, with
an optional sign). A number with an exponent is an xsd:double literal,
as in Turtle data. An integer or decimal is a bare Lisp number when TEXT
is the form Ariadne prints for it, else a literal that keeps TEXT as its
lexical form (01, +1, 1.50), so it matches the same literal in the data.
Numbers are read as the importers read them (READ-XSD-NUMBER): a double
too large for a single float (1e40) is a double float, and a number
beyond the double range (1e400) is a literal with TEXT as its value,
as in data; SPARQL compares and computes with it as an infinity
(SPARQL-NUMBER-VALUE)."
  (let* ((exponentp (find-if (lambda (c) (char-equal c #\e)) text))
         (v (handler-case (read-xsd-number (string-left-trim "+" text))
              (reader-error () nil))))
    (cond ((not (realp v))
           (intern-literal text (if exponentp +xsd-double+ +xsd-decimal+)))
          (exponentp
           (intern-literal v +xsd-double+ nil text))
          ((string= text (canonical-lexical-form v)) v)
          (t (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+) nil text)))))

(defun sparql-tokenize (str)
  "Tokenize a SPARQL query string per SPARQL 1.1 grammar.
A variable ?name or $name (the same variable, grammar [108]-[109])
becomes the symbol ?NAME, upcased and interned in *PACKAGE*, as in
earlier versions, so a result binding is found under the symbol the Lisp
reader makes of '?name. SPARQL variable names are case-sensitive (19.8),
so when STR spells one name in two ways that differ only in case (?x and
?X), the spellings are different variables: the spelling in upper case,
if STR has it, keeps the upcased symbol, and every other spelling becomes
a symbol whose name is written as in STR (|?x|)."
  (let ((tokens nil)
        (var-spellings (make-hash-table :test 'equal))
        (pos 0)
        (paren-depth 0)
        (len (length str)))
    (labels
        ((skip-ws ()
           (loop
             (loop while (and (< pos len)
                              (member (char str pos) '(#\Space #\Tab #\Newline #\Return)))
                   do (incf pos))
             (if (and (< pos len) (char= (char str pos) #\#))
                 (loop while (and (< pos len) (char/= (char str pos) #\Newline))
                       do (incf pos))
                 (return))))
         (read-string (quote-char)
           ;; Handle single and triple-quoted strings
           (let ((start pos) (triple nil))
             ;; Check for triple quote
             (when (and (<= (+ pos 3) len)
                        (char= quote-char (char str (1+ pos)))
                        (char= quote-char (char str (+ pos 2))))
               (setf triple t))
             (if triple
                 (progn
                   (incf pos 3) ; skip opening """/' ''
                   (loop while (< pos len) do
                     (cond
                       ((and (<= (+ pos 3) len)
                             (char= quote-char (char str pos))
                             (char= quote-char (char str (1+ pos)))
                             (char= quote-char (char str (+ pos 2))))
                        (incf pos 3) (return))
                       ((char= #\\ (char str pos)) (incf pos 2))
                       (t (incf pos)))))
                 (progn
                   (incf pos) ; skip opening quote
                   (loop while (and (< pos len) (char/= quote-char (char str pos)))
                         do (when (char= #\\ (char str pos)) (incf pos))
                            (incf pos))
                   (when (< pos len) (incf pos)))) ; skip closing quote
             ;; Consume ^^type or @lang suffix
             (cond
               ((and (<= (+ pos 2) len) (char= #\^ (char str pos)) (char= #\^ (char str (1+ pos))))
                (incf pos 2)
                (if (and (< pos len) (char= #\< (char str pos)))
                    (let ((end (position #\> str :start pos)))
                      (when end (setf pos (1+ end))))
                    (loop while (and (< pos len)
                                     (not (member (char str pos)
                                                  '(#\Space #\Tab #\Newline #\Return
                                                    #\. #\) #\} #\; #\,))))
                          do (incf pos))))
               ((and (< pos len) (char= #\@ (char str pos)))
                (loop while (and (< pos len)
                                 (not (member (char str pos)
                                              '(#\Space #\Tab #\Newline #\Return
                                                #\. #\) #\} #\; #\,))))
                      do (incf pos))))
             (let ((tok (subseq str start pos)))
               (validate-string-escapes tok)
               (push tok tokens))))
         (pn-local-esc-p (c)
           ;; PN_LOCAL_ESC [173]: characters that can follow '\' in PN_LOCAL
           (member c '(#\_ #\~ #\. #\- #\! #\$ #\& #\' #\( #\) #\* #\+ #\, #\; #\= #\/ #\? #\# #\@ #\%)))
         (read-pn-local ()
           ;; PN_LOCAL: (PN_CHARS_U|':'|[0-9]|PLX) ((PN_CHARS|'.'|':'|PLX)* (PN_CHARS|':'|PLX))?
           (when (and (< pos len)
                      (let ((c (char str pos)))
                        (or (pn-chars-u-p c) (char= c #\:) (digit-char-p c)
                            (and (char= c #\\) (< (1+ pos) len) (pn-local-esc-p (char str (1+ pos))))
                            (char= c #\%))))
             (when (char= #\\ (char str pos)) (incf pos)) ; PLX escape
             (incf pos)
             (loop while (and (< pos len)
                              (let ((c (char str pos)))
                                (or (pn-chars-p c) (char= c #\.) (char= c #\:)
                                    (and (char= c #\\) (< (1+ pos) len) (pn-local-esc-p (char str (1+ pos))))
                                    (char= c #\%))))
                   do (when (char= #\\ (char str pos)) (incf pos))
                      (incf pos))
             ;; Must not end with unescaped '.'
             (loop while (and (> pos 0) (char= #\. (char str (1- pos)))
                              (not (and (> pos 1) (char= #\\ (char str (- pos 2))))))
                   do (decf pos)))))
      (loop while (< pos len) do
        (skip-ws)
        (when (< pos len)
          (let ((ch (char str pos)))
            (cond
              ;; Punctuation (but + before a digit outside ( ) is a signed
              ;; number in a triple pattern, below)
              ((and (member ch '(#\{ #\} #\( #\) #\[ #\] #\. #\+ #\* #\^ #\;))
                    (not (and (char= ch #\+) (= paren-depth 0)
                              (< (1+ pos) len) (digit-char-p (char str (1+ pos))))))
               (case ch (#\( (incf paren-depth)) (#\) (decf paren-depth)))
               (push (string ch) tokens)
               (incf pos))
              ;; | or ||
              ((char= ch #\|)
               (if (and (< (1+ pos) len) (char= #\| (char str (1+ pos))))
                   (progn (push "||" tokens) (incf pos 2))
                   (progn (push "|" tokens) (incf pos))))
              ;; /
              ((char= ch #\/)
               (push "/" tokens)
               (incf pos))
              ;; Variable ?name or $name or ? path operator
              ((or (char= ch #\?) (char= ch #\$))
               (if (and (< (1+ pos) len) (varname-char-p (char str (1+ pos))))
                   (let ((start pos))
                     (incf pos)
                     (loop while (and (< pos len) (varname-char-p (char str pos)))
                           do (incf pos))
                     ;; ?x and $x are the same variable (grammar [108]-[109]).
                     ;; The symbol is made once all spellings are known.
                     (let ((name (subseq str (1+ start) pos)))
                       (pushnew name (gethash (string-upcase name) var-spellings)
                                :test #'string=)
                       (push (cons :sparql-variable name) tokens)))
                   (progn (push (string ch) tokens) (incf pos))))
              ;; URI <...> or comparison operator <, <=
              ((char= ch #\<)
               (cond
                 ;; <> empty URI
                 ((and (< (1+ pos) len) (char= #\> (char str (1+ pos))))
                  (push "" tokens) (incf pos 2))
                 ;; URI: < followed by non-whitespace, non-> (heuristic: not space/tab/nl/=)
                 ((and (< (1+ pos) len)
                       (not (member (char str (1+ pos))
                                    '(#\Space #\Tab #\Newline #\Return #\=))))
                  (let ((end (position #\> str :start (1+ pos))))
                    (if end
                        (let ((uri (subseq str (1+ pos) end)))
                          ;; Validate: no bare \u/\U re-escaping
                          (push uri tokens)
                          (setf pos (1+ end)))
                        (error "Unterminated URI at position ~A" pos))))
                 ;; Comparison operator < or <=
                 (t
                  (incf pos)
                  (when (and (< pos len) (char= #\= (char str pos)))
                    (incf pos))
                  (push (intern (subseq str (- pos (if (and (> pos 1) (char= #\= (char str (1- pos)))) 2 1)) pos)) tokens))))
              ;; String literals " or '
              ((or (char= ch #\") (char= ch #\'))
               (read-string ch))
              ;; Number
              ;; INTEGER, DECIMAL, DOUBLE (grammar [146]-[154]): a '.' belongs
              ;; to the number only when a digit follows it (123.0. is 123.0
              ;; then '.'), an exponent only when digits follow it.
              ((or (digit-char-p ch)
                   (and (member ch '(#\- #\+)) (< (1+ pos) len) (digit-char-p (char str (1+ pos)))))
               (let ((start pos))
                 (incf pos)
                 (flet ((digits () (loop while (and (< pos len) (digit-char-p (char str pos)))
                                         do (incf pos))))
                   (digits)
                   (when (and (< (1+ pos) len) (char= #\. (char str pos))
                              (digit-char-p (char str (1+ pos))))
                     (incf pos)
                     (digits))
                   (when (and (< pos len) (member (char str pos) '(#\e #\E)))
                     (let ((e pos))
                       (incf pos)
                       (when (and (< pos len) (member (char str pos) '(#\+ #\-)))
                         (incf pos))
                       (if (and (< pos len) (digit-char-p (char str pos)))
                           (digits)
                           (setf pos e)))))
                 (push (sparql-number-token (subseq str start pos)) tokens)))
              ;; Comparison operators (>, >=, =, !=, !)
              ((member ch '(#\> #\= #\!))
               (let ((start pos))
                 (incf pos)
                 (when (and (< pos len) (char= #\= (char str pos)))
                   (incf pos))
                 (push (intern (subseq str start pos)) tokens)))
              ((char= ch #\&)
               (incf pos)
               (when (and (< pos len) (char= #\& (char str pos)))
                 (incf pos))
               (push "&&" tokens))
              ((char= ch #\,)
               (push "," tokens)
               (incf pos))
              ;; Blank node _:label per [142] BLANK_NODE_LABEL
              ((and (char= ch #\_) (< (1+ pos) len) (char= #\: (char str (1+ pos))))
               (let ((start pos))
                 (incf pos 2) ; skip _:
                 ;; First char must be PN_CHARS_U | [0-9]
                 (unless (and (< pos len)
                              (let ((c (char str pos)))
                                (or (pn-chars-u-p c) (digit-char-p c))))
                   (error "Invalid blank node label at position ~A" start))
                 (incf pos)
                 ;; Rest: (PN_CHARS | '.')* PN_CHARS — no ':' allowed
                 (loop while (and (< pos len)
                                  (let ((c (char str pos)))
                                    (or (pn-chars-p c) (char= c #\.))))
                       do (incf pos))
                 ;; Must not end with '.'
                 (loop while (and (> pos (+ start 2)) (char= #\. (char str (1- pos))))
                       do (decf pos))
                 (push (subseq str start pos) tokens)))
              ;; Prefixed name starting with ':' (empty prefix)
              ((char= ch #\:)
               (let ((start pos))
                 (incf pos) ; consume ':'
                 (read-pn-local)
                 (push (subseq str start pos) tokens)))
              ;; Keyword or prefixed name (prefix:local)
              ((pn-chars-base-p ch)
               (let ((start pos))
                 ;; Read PN_PREFIX: PN_CHARS_BASE ((PN_CHARS|'.')* PN_CHARS)?
                 (incf pos)
                 (loop while (and (< pos len)
                                  (let ((c (char str pos)))
                                    (or (pn-chars-p c) (char= c #\.))))
                       do (incf pos))
                 ;; PN_PREFIX must not end with '.'
                 (loop while (and (> pos start) (char= #\. (char str (1- pos))))
                       do (decf pos))
                 (cond
                   ;; Hit ':' — this is PNAME_NS (possibly followed by PN_LOCAL)
                   ((and (< pos len) (char= #\: (char str pos)))
                    (incf pos) ; consume ':'
                    (read-pn-local)
                    (push (subseq str start pos) tokens))
                   ;; No colon — plain keyword
                   (t
                    (push (subseq str start pos) tokens)))))
              ;; Minus not followed by a digit: binary or unary minus
              ((char= ch #\-)
               (push "-" tokens)
               (incf pos))
              ;; Anything else is an error
              (t
               (error "Unexpected character '~A' (code ~A) at position ~A"
                      ch (char-code ch) pos)))))))
    (flet ((variable-symbol (name)
             (let ((up (string-upcase name)))
               (intern (concatenate 'string "?"
                                    (if (or (string= name up)
                                            (null (cdr (gethash up var-spellings))))
                                        up
                                        name))))))
      (mapcar (lambda (tok)
                (if (and (consp tok) (eq (car tok) :sparql-variable))
                    (variable-symbol (cdr tok))
                    tok))
              (nreverse tokens)))))

;;; ==========================================================================
;;; Parser
;;; ==========================================================================

(defun sparql-extract-dataset-clauses (toks prefixes)
  "Remove the DatasetClauses (FROM iri, FROM NAMED iri; grammar [13]-[16])
from TOKS: FROM outside any { } or ( ), before a top-level WHERE.
Returns (values remaining-tokens from-iris from-named-iris)."
  (let ((out nil) (from nil) (named nil) (depth 0))
    (loop while toks do
      (let ((tok (pop toks)))
        (cond ((and (stringp tok) (member tok '("{" "(") :test #'string=))
               (incf depth) (push tok out))
              ((and (stringp tok) (member tok '("}" ")") :test #'string=))
               (decf depth) (push tok out))
              ((and (= depth 0) (stringp tok) (string-equal tok "WHERE"))
               (push tok out)
               (return))
              ((and (= depth 0) (stringp tok) (string-equal tok "FROM"))
               (let ((namedp (and toks (stringp (car toks)) (string-equal (car toks) "NAMED"))))
                 (when namedp (pop toks))
                 (let ((iri (and toks (sparql-resolve-term (pop toks) prefixes))))
                   (unless (and (stringp iri) (not (sparql-string-token-p iri)))
                     (error "SPARQL: FROM~:[~; NAMED~] needs an IRI" namedp))
                   (if namedp (pushnew iri named :test #'equal) (pushnew iri from :test #'equal)))))
              (t (push tok out)))))
    (values (nconc (nreverse out) toks) (nreverse from) (nreverse named))))

(defun sparql-parse-prologue (toks prefixes)
  "Parse a Prologue (grammar [4]-[6]): the BASE and PREFIX declarations
at the start of TOKS. They are recorded in PREFIXES, where the key \"\"
holds the base IRI; a relative BASE and the PREFIX IRIs are resolved
against the base declared before them. Returns the remaining tokens."
  (loop while (and toks (or (string-equal (car toks) "PREFIX")
                            (string-equal (car toks) "BASE"))) do
    (cond
      ((string-equal (car toks) "BASE")
       (pop toks)
       ;; A relative BASE resolves against the previous one
       (setf (gethash "" prefixes)
             (let ((b (pop toks)))
               (if (gethash "" prefixes) (resolve-iri-reference b (gethash "" prefixes)) b))))
      ((string-equal (car toks) "PREFIX")
       (pop toks)
       (let ((prefix-name (pop toks))
             (uri (pop toks)))
         ;; Validate prefix name: must be PN_PREFIX? ':' (e.g. "ex:" or ":")
         (unless (and (stringp prefix-name)
                      (> (length prefix-name) 0)
                      (char= #\: (char prefix-name (1- (length prefix-name))))
                      (not (position #\: prefix-name :end (1- (length prefix-name)))))
           (error "Invalid PREFIX declaration: ~A" prefix-name))
         ;; The namespace IRI is resolved against BASE (PREFIX : <> under BASE)
         (setf (gethash prefix-name prefixes)
               (if (and (stringp uri) (gethash "" prefixes))
                   (resolve-iri-reference uri (gethash "" prefixes))
                   uri))))))
  toks)

(defun sparql-parse-query (tokens prefixes)
  "Parse tokens into an Ariadne DSL expression. FROM / FROM NAMED become
(from iris) / (from-named iris) clauses at the end of the expression."
  (let ((toks (sparql-parse-prologue tokens prefixes)))
    ;; Parse query form
    (let ((form (pop toks)))
      (multiple-value-bind (rest from named) (sparql-extract-dataset-clauses toks prefixes)
        (setf toks rest)
        (let ((result
                (cond
                  ((string-equal form "SELECT")
                   (sparql-parse-select toks prefixes nil))
                  ((string-equal form "ASK")
                   (sparql-parse-ask toks prefixes))
                  ((string-equal form "CONSTRUCT")
                   (sparql-parse-construct toks prefixes))
                  ((string-equal form "DESCRIBE")
                   (sparql-parse-describe toks prefixes))
                  (t (error "Unknown SPARQL query form: ~A" form)))))
          (when from (setf result (append result (list (list 'from from)))))
          (when named (setf result (append result (list (list 'from-named named)))))
          result)))))

(defun sparql-parse-select (toks prefixes distinct-p)
  "Parse SELECT query."
  ;; DISTINCT, or REDUCED: duplicates *may* be removed (18.2.5.5); keeping
  ;; them all is allowed, so REDUCED is evaluated like a plain SELECT.
  (cond ((and toks (stringp (car toks)) (string-equal (car toks) "DISTINCT"))
         (pop toks)
         (setf distinct-p t))
        ((and toks (stringp (car toks)) (string-equal (car toks) "REDUCED"))
         (pop toks)))
  ;; Parse variable list (including expressions like (COUNT(?var) AS ?alias))
  (let ((vars nil)
        (projections nil))  ; list of (alias . expr) for computed columns
    (loop while (and toks
                     (not (and (stringp (car toks)) (string-equal (car toks) "WHERE")))
                     (not (and (stringp (car toks)) (string= (car toks) "{"))))
          do (if (and (stringp (car toks)) (string= (car toks) "("))
                 ;; Expression: (expr AS ?var) or (AGG ?var)
                 (let ((depth 1) (expr-toks nil))
                   (pop toks) ; consume (
                   ;; Collect tokens until matching )
                   (loop while (and toks (> depth 0)) do
                     (cond ((and (stringp (car toks)) (string= (car toks) "(")) (incf depth))
                           ((and (stringp (car toks)) (string= (car toks) ")")) (decf depth)))
                     (when (> depth 0) (push (pop toks) expr-toks))
                     (when (= depth 0) (pop toks))) ; consume final )
                   (setf expr-toks (nreverse expr-toks))
                   ;; Find AS — split into expr and alias
                   (let ((as-pos (position "AS" expr-toks :test #'string-equal :key (lambda (x) (if (stringp x) x "")))))
                     (if as-pos
                         (let ((expr-part (subseq expr-toks 0 as-pos))
                               (alias (nth (1+ as-pos) expr-toks)))
                           ;; (Expression AS Var), grammar [9]
                           (unless (and (variable-p alias) (= (length expr-toks) (+ as-pos 2)))
                             (error "SPARQL: expected (expression AS ?var) in SELECT, got AS ~A"
                                    (sparql-token-text (nthcdr (1+ as-pos) expr-toks))))
                           (push alias vars)
                           (push (cons alias expr-part) projections))
                         ;; No AS — old style (COUNT ?var)
                         (let ((fn (intern (string-upcase (princ-to-string (first expr-toks)))))
                               (var (second expr-toks)))
                           (push (list fn var) vars)))))
                 (push (pop toks) vars)))
    (setf vars (nreverse vars))
    (unless vars
      (error "SPARQL: SELECT needs * or at least one variable or (expression AS ?var)"))
    ;; Expect WHERE
    (when (and toks (string-equal (car toks) "WHERE"))
      (pop toks))
    ;; Expect { (the WHERE clause is required)
    (if (and toks (stringp (car toks)) (string= (car toks) "{"))
        (pop toks)
        (error "SPARQL: SELECT without a { WHERE } clause"))
    ;; Parse patterns and filters
    (multiple-value-bind (patterns filters toks-rest optionals unions binds)
        (sparql-parse-body toks prefixes)
      (declare (ignore optionals unions binds))
      (setf toks (sparql-expect toks-rest "}" "to close the WHERE clause"))
      ;; Parse trailing clauses
      (multiple-value-bind (clauses rest) (sparql-parse-solution-modifiers toks prefixes)
        (when rest
          (error "SPARQL: unexpected ~A after the end of the query" (sparql-token-text rest)))
        ;; Build DSL expression
        ;; All group graph pattern elements are in `patterns` in parse order
        ;; (triples, OPTIONAL, MINUS, UNION, GRAPH, BIND, VALUES, subquery, NOT-EXISTS, EXISTS)
        (let* ((expr (list (if distinct-p 'select-distinct 'select)
                          vars
                          (cons 'where patterns))))
          ;; Filters apply to the whole group (Section 18.2.2.6)
          (when filters
            (setf expr (append expr (list (cons 'filter filters)))))
          (dolist (p projections)
            (let* ((toks (cdr p))
                   (parsed (parse-projection-expr toks prefixes)))
              (setf expr (append expr (list (list 'project (car p) parsed))))))
          (dolist (c clauses)
            (setf expr (append expr (list c))))
          expr)))))

(defun parse-projection-expr (toks prefixes)
  "Parse expression tokens from SELECT (expr AS ?var) into evaluable form.
TOKS must be exactly one expression."
  (multiple-value-bind (expr rest) (parse-or-expr toks prefixes)
    (when rest
      (error "SPARQL: unexpected ~A in (expression AS ?var)" (sparql-token-text rest)))
    expr))

(defun sparql-call-start-p (toks)
  "Does TOKS start with a BuiltInCall or FunctionCall, name( ... ? The
keywords that start a solution modifier or VALUES are not names."
  (and (stringp (car toks)) (not (sparql-string-token-p (car toks)))
       (not (member (car toks) '("GROUP" "HAVING" "ORDER" "LIMIT" "OFFSET" "VALUES")
                    :test #'string-equal))
       (sparql-token-is (cadr toks) "(")))

(defun sparql-parse-values-block (toks prefixes)
  "Parse the DataBlock of VALUES (grammar [61]-[65]) at the start of TOKS:
?var { value* } or ( ?var* ) { ( value* )* }, a value being an IRI, a
literal or UNDEF. Returns (values variables rows remaining-tokens), with
NIL for UNDEF in a row."
  (let ((vars nil) (rows nil) (single t))
    (flet ((value ()
             (let ((tok (car toks)))
               (cond ((null toks)
                      (error "SPARQL: the query ends inside a VALUES block"))
                     ((sparql-token-is tok "UNDEF") (pop toks) nil)
                     ((or (variable-p tok) (blank-node-p tok)
                          (and (stringp tok)
                               (member tok '("(" ")" "{" "}" "[" "]" "," ";" ".") :test #'string=)))
                      (error "SPARQL: ~A can't be a VALUES value" (sparql-token-text toks)))
                     (t (sparql-resolve-term (pop toks) prefixes))))))
      (cond ((variable-p (car toks)) (push (pop toks) vars))
            ((sparql-token-is (car toks) "(")
             (pop toks)
             (setf single nil)
             (loop while (variable-p (car toks)) do (push (pop toks) vars))
             (setf toks (sparql-expect toks ")" "after the VALUES variables")))
            (t (error "SPARQL: VALUES needs a variable or a list of variables, got ~A"
                      (sparql-token-text toks))))
      (setf vars (nreverse vars))
      (setf toks (sparql-expect toks "{" "after the VALUES variables"))
      (loop until (sparql-token-is (car toks) "}") do
        (if single
            (push (list (value)) rows)
            (let ((row nil))
              (setf toks (sparql-expect toks "(" "for a row of VALUES"))
              (loop until (sparql-token-is (car toks) ")") do (push (value) row))
              (pop toks)
              (unless (= (length row) (length vars))
                (error "VALUES row length ~A does not match ~A variables" (length row) (length vars)))
              (push (nreverse row) rows))))
      (values vars (nreverse rows) (cdr toks)))))

(defun sparql-parse-solution-modifiers (toks prefixes)
  "Parse the SolutionModifier and the ValuesClause after the WHERE clause
of a query (grammar [7], [18]-[28]) at the start of TOKS: GROUP BY,
HAVING, ORDER BY, LIMIT and OFFSET (in either order) and VALUES, each at
most once and in this order. Parsing stops at the first token that
starts none of them. Returns (values clauses remaining-tokens), CLAUSES
in the reverse of their order in TOKS."
  (let ((clauses nil) (rank 0) (seen nil))
    (labels ((clause (name r)
               ;; NAME, of rank R in the order of the grammar, comes next
               (when (or (< r rank) (member name seen :test #'string=))
                 (error "SPARQL: ~A out of place (the order is GROUP BY, HAVING, ORDER BY, ~
                         LIMIT and OFFSET, VALUES, each at most once)" name))
               (push name seen)
               (setf rank r))
             (count-value (name)
               ;; LIMIT / OFFSET INTEGER (unsigned, grammar [146])
               (let ((tok (car toks)))
                 (pop toks)
                 (cond ((and (integerp tok) (>= tok 0)) tok)
                       ((and (rdf-literal-p tok) (integerp (rdf-literal-value tok))
                             (rdf-literal-lexical tok)
                             (digit-char-p (char (rdf-literal-lexical tok) 0)))
                        (rdf-literal-value tok))
                       (t (error "SPARQL: ~A needs an integer, got ~A" name
                                 (if tok (format nil "~S" tok) "the end of the query"))))))
             (expression-condition ()
               ;; BrackettedExpression, BuiltInCall or FunctionCall
               (multiple-value-bind (expr rest) (parse-primary-expr toks prefixes)
                 (setf toks rest)
                 expr)))
      (loop while toks do
        (let ((tok (car toks)))
          (cond
            ((sparql-token-is tok "LIMIT")
             (clause "LIMIT" 4)
             (pop toks)
             (push (list 'limit (count-value "LIMIT")) clauses))
            ((sparql-token-is tok "OFFSET")
             (clause "OFFSET" 4)
             (pop toks)
             (push (list 'offset (count-value "OFFSET")) clauses))
            ((sparql-token-is tok "ORDER")
             (clause "ORDER BY" 3)
             (setf toks (sparql-expect (cdr toks) "BY" "after ORDER"))
             ;; OrderCondition+ (grammar [23]-[24]): a variable, ASC(e) /
             ;; DESC(e), a bracketted expression or a function call.
             ;; Always a list of conditions.
             (let ((conditions nil))
               (loop (cond ((variable-p (car toks)) (push (pop toks) conditions))
                           ((or (sparql-token-is (car toks) "(") (sparql-call-start-p toks))
                            (push (expression-condition) conditions))
                           (t (return))))
               (unless conditions
                 (error "SPARQL: ORDER BY without a condition, got ~A" (sparql-token-text toks)))
               (push (list 'order-by (nreverse conditions)) clauses)))
            ((sparql-token-is tok "GROUP")
             (clause "GROUP BY" 1)
             (setf toks (sparql-expect (cdr toks) "BY" "after GROUP"))
             ;; GroupCondition+ (grammar [19]-[20]): ?var, (expr AS ?var),
             ;; (expr), a built-in call or a function call
             (let ((group-vars nil) (n 0))
               (loop
                 (cond
                   ((variable-p (car toks)) (push (pop toks) group-vars))
                   ((sparql-token-is (car toks) "(")
                    ;; (expr AS ?var) or (expr)
                    (let ((depth 1) (expr-toks nil))
                      (pop toks)
                      (loop while (and toks (> depth 0)) do
                        (cond ((sparql-token-is (car toks) "(") (incf depth))
                              ((sparql-token-is (car toks) ")") (decf depth)))
                        (when (> depth 0) (push (pop toks) expr-toks))
                        (when (= depth 0) (pop toks)))
                      (setf expr-toks (nreverse expr-toks))
                      (let ((as-pos (position "AS" expr-toks :test #'string-equal
                                              :key (lambda (x) (if (stringp x) x "")))))
                        (if as-pos
                            (let ((alias (nth (1+ as-pos) expr-toks))
                                  (e-toks (subseq expr-toks 0 as-pos)))
                              (unless (and (variable-p alias) (= (length expr-toks) (+ as-pos 2)))
                                (error "SPARQL: expected (expression AS ?var) in GROUP BY, got AS ~A"
                                       (sparql-token-text (nthcdr (1+ as-pos) expr-toks))))
                              (push alias group-vars)
                              (push (list 'group-by-expr alias
                                          (parse-projection-expr e-toks prefixes)) clauses))
                            ;; Expression without AS: not a simple variable GROUP BY
                            (push (list 'group-by-expr-only
                                        (parse-projection-expr expr-toks prefixes)) clauses)))))
                   ((sparql-call-start-p toks)
                    (push (list 'group-by-expr-only (expression-condition)) clauses))
                   (t (return)))
                 (incf n))
               (when (zerop n)
                 (error "SPARQL: GROUP BY without a condition, got ~A" (sparql-token-text toks)))
               (if (= 1 (length group-vars))
                   (push (list 'group-by (first group-vars)) clauses)
                   (push (list 'group-by-multi (nreverse group-vars)) clauses))))
            ((sparql-token-is tok "HAVING")
             (clause "HAVING" 2)
             (pop toks)
             ;; HavingCondition+ (grammar [21]-[22]): each a bracketted
             ;; expression, a built-in call or a function call
             (let ((exprs nil))
               (loop while (or (sparql-token-is (car toks) "(") (sparql-call-start-p toks))
                     do (let ((expr (expression-condition)))
                          (when expr (push expr exprs))))
               (unless exprs
                 (error "SPARQL: HAVING without a condition, got ~A" (sparql-token-text toks)))
               (push (list 'having (nreverse exprs)) clauses)))
            ((sparql-token-is tok "VALUES")
             (clause "VALUES" 5)
             (multiple-value-bind (vars rows rest) (sparql-parse-values-block (cdr toks) prefixes)
               (setf toks rest)
               (push (list 'values vars rows) clauses)))
            ((sparql-token-is tok "BINDINGS")
             (error "BINDINGS is not valid SPARQL 1.1 syntax; use VALUES"))
            (t (return))))))
    (values clauses toks)))

(defun sparql-parse-group-end (toks prefixes what)
  "After the { of the WHERE clause of an ASK, CONSTRUCT or DESCRIBE query
WHAT: parse the group, its closing } and the solution modifiers, and
signal a syntax error for any token after them. Returns (values patterns
filters binds clauses), CLAUSES as SPARQL-PARSE-SOLUTION-MODIFIERS gives
them."
  (multiple-value-bind (patterns filters toks-rest optionals unions binds)
      (sparql-parse-body toks prefixes)
    (declare (ignore optionals unions))
    (multiple-value-bind (clauses rest)
        (sparql-parse-solution-modifiers
         (sparql-expect toks-rest "}" (format nil "to close the WHERE clause of ~A" what))
         prefixes)
      (when rest
        (error "SPARQL: unexpected ~A after the end of the query" (sparql-token-text rest)))
      (values patterns filters binds clauses))))

(defun sparql-parse-ask (toks prefixes)
  "Parse ASK query. Solution modifiers and VALUES after the WHERE clause
(grammar [12]) are clauses of the expression, as for SELECT."
  (when (and toks (stringp (car toks)) (string-equal (car toks) "WHERE"))
    (pop toks))
  (setf toks (sparql-expect toks "{" "after ASK"))
  (multiple-value-bind (patterns filters binds clauses)
      (sparql-parse-group-end toks prefixes "ASK")
    (let ((expr (list 'ask (cons 'where patterns))))
      (when filters (nconc expr (list (cons 'filter filters))))
      (dolist (b binds) (nconc expr (list (cons 'bind b))))
      (dolist (c clauses) (nconc expr (list c)))
      expr)))

;;; ==========================================================================
;;; FILTER expression parser
;;; ==========================================================================

(defun parse-sparql-filter-expr (toks prefixes)
  "Parse the Constraint of a FILTER (grammar [69]): a bracketted
expression, a built-in call or a function call. Returns (values expr
remaining-toks)."
  (if (sparql-token-is (car toks) "(")
      (multiple-value-bind (expr rest) (parse-or-expr (cdr toks) prefixes)
        (values expr (sparql-expect rest ")" "to close the FILTER expression")))
      (parse-primary-expr toks prefixes)))

(defun parse-or-expr (toks prefixes)
  "Parse OR expression: expr || expr"
  (multiple-value-bind (left rest) (parse-and-expr toks prefixes)
    (loop while (and rest (stringp (car rest)) (string= (car rest) "||")) do
      (pop rest)
      (multiple-value-bind (right rest2) (parse-and-expr rest prefixes)
        (setf left (list 'or left right))
        (setf rest rest2)))
    (values left rest)))

(defun parse-and-expr (toks prefixes)
  "Parse AND expression: expr && expr"
  (multiple-value-bind (left rest) (parse-compare-expr toks prefixes)
    (loop while (and rest (stringp (car rest)) (string= (car rest) "&&")) do
      (pop rest)
      (multiple-value-bind (right rest2) (parse-compare-expr rest prefixes)
        (setf left (list 'and left right))
        (setf rest rest2)))
    (values left rest)))

(defun parse-compare-expr (toks prefixes)
  "Parse comparison: expr op expr, or expr IN/NOT IN (list)"
  (multiple-value-bind (left rest) (parse-additive-expr toks prefixes)
    (cond
      ;; expr IN (val, ...)
      ((and rest (stringp (car rest)) (string-equal (car rest) "IN"))
       (pop rest)
       (let ((vals (parse-in-list rest prefixes)))
         (setf left (list 'in left (car vals)))
         (setf rest (cdr vals))))
      ;; expr NOT IN (val, ...)
      ((and rest (stringp (car rest)) (string-equal (car rest) "NOT")
            (cdr rest) (stringp (cadr rest)) (string-equal (cadr rest) "IN"))
       (pop rest) (pop rest)
       (let ((vals (parse-in-list rest prefixes)))
         (setf left (list 'not (list 'in left (car vals))))
         (setf rest (cdr vals))))
      ;; Regular comparison
      ((and rest (symbolp (car rest))
            (member (car rest) '(= != < > <= >=) :test #'eq))
       (let ((op (pop rest)))
         (multiple-value-bind (right rest2) (parse-additive-expr rest prefixes)
           (setf left (list op left right))
           (setf rest rest2)))))
    (values left rest)))

(defun sparql-negative-number-token-p (tok)
  "Is TOK a number the tokenizer read with a leading minus sign? (An
integer -0 reads as 0 and can't be told apart; a literal token from
SPARQL-NUMBER-TOKEN keeps its sign in its lexical form.)"
  (or (and (realp tok)
           (or (minusp tok) (and (floatp tok) (minusp (float-sign tok)))))
      (and (rdf-literal-p tok) (realp (rdf-literal-value tok))
           (rdf-literal-lexical tok)
           (char= #\- (char (rdf-literal-lexical tok) 0)))))

(defun parse-additive-expr (toks prefixes)
  "Parse additive: expr (+|-) expr. A negative number right after an
operand is added to it (grammar [116]: ?x -1 is ?x + -1), because the
tokenizer reads -1 as one token."
  (multiple-value-bind (left rest) (parse-multiplicative-expr toks prefixes)
    (loop while (and rest
                     (or (and (symbolp (car rest)) (member (car rest) '(+ -) :test #'eq))
                         (and (stringp (car rest)) (member (car rest) '("+" "-") :test #'string=))
                         (sparql-negative-number-token-p (car rest)))) do
      (if (sparql-negative-number-token-p (car rest))
          (multiple-value-bind (right rest2) (parse-multiplicative-expr rest prefixes)
            (setf left (list '+ left right))
            (setf rest rest2))
          (let ((op (if (stringp (car rest)) (intern (pop rest) :cl) (pop rest))))
            (multiple-value-bind (right rest2) (parse-multiplicative-expr rest prefixes)
              (setf left (list op left right))
              (setf rest rest2)))))
    (values left rest)))

(defun parse-multiplicative-expr (toks prefixes)
  "Parse multiplicative: expr (*|/) expr"
  (multiple-value-bind (left rest) (parse-unary-expr toks prefixes)
    (loop while (and rest (stringp (car rest))
                     (member (car rest) '("*" "/") :test #'string=)) do
      (let ((op (intern (pop rest))))
        (multiple-value-bind (right rest2) (parse-unary-expr rest prefixes)
          (setf left (list op left right))
          (setf rest rest2))))
    (values left rest)))

(defun parse-in-list (toks prefixes)
  "Parse (val1, val2, ...), grammar [111] ExpressionList. Returns
(list-of-values . remaining-toks)."
  (setf toks (sparql-expect toks "(" "after IN"))
  (let ((vals nil))
    (unless (sparql-token-is (car toks) ")")
      (loop
        (multiple-value-bind (v rest) (parse-or-expr toks prefixes)
          (push v vals)
          (setf toks rest))
        (if (sparql-token-is (car toks) ",")
            (pop toks)
            (return))))
    (setf toks (sparql-expect toks ")" "to close the IN list"))
    (cons (nreverse vals) toks)))

(defun sparql-parse-exists-group (toks prefixes what)
  "Parse the { group } of EXISTS / NOT EXISTS at the start of TOKS, WHAT
naming it in error messages. Returns (values elements remaining-toks),
the FILTERs of the group as (filter expr) elements after its patterns."
  (setf toks (sparql-expect toks "{" (format nil "after ~A" what)))
  (multiple-value-bind (pats filts rest) (sparql-parse-body toks prefixes)
    (values (if filts (append pats (mapcar (lambda (f) (list 'filter f)) filts)) pats)
            (sparql-expect rest "}" (format nil "to close the group of ~A" what)))))

(defun parse-unary-expr (toks prefixes)
  "Parse unary: !expr, NOT EXISTS { }, EXISTS { }, or primary"
  (cond
    ;; NOT EXISTS { ... }
    ((and toks (stringp (car toks)) (string-equal (car toks) "NOT")
          (cdr toks) (stringp (cadr toks)) (string-equal (cadr toks) "EXISTS"))
     (multiple-value-bind (elts rest) (sparql-parse-exists-group (cddr toks) prefixes "NOT EXISTS")
       (values (cons 'not-exists elts) rest)))
    ;; EXISTS { ... }
    ((and toks (stringp (car toks)) (string-equal (car toks) "EXISTS"))
     (multiple-value-bind (elts rest) (sparql-parse-exists-group (cdr toks) prefixes "EXISTS")
       (values (cons 'exists elts) rest)))
    ;; ! (NOT) — also handles ! EXISTS { ... }
    ((and toks (symbolp (car toks)) (string= (symbol-name (car toks)) "!"))
     (pop toks)
     (if (and toks (stringp (car toks)) (string-equal (car toks) "EXISTS"))
         ;; ! EXISTS { ... } → NOT EXISTS
         (multiple-value-bind (elts rest) (sparql-parse-exists-group (cdr toks) prefixes "! EXISTS")
           (values (cons 'not-exists elts) rest))
         (multiple-value-bind (expr rest) (parse-primary-expr toks prefixes)
           (values (list 'not expr) rest))))
    ;; Unary - and + (grammar [119])
    ((and toks (stringp (car toks)) (member (car toks) '("-" "+") :test #'string=)
          (cdr toks))
     (let ((op (if (string= (pop toks) "-") '- '+)))
       (multiple-value-bind (expr rest) (parse-primary-expr toks prefixes)
         (when (eq rest toks)
           (error "SPARQL: expression expected after unary ~A" op))
         (values (list op expr) rest))))
    (t (parse-primary-expr toks prefixes))))

(defun parse-primary-expr (toks prefixes)
  "Parse primary: (expr), function(args), variable, literal, URI, true, false"
  (cond
    ((null toks) (error "SPARQL: the query ends where an expression is expected"))
    ;; Punctuation can't start an expression
    ((and (stringp (car toks))
          (member (car toks) '(")" "{" "}" "[" "]" "," ";" ".") :test #'string=))
     (error "SPARQL: expected an expression, got ~S" (car toks)))
    ;; Blank nodes are not allowed in expressions (grammar [119]-[121])
    ((or (blank-node-p (car toks)) (equal (car toks) "[]"))
     (error "SPARQL: blank node ~A in an expression" (car toks)))
    ;; Parenthesized expression
    ((and (stringp (car toks)) (string= (car toks) "("))
     (pop toks)
     (multiple-value-bind (expr rest) (parse-or-expr toks prefixes)
       (values expr (sparql-expect rest ")" "to close the bracketted expression"))))
    ;; Asterisk (for COUNT(*))
    ((and (stringp (car toks)) (string= (car toks) "*"))
     (pop toks) (values '* toks))
    ;; Boolean constants
    ((and (stringp (car toks)) (string-equal (car toks) "true"))
     (pop toks) (values t toks))
    ((and (stringp (car toks)) (string-equal (car toks) "false"))
     (pop toks) (values *sparql-false* toks))
    ;; Function call: name(args)
    ((and (stringp (car toks))
          (cdr toks)
          (stringp (cadr toks))
          (string= (cadr toks) "(")
          (or (alpha-char-p (char (car toks) 0))
              (char= #\: (char (car toks) 0))))
     (let ((fname (let* ((raw (pop toks))
                         (colon (position #\: raw))
                         (ns (cond ((and colon (not (search "://" raw)))
                                    (gethash (subseq raw 0 (1+ colon)) prefixes))
                                   ((search "://" raw) raw))))
                    ;; xsd:integer(...) etc. under any prefix, or as a full IRI
                    (if (and ns (search "http://www.w3.org/2001/XMLSchema#" ns)
                             (not (and colon (string-equal (subseq raw 0 (1+ colon)) "xsd:"))))
                        (concatenate 'string "XSD:"
                                     (string-upcase (subseq raw (if (search "://" raw)
                                                                    (1+ (position #\# raw))
                                                                    (1+ colon)))))
                        (string-upcase raw)))))
       (pop toks) ; consume (
       ;; Handle DISTINCT in aggregates: COUNT(DISTINCT ?x)
       (let ((distinct-agg nil))
         (when (and toks (stringp (car toks)) (string-equal (car toks) "DISTINCT"))
           (pop toks)
           (setf distinct-agg t))
         (let ((args nil))
           ;; ArgList (grammar [71]): expressions separated by commas
           (unless (or (sparql-token-is (car toks) ")") (sparql-token-is (car toks) ";"))
             (loop
               (multiple-value-bind (arg rest) (parse-or-expr toks prefixes)
                 (push arg args)
                 (setf toks rest))
               (if (sparql-token-is (car toks) ",")
                   (pop toks)
                   (return))))
           ;; Handle SEPARATOR in GROUP_CONCAT: ; SEPARATOR = String
           (let ((separator nil))
             (when (sparql-token-is (car toks) ";")
               (setf toks (sparql-expect (cdr toks) "SEPARATOR" (format nil "after ; in ~A" fname)))
               (unless (and toks (symbolp (car toks)) (string= (symbol-name (car toks)) "="))
                 (error "SPARQL: expected = after SEPARATOR, got ~A" (sparql-token-text toks)))
               (pop toks)
               (unless (sparql-string-token-p (car toks))
                 (error "SPARQL: SEPARATOR needs a string, got ~A" (sparql-token-text toks)))
               (setf separator (sparql-resolve-term (pop toks) prefixes)))
             (setf toks (sparql-expect toks ")" (format nil "to close the arguments of ~A" fname)))
             (let ((result (cons (intern fname) (nreverse args))))
               ;; IRI(str) / URI(str) resolve against the query's BASE
               (when (and (member fname '("IRI" "URI") :test #'string=)
                          (= 1 (length (cdr result)))
                          (gethash "" prefixes))
                 (setf result (append result (list (gethash "" prefixes)))))
               ;; Validate aggregate arity: built-in aggregates take exactly 1 arg
               (when (member fname '("SUM" "AVG" "MIN" "MAX" "COUNT" "SAMPLE" "GROUP_CONCAT")
                             :test #'string=)
                 (let ((nargs (length (cdr result))))
                   (when (> nargs 1)
                     (error "Aggregate ~A takes 1 argument, got ~A" fname nargs))))
               (when distinct-agg
                 (setf result (list (intern (concatenate 'string fname "-DISTINCT"))
                                    (second result))))
               (when separator
                 (setf result (append result (list separator))))
               (values result toks)))))))
    ;; Regular term (variable, URI, literal, number)
    (t (values (sparql-resolve-term (pop toks) prefixes) toks))))

(defun sparql-parse-body (toks prefixes)
  "Parse the body of a WHERE clause. Returns (values patterns filters remaining-toks optionals unions)."
  (let ((patterns nil)
        (filters nil)
        (optionals nil)
        (unions nil)
        (binds nil)
        (prev-head nil)
        (after-not-triples nil))
    (loop while (and toks (not (and (stringp (car toks)) (string= (car toks) "}")))) do
      ;; Was the previous element a GraphPatternNotTriples? Then a '.' may
      ;; follow it (grammar [54]: ( GraphPatternNotTriples '.'? TriplesBlock? )*).
      (setf after-not-triples (and (stringp prev-head)
                                   (member prev-head '("OPTIONAL" "MINUS" "GRAPH" "SERVICE" "{"
                                                       "VALUES" "FILTER" "BIND")
                                           :test #'string-equal))
            prev-head (car toks))
      (cond
        ((and after-not-triples (stringp (car toks)) (string= (car toks) "."))
         (pop toks))
        ;; FILTER
        ((string-equal (car toks) "FILTER")
         (pop toks)
         ;; Constraint (grammar [69]): BrackettedExpression, BuiltInCall or
         ;; FunctionCall; FILTER ?x is not allowed
         (unless (and toks (stringp (car toks))
                      (or (string= (car toks) "(")
                          (member (car toks) '("EXISTS" "NOT") :test #'string-equal)
                          (and (cdr toks) (stringp (cadr toks)) (string= (cadr toks) "("))))
           (error "SPARQL: FILTER needs a bracketted expression or a function call, got ~S" (car toks)))
         (cond
           ;; FILTER NOT EXISTS { ... }
           ((and (string-equal (car toks) "NOT")
                 (cdr toks) (stringp (cadr toks)) (string-equal (cadr toks) "EXISTS"))
            (multiple-value-bind (elts rest)
                (sparql-parse-exists-group (cddr toks) prefixes "FILTER NOT EXISTS")
              (setf toks rest)
              (push (cons 'not-exists elts) patterns)))
           ;; FILTER EXISTS { ... }
           ((string-equal (car toks) "EXISTS")
            (multiple-value-bind (elts rest)
                (sparql-parse-exists-group (cdr toks) prefixes "FILTER EXISTS")
              (setf toks rest)
              (push (cons 'exists elts) patterns)))
           ;; Regular FILTER expression
           (t
            (multiple-value-bind (expr rest) (parse-sparql-filter-expr toks prefixes)
              (setf toks rest)
              (when expr (push expr filters)))))
         (when (and toks (stringp (car toks)) (string= (car toks) "."))
           (pop toks)))
        ;; BIND (expr AS ?var), grammar [60]
        ((string-equal (car toks) "BIND")
         (setf toks (sparql-expect (cdr toks) "(" "after BIND"))
         (multiple-value-bind (expr rest) (parse-or-expr toks prefixes)
           (setf toks (sparql-expect rest "AS" "in BIND (expression AS ?var)"))
           (unless (variable-p (car toks))
             (error "SPARQL: BIND needs a variable after AS, got ~A" (sparql-token-text toks)))
           (let ((var (pop toks)))
             (push (list 'bind var expr) binds)
             (push (list 'inline-bind var expr) patterns))
           (setf toks (sparql-expect toks ")" "to close BIND"))
           (when (and toks (stringp (car toks)) (string= (car toks) "."))
             (pop toks))))
        ;; VALUES inside WHERE clause (InlineData, grammar [61])
        ((string-equal (car toks) "VALUES")
         (multiple-value-bind (val-vars val-data rest)
             (sparql-parse-values-block (cdr toks) prefixes)
           (setf toks rest)
           (push (list 'values val-vars val-data) patterns)))
        ;; SERVICE SILENT? <url> { ... }
        ((string-equal (car toks) "SERVICE")
         (pop toks)
         (when (sparql-token-is (car toks) "SILENT")
           (pop toks))
         (let ((url (sparql-resolve-term (pop toks) prefixes)))
           (setf toks (sparql-expect toks "{" "after SERVICE and its IRI"))
           (multiple-value-bind (svc-patterns svc-filters svc-rest)
               (sparql-parse-body toks prefixes)
             (setf toks (sparql-expect svc-rest "}" "to close the SERVICE group"))
             (let ((elts (if svc-filters (append svc-patterns (mapcar (lambda (f) (list 'filter f)) svc-filters)) svc-patterns)))
               (push (list 'service url elts) patterns)))))
        ;; GRAPH <uri> { ... }
        ((string-equal (car toks) "GRAPH")
         (pop toks)
         (let ((graph-uri (sparql-resolve-term (pop toks) prefixes)))
           (sparql-expect-open-brace toks "GRAPH")
           (multiple-value-bind (elts rest) (sparql-parse-group-graph-pattern toks prefixes "GRAPH")
             (setf toks rest)
             (push (list 'graph graph-uri elts) patterns))))
        ;; OPTIONAL { ... }
        ((string-equal (car toks) "OPTIONAL")
         (pop toks)
         (sparql-expect-open-brace toks "OPTIONAL")
         (multiple-value-bind (elts rest) (sparql-parse-group-graph-pattern toks prefixes "OPTIONAL")
           (setf toks rest)
           (push (cons 'optional elts) patterns)))
        ;; MINUS { ... }
        ((string-equal (car toks) "MINUS")
         (pop toks)
         (sparql-expect-open-brace toks "MINUS")
         (pop toks)
         (multiple-value-bind (m-pats m-filts m-rest m-opts)
             (sparql-parse-body toks prefixes)
           (setf toks (sparql-expect m-rest "}" "to close the MINUS group"))
           (let ((clause (cons 'minus m-pats)))
             (when m-filts (nconc clause (list (cons 'filter m-filts))))
             (when m-opts (nconc clause m-opts))
             (push clause patterns))))
        ;; GroupOrUnionGraphPattern: { ... } ( UNION { ... } )*
        ((string= (car toks) "{")
         (multiple-value-bind (first-branch rest) (sparql-parse-group-graph-pattern toks prefixes "a group")
           (setf toks rest)
           ;; Check for UNION chain
           (if (sparql-token-is (car toks) "UNION")
               (let ((branches (list (cons 'where first-branch))))
                 (loop while (sparql-token-is (car toks) "UNION") do
                   (pop toks)
                   (sparql-expect-open-brace toks "UNION")
                   (multiple-value-bind (branch rest) (sparql-parse-group-graph-pattern toks prefixes "UNION")
                     (setf toks rest)
                     (push (cons 'where branch) branches)))
                 ;; Build one flat N-ary UNION: (union b1 b2 b3 ...). Each
                 ;; branch bN is itself a (WHERE . elements) list; nesting
                 ;; two of them inside another UNION clause here (instead of
                 ;; listing all branches under one UNION tag) would hand
                 ;; translate-group a UNION clause where it expects a
                 ;; WHERE-wrapped element list, which it silently treats as
                 ;; an empty pattern.
                 (push (cons 'union (nreverse branches)) patterns))
               ;; Not UNION — just nested group
               (push (cons 'group first-branch) patterns))))
        ;; Bare SubSelect: SELECT ... appearing directly in group (must be first)
        ((and (stringp (car toks)) (string-equal (car toks) "SELECT")
              (null patterns) (null filters))
         (let ((sub-toks nil) (depth 0))
           ;; Collect all tokens for the subquery (until we hit } at depth 0)
           (loop while toks do
             (let ((tok (car toks)))
               (when (and (stringp tok) (string= tok "}") (= depth 0))
                 (return))
               (pop toks)
               (when (stringp tok)
                 (cond ((string= tok "{") (incf depth))
                       ((string= tok "}") (decf depth))))
               (push tok sub-toks)))
           (let ((st (nreverse sub-toks)))
             (when (and st (stringp (car st)) (string-equal (car st) "SELECT"))
               (pop st))
             (push (list 'subquery (sparql-parse-select st prefixes nil)) patterns))))
        ;; Triple pattern: s p o .  (with property path detection)
        (t
         (multiple-value-bind (triples rest) (sparql-parse-triples-same-subject toks prefixes)
           (setf toks rest)
           (dolist (tr triples) (push tr patterns)))
         ;; TriplesBlock (grammar [55]): triples are separated by '.'
         (unless (or (null toks)
                     (and (stringp (car toks))
                          (or (member (car toks) '("." "}" "{") :test #'string=)
                              (and (not (position #\: (car toks)))
                                   (member (car toks) +sparql-group-keywords+ :test #'string-equal)))))
           (error "SPARQL: expected '.' after a triple pattern, got ~S" (car toks)))
         (when (and toks (stringp (car toks)) (string= (car toks) "."))
           (pop toks)))))
    (values (nreverse patterns) (nreverse filters) toks (nreverse optionals) (nreverse unions) (nreverse binds))))

(defun sparql-parse-group-graph-pattern (toks prefixes what)
  "Parse a GroupGraphPattern (grammar [53]) at the start of TOKS, which
starts with {: a subquery { SELECT ... } or a group, up to and with its
closing }. WHAT names it in error messages. Returns (values elements
remaining-toks): a list (subquery expr) for a subquery, else the
patterns of the group with its FILTERs as (filter expr) elements after
them."
  (setf toks (sparql-expect toks "{" (format nil "to open ~A" what)))
  (if (sparql-token-is (car toks) "SELECT")
      (let ((sub-toks nil) (depth 1))
        (loop while (> depth 0) do
          (when (null toks)
            (error "SPARQL: the query ends inside a subquery"))
          (let ((tok (pop toks)))
            (when (stringp tok)
              (cond ((string= tok "{") (incf depth))
                    ((string= tok "}") (decf depth))))
            (when (> depth 0) (push tok sub-toks))))
        (values (list (list 'subquery (sparql-parse-select (cdr (nreverse sub-toks)) prefixes nil)))
                toks))
      (multiple-value-bind (pats filts rest) (sparql-parse-body toks prefixes)
        (values (if filts (append pats (mapcar (lambda (f) (list 'filter f)) filts)) pats)
                (sparql-expect rest "}" (format nil "to close ~A" what))))))

(defun sparql-expect-open-brace (toks keyword)
  "Signal a syntax error unless TOKS starts with {."
  (unless (and toks (stringp (car toks)) (string= (car toks) "{"))
    (error "SPARQL: ~A needs a { group }, got ~S" keyword (car toks))))

(defparameter +sparql-group-keywords+
  '("FILTER" "OPTIONAL" "MINUS" "GRAPH" "SERVICE" "BIND" "VALUES" "UNION")
  "Keywords that start a group element other than a triple.")

(defun sparql-parse-triples-same-subject (toks prefixes)
  "Parse TriplesSameSubjectPath (grammar [75], [77]-[81], [98]-[104]): a
subject (a term, [ ... ] or ( ... ), nested to any depth) with its
property list, or a [ ... ] / ( ... ) alone. Blank nodes become ?_ANON
variables and collection cells ?_COLL variables. Returns (values triples
remaining-tokens)."
  (let ((triples nil)
        (rdf-first "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")
        (rdf-rest "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest")
        (rdf-nil "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil"))
    (labels ((punct-p (tok &rest strs)
               (and (stringp tok) (member tok strs :test #'string=)))
             (keyword-p (tok)
               (and (stringp tok) (not (position #\: tok))
                    (member tok +sparql-group-keywords+ :test #'string-equal)))
             (end-p ()
               (or (null toks) (punct-p (car toks) "." "}" "{") (keyword-p (car toks))))
             (expect (str)
               (if (punct-p (car toks) str)
                   (pop toks)
                   (error "SPARQL: expected ~A in a triple pattern, got ~S" str (car toks))))
             (new-node (kind)
               (intern (format nil "?_~A~A" kind (incf *sparql-anon-counter*)) :ariadne))
             (graph-node ()
               (let ((tok (car toks)))
                 (cond ((punct-p tok "[")
                        (pop toks)
                        (let ((b (new-node "ANON")))
                          (unless (punct-p (car toks) "]") (property-list b "]"))
                          (expect "]")
                          b))
                       ((punct-p tok "(")
                        (pop toks)
                        (collection))
                       ((or (null toks) (punct-p tok "." "}" "{" ";" "," ")" "]") (keyword-p tok))
                        (error "Malformed triple pattern"))
                       (t (sparql-resolve-pattern-term (pop toks) prefixes)))))
             (collection ()
               (let ((items nil))
                 (loop until (or (null toks) (punct-p (car toks) ")"))
                       do (push (graph-node) items))
                 (expect ")")
                 (if (null items)
                     rdf-nil
                     (let ((nodes (loop repeat (length items) collect (new-node "COLL"))))
                       (loop for (n . more) on nodes
                             for item in (nreverse items)
                             do (push (list n rdf-first item) triples)
                                (push (list n rdf-rest (or (first more) rdf-nil)) triples))
                       (first nodes)))))
             (verb ()
               (when (or (null toks) (punct-p (car toks) "." "}" "{" ";" "," ")" "]" "["))
                 (error "Malformed triple pattern"))
               (let ((r (parse-sparql-path toks prefixes)))
                 (setf toks (cdr r))
                 (when (or (blank-node-p (car r)) (sparql-string-token-p (car r)) (realp (car r))
                           (rdf-literal-p (car r)))
                   (error "SPARQL: ~S can't be a predicate" (car r)))
                 (car r)))
             (property-list (subject closer)
               ;; Verb ObjectList ( ';' ( Verb ObjectList )? )*
               (loop
                 (let ((p (verb)))
                   (loop (push (list subject p (graph-node)) triples)
                         (if (punct-p (car toks) ",") (pop toks) (return))))
                 (unless (punct-p (car toks) ";") (return))
                 (loop while (punct-p (car toks) ";") do (pop toks))
                 (when (or (end-p) (punct-p (car toks) closer)) (return)))))
      ;; [ ... ] and ( ... ) with content may stand alone; [] and () are
      ;; plain terms and need a property list
      (let* ((node-subject-p (and (punct-p (car toks) "[" "(")
                                  (not (punct-p (cadr toks) "]" ")"))))
             (subject (graph-node)))
        (unless (and node-subject-p (end-p))
          (property-list subject nil)))
      (values (nreverse triples) toks))))

(defun parse-sparql-path (toks prefixes)
  "Parse a SPARQL property path expression. Returns (path . remaining-toks)."
  ;; path-alt := path-seq ( '|' path-seq )*
  (let ((left (parse-sparql-path-seq toks prefixes)))
    (loop while (and (cdr left) (stringp (cadr left)) (string= (cadr left) "|")) do
      (pop (cdr left))  ; consume |
      (let ((right (parse-sparql-path-seq (cdr left) prefixes)))
        (setf left (cons (list 'alt (car left) (car right)) (cdr right)))))
    left))

(defun parse-sparql-path-seq (toks prefixes)
  "Parse path-seq := path-elt ( '/' path-elt )*. Returns (path . remaining-toks)."
  (let ((left (parse-sparql-path-elt toks prefixes)))
    (loop while (and (cdr left) (stringp (cadr left)) (string= (cadr left) "/")) do
      (pop (cdr left))  ; consume /
      (let ((right (parse-sparql-path-elt (cdr left) prefixes)))
        (setf left (cons (list 'seq (car left) (car right)) (cdr right)))))
    left))

(defun parse-sparql-path-elt (toks prefixes)
  "Parse path-elt := '^'? primary ('*'|'+'|'?')?. Returns (path . remaining-toks)."
  (let ((inverse-p (when (and toks (stringp (car toks)) (string= (car toks) "^"))
                     (pop toks) t))
        (negated-p (when (and toks (symbolp (car toks)) (string= (symbol-name (car toks)) "!"))
                     (pop toks) t)))
    ;; Negated property set: !pred, !^pred, !(pred|^pred|...)
    (when negated-p
      (let ((excluded nil))
        (if (and toks (stringp (car toks)) (string= (car toks) "("))
            ;; Parenthesized list: !(p1|^p2|...)
            (progn
              (pop toks)
              (loop until (or (null toks) (and (stringp (car toks)) (string= (car toks) ")"))) do
                (let ((inv (when (and toks (stringp (car toks)) (string= (car toks) "^"))
                             (pop toks) t)))
                  (let* ((raw (pop toks))
                         (r (sparql-resolve-term raw prefixes))
                         (pred (if (equal r "a") "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" r)))
                    (push (if inv (list 'inv pred) pred) excluded)))
                (when (and toks (stringp (car toks)) (string= (car toks) "|"))
                  (pop toks)))
              (when (and toks (stringp (car toks)) (string= (car toks) ")"))
                (pop toks)))
            ;; Single: !pred or !^pred
            (let ((inv (when (and toks (stringp (car toks)) (string= (car toks) "^"))
                         (pop toks) t)))
              (let* ((raw (pop toks))
                     (r (sparql-resolve-term raw prefixes))
                     (pred (if (equal r "a") "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" r)))
                (push (if inv (list 'inv pred) pred) excluded))))
        (return-from parse-sparql-path-elt (cons (list 'neg (nreverse excluded)) toks))))
    ;; Primary: URI, 'a', or '(' path ')'
    (let* ((primary
             (cond
               ((and toks (stringp (car toks)) (string= (car toks) "("))
                (pop toks)
                (let ((inner (parse-sparql-path toks prefixes)))
                  (setf toks (cdr inner))
                  (when (and toks (stringp (car toks)) (string= (car toks) ")"))
                    (pop toks))
                  (car inner)))
               (t (let ((raw (pop toks)))
                    (let ((r (sparql-resolve-term raw prefixes)))
                      (if (equal r "a") "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" r))))))
           ;; Modifier: * + ?
           (modifier (when (and toks (stringp (car toks))
                                (member (car toks) '("+" "*" "?") :test #'string=))
                       (pop toks)))
           (path primary))
      (when inverse-p (setf path (list 'inv path)))
      (when modifier
        (setf path (cond ((string= modifier "+") (list '+ path))
                         ((string= modifier "*") (list '* path))
                         ((string= modifier "?") (list 'zeroOrOne path)))))
      (cons path toks))))

(defun sparql-resolve-pattern-term (term prefixes)
  "SPARQL-RESOLVE-TERM for a term in a triple pattern: a number becomes an
xsd:integer or xsd:decimal literal, as in the data."
  (let ((v (sparql-resolve-term term prefixes)))
    (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v)))

(defun sparql-resolve-term (term prefixes)
  "Resolve a SPARQL term: expand prefixed names, keep variables as symbols."
  (cond
    ((null term) nil)
    ((symbolp term) term)  ; ?variable
    ((numberp term) term)
    ((rdf-literal-p term) term)
    ((stringp term)
     (cond
       ;; Empty blank node []
       ((string= term "[]")
        (intern (format nil "?_ANON~A" (incf *sparql-anon-counter*))))
       ;; Quoted string literal ("...", '...', """...""", '''...''')
       ((sparql-string-token-p term)
        (resolve-sparql-token term prefixes))
       ;; BooleanLiteral (case-sensitive keywords)
       ((string= term "true") t)
       ((string= term "false") *sparql-false*)
       ;; Prefixed name (contains : but not ://)
       ((and (position #\: term) (not (search "://" term)))
        (let* ((colon (position #\: term))
               (prefix (concatenate 'string (subseq term 0 (1+ colon))))
               (local (subseq term (1+ colon)))
               (base (gethash prefix prefixes)))
          (if base (concatenate 'string base local) term)))
       ;; Anything else is an IRI reference from <...> (the tokenizer
       ;; strips the brackets): resolve it against BASE if one is declared.
       ;; "a" is the rdf:type keyword, mapped by the callers.
       ((and (gethash "" prefixes) (not (string= term "a")))
        (resolve-iri-reference term (gethash "" prefixes)))
       (t term)))
    (t term)))


(defun sparql-parse-construct (toks prefixes)
  "Parse CONSTRUCT { template } WHERE { patterns } or CONSTRUCT WHERE { patterns }."
  ;; Check for CONSTRUCT WHERE shorthand (with optional FROM)
  (if (and toks (stringp (car toks)) (string-equal (car toks) "WHERE"))
      (progn
        ;; CONSTRUCT WHERE shorthand — no FROM, no FILTER, no GRAPH
        (pop toks)
        (setf toks (sparql-expect toks "{" "after CONSTRUCT WHERE"))
        (multiple-value-bind (patterns filters binds clauses)
            (sparql-parse-group-end toks prefixes "CONSTRUCT WHERE")
          (declare (ignore binds))
          (when filters
            (error "FILTER not allowed in CONSTRUCT WHERE shorthand"))
          (dolist (p patterns)
            (when (and (consp p) (symbolp (car p))
                       (string-equal (symbol-name (car p)) "GRAPH"))
              (error "GRAPH not allowed in CONSTRUCT WHERE shorthand")))
          (append (list 'construct patterns (cons 'where patterns)) clauses)))
      (if (and toks (stringp (car toks)) (string-equal (car toks) "FROM"))
          (progn
            ;; CONSTRUCT FROM ... WHERE — collect FROM clauses, template = WHERE patterns
            (let ((from-default nil) (from-named nil))
              (loop while (and toks (stringp (car toks)) (string-equal (car toks) "FROM")) do
                (pop toks)
                (if (and toks (stringp (car toks)) (string-equal (car toks) "NAMED"))
                    (progn (pop toks) (push (sparql-resolve-term (pop toks) prefixes) from-named))
                    (push (sparql-resolve-term (pop toks) prefixes) from-default)))
              (when (and toks (stringp (car toks)) (string-equal (car toks) "WHERE"))
                (pop toks))
              (setf toks (sparql-expect toks "{" "for the WHERE clause of CONSTRUCT"))
              (multiple-value-bind (patterns filters binds clauses)
                  (sparql-parse-group-end toks prefixes "CONSTRUCT")
                (declare (ignore binds))
                (let ((result (append (list 'construct patterns
                                            (cons 'where (if filters
                                                             (append patterns (mapcar (lambda (f) (list 'filter f)) filters))
                                                             patterns)))
                                      clauses)))
                  (when from-default (setf result (append result (list (list 'from (nreverse from-default))))))
                  (when from-named (setf result (append result (list (list 'from-named (nreverse from-named))))))
                  result))))
      ;; Normal CONSTRUCT { template } WHERE { patterns }
      (progn
        (if (and toks (stringp (car toks)) (string= (car toks) "{"))
            (pop toks)
            (error "SPARQL: CONSTRUCT without a template"))
        (let ((template nil)
              (construct-anon 0))
          (loop while (and toks (not (and (stringp (car toks)) (string= (car toks) "}")))) do
            (let ((s-tok (car toks)))
              (if (and (stringp s-tok) (string= s-tok "("))
                  ;; RDF collection in subject position
                  (progn
                    (pop toks)
                    (let ((items nil))
                      (loop while (and toks (not (and (stringp (car toks)) (string= (car toks) ")")))) do
                        (push (sparql-resolve-pattern-term (pop toks) prefixes) items))
                      (when toks (pop toks)) ; consume )
                      (setf items (nreverse items))
                      ;; Build list structure
                      (let ((head nil) (prev nil))
                        (dolist (item items)
                          (let ((node (intern (format nil "?_COLL~A" (incf construct-anon)))))
                            (unless head (setf head node))
                            (when prev
                              (push (list prev "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest" node) template))
                            (push (list node "http://www.w3.org/1999/02/22-rdf-syntax-ns#first" item) template)
                            (setf prev node)))
                        (when prev
                          (push (list prev "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest"
                                      "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil") template))
                        ;; Read predicate and object
                        (let ((p (sparql-resolve-term (pop toks) prefixes))
                              (o (sparql-resolve-term (pop toks) prefixes)))
                          (push (list head p o) template)))))
                  ;; Regular triple, with ; (same subject) and , (same
                  ;; subject and predicate), a for rdf:type, and [ ... ]
                  ;; blank nodes as subject or object
                  (labels ((pred (tok)
                             (if (equal tok "a")
                                 "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
                                 (sparql-resolve-term tok prefixes)))
                           (term ()
                             (if (and toks (stringp (car toks)) (string= (car toks) "["))
                                 (progn (pop toks) (bnode-list))
                                 (sparql-resolve-pattern-term (pop toks) prefixes)))
                           (bnode-list ()
                             ;; After "[": predicate-object list up to "]"
                             (let ((b (intern (format nil "?_ANON~A" (incf *sparql-anon-counter*)) :ariadne)))
                               (loop until (or (null toks) (and (stringp (car toks)) (string= (car toks) "]")))
                                     do (let ((bp (pred (pop toks))))
                                          (loop (push (list b bp (term)) template)
                                                (if (and toks (stringp (car toks)) (string= (car toks) ","))
                                                    (pop toks)
                                                    (return))))
                                        (when (and toks (stringp (car toks)) (string= (car toks) ";"))
                                          (pop toks)))
                               (when toks (pop toks)) ; ]
                               b)))
                    (let* ((s (term))
                           (p (if (and toks (stringp (car toks))
                                       (member (car toks) '("." "}") :test #'string=))
                                  nil ; [ ... ] alone as a triple
                                  (pred (pop toks)))))
                      (loop
                        (unless p (return))
                        (push (list s p (term)) template)
                        (cond ((and toks (stringp (car toks)) (string= (car toks) ","))
                               (pop toks))
                              ((and toks (stringp (car toks)) (string= (car toks) ";")
                                    (cdr toks)
                                    (not (member (cadr toks) '("." "}" ";") :test #'equal)))
                               (pop toks)
                               (setf p (pred (pop toks))))
                              ((and toks (stringp (car toks)) (string= (car toks) ";"))
                               (pop toks))
                              (t (return))))))))
            (when (and toks (stringp (car toks)) (string= (car toks) "."))
              (pop toks)))
          (setf toks (sparql-expect toks "}" "to close the CONSTRUCT template"))
          (when (sparql-token-is (car toks) "WHERE")
            (pop toks))
          (setf toks (sparql-expect toks "{" "for the WHERE clause of CONSTRUCT"))
          (multiple-value-bind (patterns filters binds clauses)
              (sparql-parse-group-end toks prefixes "CONSTRUCT")
            (declare (ignore binds))
            ;; Filters apply to the whole group, as in SELECT
            (append (list 'construct (nreverse template)
                          (cons 'where (if filters
                                           (append patterns (mapcar (lambda (f) (list 'filter f)) filters))
                                           patterns)))
                    clauses)))))))

(defun sparql-parse-describe (toks prefixes)
  "Parse DESCRIBE (grammar [11]): ( VarOrIri+ | * ) WhereClause?
SolutionModifier. The expression is (describe resource) for the first
resource; the WHERE clause and the solution modifiers are parsed, so
their syntax errors are signalled, but not evaluated."
  (let ((resources nil))
    (loop while (and toks
                     (or (variable-p (car toks))
                         (and (stringp (car toks))
                              (not (sparql-string-token-p (car toks)))
                              (not (member (car toks) '("WHERE" "{" "}" "(" ")" "[" "]" "." ";" ","
                                                        "GROUP" "HAVING" "ORDER" "LIMIT" "OFFSET" "VALUES")
                                           :test #'string-equal)))))
          do (push (pop toks) resources))
    (unless resources
      (error "SPARQL: DESCRIBE needs * or a variable or IRI, got ~A" (sparql-token-text toks)))
    (when (and (member "*" resources :test #'equal) (cdr resources))
      (error "SPARQL: DESCRIBE * can't name other resources"))
    (if (or (sparql-token-is (car toks) "WHERE") (sparql-token-is (car toks) "{"))
        (sparql-parse-group-end (sparql-expect (if (sparql-token-is (car toks) "WHERE") (cdr toks) toks)
                                               "{" "for the WHERE clause of DESCRIBE")
                                prefixes "DESCRIBE")
        (multiple-value-bind (clauses rest) (sparql-parse-solution-modifiers toks prefixes)
          (declare (ignore clauses))
          (when rest
            (error "SPARQL: unexpected ~A after the end of the query" (sparql-token-text rest)))))
    (list 'describe (sparql-resolve-term (car (last resources)) prefixes))))

;;; ==========================================================================
;;; SPARQL UPDATE
;;; ==========================================================================

;;; Parsing (SPARQL 1.1 Query section 19, grammar [3] UpdateUnit and
;;; [29]-[53]). PARSE-SPARQL-UPDATE gives a list of operations:
;;;
;;;   (:insert-data quads)
;;;   (:delete-data quads)
;;;   (:delete-where quads)
;;;   (:modify :with iri :delete quads :insert quads
;;;            :using iris :using-named iris :where query)
;;;   (:load :silent b :source iri :into iri-or-nil)
;;;   (:clear :silent b :target target)    target: (:graph iri), :default,
;;;   (:drop :silent b :target target)             :named or :all
;;;   (:create :silent b :graph iri)
;;;   (:add :silent b :from g :to g)        g: :default or an IRI
;;;   (:move :silent b :from g :to g)
;;;   (:copy :silent b :from g :to g)
;;;
;;; A quad is (s p o graph): GRAPH is NIL for the default graph, else the
;;; IRI or variable of the enclosing GRAPH block. Terms are as the query
;;; parser makes them for triple patterns: variables are ?symbols, [] and
;;; collection cells are ?_ANON / ?_COLL variables, _:x labels stay
;;; strings, literals are interned literals, true is T and false is
;;; *SPARQL-FALSE*. The :where of :modify is the query expression
;;; PARSE-SPARQL gives for SELECT * WHERE { ... } (blank nodes already
;;; turned into variables), ready for SPARQL-EVALUATE-PARSED.

(defun sparql-update-word-p (tok &rest words)
  "Is the token TOK one of the keywords WORDS (case-insensitive)?"
  (and (stringp tok) (not (sparql-string-token-p tok))
       (member tok words :test #'string-equal)))

(defun sparql-update-bnode-p (x)
  "Is X a blank node in parsed update data or templates: a _:label, or a
variable the triples parser made for [] or a collection cell?"
  (or (blank-node-p x)
      (and (variable-p x)
           (let ((n (symbol-name x)))
             (and (> (length n) 6)
                  (or (string= "?_ANON" n :end2 6) (string= "?_COLL" n :end2 6)))))))

(defun sparql-parse-quads (toks prefixes what)
  "Parse '{' Quads '}' (grammar [48]-[53]: QuadPattern, QuadData and the
DELETE / INSERT templates) at the start of TOKS. WHAT names the clause in
error messages. Triples are parsed like the triple patterns of a query
(SPARQL-PARSE-TRIPLES-SAME-SUBJECT: ; , a [ ] and collections), but
property paths and nested GRAPH blocks are rejected. Returns (values
quads remaining-tokens), see PARSE-SPARQL-UPDATE for the quad format."
  (let ((quads nil))
    (labels ((punct-p (tok &rest strs)
               (and (stringp tok) (member tok strs :test #'string=)))
             (graph-p (tok)
               (sparql-update-word-p tok "GRAPH"))
             (triples (graph)
               ;; TriplesTemplate? (grammar [52]), up to } or GRAPH
               (loop until (or (null toks) (punct-p (car toks) "}") (graph-p (car toks)))
                     do (multiple-value-bind (trs rest)
                            (sparql-parse-triples-same-subject toks prefixes)
                          (setf toks rest)
                          (dolist (tr trs)
                            (unless (atom (second tr))
                              (error "SPARQL Update: property path ~S in ~A" (second tr) what))
                            (push (list (first tr) (second tr) (third tr) graph) quads)))
                        (cond ((punct-p (car toks) ".") (pop toks))
                              ((or (null toks) (punct-p (car toks) "}") (graph-p (car toks))))
                              (t (error "SPARQL Update: expected '.' after a triple in ~A, got ~S"
                                        what (car toks))))))
             (close-brace (where)
               (unless (punct-p (car toks) "}")
                 (error "SPARQL Update: expected } to close ~A, got ~S" where (car toks)))
               (pop toks)))
      (sparql-expect-open-brace toks what)
      (pop toks)
      (loop
        (triples nil)
        (cond ((graph-p (car toks))
               ;; QuadsNotTriples (grammar [51]): GRAPH VarOrIri { TriplesTemplate? }
               (pop toks)
               (let* ((tok (pop toks))
                      (g (sparql-resolve-term tok prefixes)))
                 (unless (or (variable-p g)
                             (and (stringp g) (not (blank-node-p g))
                                  (not (punct-p g "{" "}" "(" ")" "[" "]" "." ";" ","))))
                   (error "SPARQL Update: GRAPH needs an IRI or a variable, got ~S" tok))
                 (sparql-expect-open-brace toks "GRAPH")
                 (pop toks)
                 (triples g)
                 (when (graph-p (car toks))
                   (error "SPARQL Update: GRAPH blocks can't be nested (in ~A)" what))
                 (close-brace "GRAPH")
                 (when (punct-p (car toks) ".") (pop toks))))
              (t (close-brace what)
                 (return)))))
    (values (nreverse quads) toks)))

(defun sparql-parse-update-group (toks prefixes)
  "Parse the GroupGraphPattern after WHERE in a DELETE / INSERT operation
at the start of TOKS, as the query SELECT * WHERE { ... }, with the same
blank node conversion and checks as PARSE-SPARQL. Returns (values query
remaining-tokens)."
  (sparql-expect-open-brace toks "WHERE")
  (let ((depth 0) (group nil))
    (loop
      (when (null toks) (error "SPARQL Update: unterminated WHERE group"))
      (let ((tok (pop toks)))
        (push tok group)
        (when (stringp tok)
          (cond ((string= tok "{") (incf depth))
                ((string= tok "}") (when (zerop (decf depth)) (return)))))))
    (let ((query (sparql-blank-nodes-to-variables
                  (sparql-parse-select (cons "*" (nreverse group)) prefixes nil))))
      (validate-sparql query)
      (values query toks))))

(defun sparql-parse-update1 (toks prefixes)
  "Parse one operation (grammar [30] Update1) at the start of TOKS.
Returns (values operation remaining-tokens), see PARSE-SPARQL-UPDATE."
  (labels ((word-p (&rest words)
             (apply #'sparql-update-word-p (car toks) words))
           (expect (word)
             (unless (word-p word)
               (error "SPARQL Update: expected ~A, got ~S" word (car toks)))
             (pop toks))
           (silent ()
             (when (word-p "SILENT") (pop toks) t))
           (iri (what)
             (let ((tok (pop toks)))
               (unless (and (stringp tok) (not (sparql-string-token-p tok)) (not (blank-node-p tok))
                            (not (member tok '("{" "}" "(" ")" "[" "]" "." ";" "," "*" "+" "^" "|" "/" "-")
                                         :test #'string=)))
                 (error "SPARQL Update: ~A needs an IRI, got ~S" what tok))
               (sparql-resolve-term tok prefixes)))
           (graph-ref (what)
             (expect "GRAPH")
             (iri what))
           (graph-ref-all (what)
             (cond ((word-p "DEFAULT") (pop toks) :default)
                   ((word-p "NAMED") (pop toks) :named)
                   ((word-p "ALL") (pop toks) :all)
                   ((word-p "GRAPH") (list :graph (graph-ref what)))
                   (t (error "SPARQL Update: ~A needs GRAPH <iri>, DEFAULT, NAMED or ALL, got ~S"
                             what (car toks)))))
           (graph-or-default (what)
             (cond ((word-p "DEFAULT") (pop toks) :default)
                   (t (when (word-p "GRAPH") (pop toks))
                      (iri what))))
           (quads (what)
             (multiple-value-bind (q rest) (sparql-parse-quads toks prefixes what)
               (setf toks rest)
               q))
           (check-quads (quads what &key data bnodes)
             ;; 19.8 notes 7-9: no variables in DATA, no blank nodes in
             ;; DELETE DATA, DELETE WHERE and DELETE templates
             (dolist (q quads quads)
               (when (and data (variable-p (fourth q)))
                 (error "SPARQL Update: variable ~A as a graph name in ~A" (fourth q) what))
               (dolist (x (list (first q) (second q) (third q)))
                 (cond ((sparql-update-bnode-p x)
                        (unless bnodes (error "SPARQL Update: blank node in ~A" what)))
                       ((and data (variable-p x))
                        (error "SPARQL Update: variable ~A in ~A" x what))))))
           (modify (with first)
             ;; Modify (grammar [41]) after WITH iri and DELETE or INSERT
             (let ((delete nil) (insert nil) (using nil) (using-named nil))
               (when (eq first :delete)
                 (setf delete (check-quads (quads "a DELETE template") "a DELETE template"))
                 (when (word-p "INSERT")
                   (pop toks)
                   (setf first :insert)))
               (when (eq first :insert)
                 (setf insert (check-quads (quads "an INSERT template") "an INSERT template" :bnodes t)))
               (loop while (word-p "USING") do
                 (pop toks)
                 (if (word-p "NAMED")
                     (progn (pop toks) (push (iri "USING NAMED") using-named))
                     (push (iri "USING") using)))
               (expect "WHERE")
               (multiple-value-bind (where rest) (sparql-parse-update-group toks prefixes)
                 (setf toks rest)
                 (list :modify :with with :delete delete :insert insert
                               :using (nreverse using) :using-named (nreverse using-named)
                               :where where)))))
    (let ((op
            (cond
              ((word-p "LOAD")
               (pop toks)
               (let* ((silent (silent))
                      (source (iri "LOAD"))
                      (into (when (word-p "INTO") (pop toks) (graph-ref "LOAD INTO"))))
                 (list :load :silent silent :source source :into into)))
              ((word-p "CLEAR" "DROP")
               (let* ((kind (if (word-p "CLEAR") :clear :drop))
                      (what (progn (pop toks) (symbol-name kind)))
                      (silent (silent)))
                 (list kind :silent silent :target (graph-ref-all what))))
              ((word-p "CREATE")
               (pop toks)
               (let ((silent (silent)))
                 (list :create :silent silent :graph (graph-ref "CREATE"))))
              ((word-p "ADD" "MOVE" "COPY")
               (let* ((kind (intern (string-upcase (pop toks)) :keyword))
                      (silent (silent))
                      (from (graph-or-default (symbol-name kind)))
                      (to (progn (expect "TO") (graph-or-default (symbol-name kind)))))
                 (list kind :silent silent :from from :to to)))
              ((word-p "INSERT")
               (pop toks)
               (if (word-p "DATA")
                   (progn (pop toks)
                          (list :insert-data
                                (check-quads (quads "INSERT DATA") "INSERT DATA" :data t :bnodes t)))
                   (modify nil :insert)))
              ((word-p "DELETE")
               (pop toks)
               (cond ((word-p "DATA")
                      (pop toks)
                      (list :delete-data (check-quads (quads "DELETE DATA") "DELETE DATA" :data t)))
                     ((word-p "WHERE")
                      (pop toks)
                      (list :delete-where (check-quads (quads "DELETE WHERE") "DELETE WHERE")))
                     (t (modify nil :delete))))
              ((word-p "WITH")
               (pop toks)
               (let ((with (iri "WITH")))
                 (cond ((word-p "DELETE") (pop toks) (modify with :delete))
                       ((word-p "INSERT") (pop toks) (modify with :insert))
                       (t (error "SPARQL Update: WITH needs DELETE or INSERT, got ~S" (car toks))))))
              (t (error "SPARQL Update: unknown operation ~S" (car toks))))))
      (values op toks))))

(defun parse-sparql-update (str)
  "Parse the SPARQL 1.1 Update request STR (grammar [3] UpdateUnit) into
a list of operations, in request order; see the comment above for their
format. BASE and PREFIX may come before every operation and hold for the
rest of the request; operations are separated by ';' (a trailing ';' and
an empty request are allowed). Signals an error for a syntax error and
for the static restrictions of the grammar notes (19.8): variables in
INSERT DATA / DELETE DATA, blank nodes in DELETE DATA, DELETE WHERE and
DELETE templates, nested GRAPH blocks, and a blank node label of INSERT
DATA that also occurs in another operation of the request."
  (let* ((*package* (find-package :ariadne))
         (toks (sparql-tokenize str))
         (prefixes (make-hash-table :test 'equal))
         (label-owner (make-hash-table :test 'equal))
         (ops nil))
    (sparql-check-brackets toks)
    (loop
      (setf toks (sparql-parse-prologue toks prefixes))
      (when (null toks) (return))
      (multiple-value-bind (op rest) (sparql-parse-update1 toks prefixes)
        ;; A blank node label of INSERT DATA stands for one node of the
        ;; request, so it may not occur in any other operation (W3C test
        ;; syntax-update-54). Labels in templates and WHERE clauses are
        ;; local to their operation and may be reused (basic-update
        ;; insert-where-same-bnode).
        (dolist (tok (ldiff toks rest))
          (when (blank-node-p tok)
            (let ((owner (gethash tok label-owner)))
              (cond ((null owner) (setf (gethash tok label-owner) op))
                    ((and (not (eq owner op))
                          (or (eq (first owner) :insert-data) (eq (first op) :insert-data)))
                     (error "SPARQL Update: blank node ~A of INSERT DATA is used in another operation"
                            tok))))))
        (push op ops)
        (setf toks rest))
      (cond ((null toks) (return))
            ((and (stringp (car toks)) (string= (car toks) ";")) (pop toks))
            (t (error "SPARQL Update: expected ';' between operations, got ~S" (car toks)))))
    (nreverse ops)))

;;; Evaluation

(defun sparql-update-graph (iri named)
  "The graph named IRI in the alist NAMED, or NIL."
  (cdr (assoc iri named :test #'equal)))

(defun sparql-update-object-forms (o)
  "The stored objects that are the same RDF term as O. Turtle keeps the
boolean false as NIL and true as T; a typed literal keeps them as
xsd:boolean literals (*SPARQL-FALSE* for false)."
  (let ((true (intern-literal t +xsd-boolean+)))
    (cond ((or (null o) (eq o *sparql-false*)) (list nil *sparql-false*))
          ((or (eq o t) (eq o true)) (list t true))
          (t (list o)))))

(defun sparql-update-valid-triple-p (s p o)
  "Is (S P O) an RDF triple: an IRI or blank node subject, an IRI
predicate and a bound object?"
  (and (stringp s) (stringp p) (not (blank-node-p p))
       (not (variable-p s)) (not (variable-p p)) (not (variable-p o))
       o))

(defun sparql-update-insert (graph s p o)
  "Add (S P O) to GRAPH unless it is there already (in any stored form,
see SPARQL-UPDATE-OBJECT-FORMS). The boolean false is stored as NIL, as
the Turtle importer does. Returns 1 if the triple was added, else 0."
  (if (some (lambda (x) (has-triple-p graph s p x)) (sparql-update-object-forms o))
      0
      (progn (add-triple graph s p (if (eq o *sparql-false*) nil o))
             1)))

(defun sparql-update-remove (graph s p o)
  "Remove (S P O) from GRAPH in every stored form. Returns the number of
triples removed."
  (loop for x in (sparql-update-object-forms o)
        count (remove-triple graph s p x)))

(defun sparql-update-fresh-bnode (g named)
  "A new blank node that occurs in no graph of the store (G . NAMED)."
  (loop for b = (sparql-new-bnode)
        unless (loop for graph in (cons g (mapcar #'cdr named))
                     thereis (or (get-triples graph :subject b) (get-triples graph :object b)))
          return b))

(defun sparql-update-quad-pattern (quads)
  "The query SELECT * WHERE { ... } that matches QUADS: quads of the
default graph as triple patterns, each run of quads with the same graph
as a GRAPH block. Used for DELETE WHERE."
  (let ((elements nil))
    (loop while quads do
      (let ((graph (fourth (first quads))))
        (if (null graph)
            (let ((q (pop quads)))
              (push (list (first q) (second q) (third q)) elements))
            (let ((triples nil))
              (loop while (and quads (equal (fourth (first quads)) graph))
                    do (let ((q (pop quads)))
                         (push (list (first q) (second q) (third q)) triples)))
              (push (list 'graph graph (nreverse triples)) elements)))))
    (list 'select (list "*") (cons 'where (nreverse elements)))))

(defun sparql-update-delete-instances (g named quads solutions)
  "Remove the triples the quad templates QUADS give for each solution in
SOLUTIONS from the store (G . NAMED). A quad with an unbound variable, or
whose graph is not in the store, is skipped. All triples are collected
before any is removed. Returns the number of triples removed."
  (let ((doomed nil))
    (dolist (mu solutions)
      (flet ((val (x) (if (variable-p x) (cdr (assoc x mu)) x)))
        (dolist (q quads)
          (let ((s (val (first q))) (p (val (second q))) (o (val (third q)))
                (target (if (null (fourth q))
                            g
                            (let ((name (val (fourth q))))
                              (and (stringp name) (sparql-update-graph name named))))))
            (when (and target s p o)
              (push (list target s p o) doomed))))))
    (loop for (target s p o) in (nreverse doomed)
          sum (sparql-update-remove target s p o))))

(defun sparql-update-graph-name-p (x)
  "Can X name a graph: an IRI (not a blank node, literal or variable)?"
  (and (stringp x) (not (blank-node-p x))))

(defun sparql-update-add-graph (iri named)
  "The graph named IRI in NAMED, created if missing. Returns (values
graph named), NAMED with the new entry appended (the list passed in is
not modified)."
  (let ((graph (sparql-update-graph iri named)))
    (if graph
        (values graph named)
        (let ((new (make-graph :name iri)))
          (values new (append named (list (cons iri new))))))))

(defun sparql-update-insert-instances (g named with quads solutions)
  "Add the triples the INSERT quad templates QUADS give for each solution
in SOLUTIONS to the store (G . NAMED). Quads without GRAPH go to the graph
named WITH if it is given, else to G; graphs are created as needed.
Template blank nodes become new blank nodes, one per blank node per
solution. A triple with an unbound term or a term not allowed in its
place (literal subject, non-IRI predicate, graph name that is not an
IRI) is skipped. Returns (values count named)."
  (let ((instances nil) (count 0))
    (dolist (mu solutions)
      (let ((resolve (sparql-template-term-resolver
                      mu (lambda () (sparql-update-fresh-bnode g named)))))
        (dolist (q quads)
          (let ((s (funcall resolve (first q)))
                (p (funcall resolve (second q)))
                (o (funcall resolve (third q)))
                (graph (cond ((fourth q) (subst-vars (fourth q) mu))
                             (with)
                             (t :default))))
            (when (and (sparql-update-valid-triple-p s p o)
                       (or (eq graph :default) (sparql-update-graph-name-p graph)))
              (push (list graph s p o) instances))))))
    (loop for (graph s p o) in (nreverse instances)
          do (let ((target g))
               (unless (eq graph :default)
                 (multiple-value-setq (target named) (sparql-update-add-graph graph named)))
               (incf count (sparql-update-insert target s p o))))
    (values count named)))

(defun sparql-update-modify (g op named)
  "DELETE / INSERT ... WHERE (SPARQL 1.1 Update 3.1.3). The WHERE pattern
is evaluated once, before any change, against the dataset of the
operation: with USING / USING NAMED the merge of the USING graphs as
default graph and the USING NAMED graphs as named graphs (as FROM and
FROM NAMED); else the WITH graph (or G without WITH) and all named
graphs. Then the DELETE instances of all solutions are removed and the
INSERT instances added. Returns (values count named)."
  (destructuring-bind (&key with delete insert using using-named where) (rest op)
    (let* ((query (if (or using using-named)
                      (append where
                              (when using (list (list 'from using)))
                              (when using-named (list (list 'from-named using-named))))
                      where))
           (default (if with (sparql-update-graph with named) g))
           (solutions (sparql-evaluate-parsed query (or default (make-graph)) named))
           (removed (if delete
                        (sparql-update-delete-instances default named delete solutions)
                        0)))
      (multiple-value-bind (added new-named)
          (sparql-update-insert-instances g named with insert solutions)
        (values (+ removed added) new-named)))))

(defvar *sparql-update-load-schemes* nil
  "The IRI schemes LOAD may read, in lower case; the schemes LOAD knows
are \"file\", \"http\" and \"https\". The default is NIL: LOAD signals an
error (or does nothing with SILENT) until the caller allows it, e.g.
(let ((*sparql-update-load-schemes* '(\"file\" \"https\"))) ...), because
with file: and http(s): an update string can make the process read local
files and send HTTP requests. The /update handler of the web server
binds it to NIL.")

(defvar *sparql-update-load-timeout* 30
  "Seconds an http: or https: LOAD may take to connect, and then to
receive the whole document, before it fails; NIL for no limit. (The
limit on receiving the document needs SBCL; elsewhere only the
connection has a timeout.)")

(defparameter +sparql-update-known-load-schemes+ '("file" "http" "https")
  "The IRI schemes LOAD can read.")

(defun sparql-update-iri-scheme (iri)
  "The scheme of IRI in lower case, or NIL."
  (let ((colon (position #\: iri)))
    (when (and colon (plusp colon)
               (every (lambda (c) (or (alphanumericp c) (find c "+-."))) (subseq iri 0 colon)))
      (string-downcase (subseq iri 0 colon)))))

(defun sparql-update-file-iri-path (iri)
  "The local path of the file: IRI, with %XX escapes decoded (UTF-8)."
  (let* ((rest (subseq iri 5))
         (path (cond ((and (>= (length rest) 12) (string-equal "//localhost/" rest :end2 12))
                      (subseq rest 11))
                     ((and (>= (length rest) 2) (string= "//" rest :end2 2))
                      (subseq rest 2))
                     (t rest)))
         (octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop with i = 0
          while (< i (length path))
          do (let ((c (char path i)))
               (if (and (char= c #\%) (<= (+ i 3) (length path))
                        (digit-char-p (char path (+ i 1)) 16) (digit-char-p (char path (+ i 2)) 16))
                   (progn (vector-push-extend (parse-integer path :start (1+ i) :end (+ i 3) :radix 16)
                                              octets)
                          (incf i 3))
                   (progn (loop for b across (babel:string-to-octets (string c) :encoding :utf-8)
                                do (vector-push-extend b octets))
                          (incf i)))))
    (babel:octets-to-string (coerce octets '(vector (unsigned-byte 8))) :encoding :utf-8)))

(defun sparql-update-rdf-xml-p (content-type iri)
  "Is the document at IRI RDF/XML: by its media type CONTENT-TYPE if
known, else by the extension of IRI (.rdf, .owl, .xml)?"
  (let ((type (and content-type
                   (string-trim " " (string-downcase (subseq content-type 0 (position #\; content-type)))))))
    (cond ((member type '("application/rdf+xml" "application/xml" "text/xml") :test #'string=) t)
          ((member type '("text/turtle" "application/n-triples" "application/x-turtle" "text/n3")
                   :test #'string=)
           nil)
          (t (let ((path (string-downcase (subseq iri 0 (position-if (lambda (c) (find c "?#")) iri)))))
               (some (lambda (ext)
                       (let ((n (length ext)))
                         (and (> (length path) n) (string= ext path :start2 (- (length path) n)))))
                     '(".rdf" ".owl" ".xml")))))))

(defun sparql-update-decode-body (octets content-type)
  "The text of the HTTP body OCTETS: decoded with the charset parameter
of the media type CONTENT-TYPE, or as UTF-8 (the encoding of Turtle and
N-Triples) when there is none; utf8 is taken as UTF-8. Signals an error
for a charset babel doesn't know. The charset name is looked up, not
interned, so a server can't add symbols to KEYWORD."
  (let* ((charset (and content-type
                       (cl-ppcre:register-groups-bind (cs)
                           ("(?i);\\s*charset\\s*=\\s*\"?([^\";\\s]+)" content-type)
                         cs)))
         (encoding (if charset
                       (let ((name (string-upcase charset)))
                         (find-symbol (if (string= name "UTF8") "UTF-8" name) :keyword))
                       :utf-8)))
    (unless (and encoding (ignore-errors (babel-encodings:get-character-encoding encoding)))
      (error "SPARQL Update: LOAD: unknown charset ~A" charset))
    (babel:octets-to-string (coerce (or octets #()) '(vector (unsigned-byte 8)))
                            :encoding encoding)))

(defun sparql-update-http-get (iri)
  "GET the document IRI with drakma, within *SPARQL-UPDATE-LOAD-TIMEOUT*.
Returns (values text content-type); signals an error for a status other
than 2xx or a timeout."
  (let ((timeout *sparql-update-load-timeout*))
    (flet ((get-document ()
             (drakma:http-request iri
                                  :accept "text/turtle, application/n-triples;q=0.9, application/rdf+xml;q=0.8"
                                  :force-binary t
                                  :connection-timeout timeout)))
      (multiple-value-bind (body status headers)
          (handler-case
              #+sbcl (if timeout
                         (sb-sys:with-deadline (:seconds timeout) (get-document))
                         (get-document))
              #-sbcl (get-document)
            #+sbcl
            (sb-sys:deadline-timeout ()
              (error "SPARQL Update: LOAD <~A>: no complete answer within ~A seconds" iri timeout)))
        (unless (<= 200 status 299)
          (error "SPARQL Update: LOAD <~A>: HTTP status ~D" iri status))
        (let ((content-type (cdr (assoc :content-type headers))))
          (values (sparql-update-decode-body body content-type) content-type))))))

(defun sparql-update-read-document (iri)
  "Retrieve the RDF document IRI and parse it into a new graph (Turtle or
N-Triples, or RDF/XML by media type or file extension). file: IRIs are
read from the local file system, http and https with drakma
(SPARQL-UPDATE-HTTP-GET). Signals an error if the scheme is not in
*SPARQL-UPDATE-LOAD-SCHEMES* or the document can't be read or parsed."
  (let ((scheme (sparql-update-iri-scheme iri))
        (doc (make-graph :name iri)))
    (unless (and scheme (member scheme +sparql-update-known-load-schemes+ :test #'string=))
      (error "SPARQL Update: LOAD can't read <~A>: scheme not supported" iri))
    (unless (member scheme *sparql-update-load-schemes* :test #'string=)
      (error "SPARQL Update: LOAD of <~A> is not allowed: ~A is not in *SPARQL-UPDATE-LOAD-SCHEMES*"
             iri scheme))
    (multiple-value-bind (text content-type)
        (if (string= scheme "file")
            (let ((path (sparql-update-file-iri-path iri)))
              (unless (probe-file path)
                (error "SPARQL Update: LOAD: no file ~A" path))
              (values (with-open-file (in path :external-format :utf-8)
                        (let ((s (make-string (file-length in))))
                          (subseq s 0 (read-sequence s in))))
                      nil))
            (sparql-update-http-get iri))
      (if (sparql-update-rdf-xml-p content-type iri)
          (import-rdf-xml doc text :base-uri iri :string-literals t)
          (import-turtle doc text :base-uri iri)))
    doc))

(defun sparql-update-load (g op named)
  "LOAD (SPARQL 1.1 Update 3.1.4): add the triples of the document to G
or to the INTO graph (created if missing). The document's blank nodes
become new blank nodes. Returns (values count named)."
  (destructuring-bind (&key silent source into) (rest op)
    (declare (ignore silent))
    (let* ((doc (sparql-update-read-document source))
           (bnodes (make-hash-table :test 'equal))
           (target g)
           (count 0))
      (when into
        (multiple-value-setq (target named) (sparql-update-add-graph into named)))
      (flet ((term (x)
               (if (blank-node-p x)
                   (or (gethash x bnodes)
                       (setf (gethash x bnodes) (sparql-update-fresh-bnode g named)))
                   x)))
        (dolist (tr (get-triples doc))
          (incf count (sparql-update-insert target (term (triple-subject tr)) (triple-predicate tr)
                                            (term (triple-object tr))))))
      (values count named))))

(defun sparql-update-require-graph (iri named what)
  "The graph named IRI in NAMED; signals an error if there is none."
  (or (sparql-update-graph iri named)
      (error "SPARQL Update: ~A: graph <~A> does not exist" what iri)))

(defun sparql-update-empty-graph (graph)
  "Remove every triple of GRAPH as REMOVE-TRIPLE does: each removal is
written to the transaction log and fires the :remove graph events. A
plain GRAPH is emptied with CLEAR-GRAPH, then all the log entries are
written, then the events fire (REMOVE-TRIPLE one triple at a time takes
time quadratic in the number of triples with the same predicate). As
with REMOVE-TRIPLE, every removal is logged before its event fires, so
an error from a :remove callback leaves the log matching the graph; the
error propagates and the remaining events do not fire. Any other graph
class (e.g. PARTITIONED-GRAPH, or a subclass with its own REMOVE-TRIPLE
methods) gets REMOVE-TRIPLE for each triple. Returns the number removed."
  (if (eq (class-of graph) (find-class 'graph))
      (with-graph-lock (graph)
        (let ((triples (get-triples graph)))
          (clear-graph graph)
          (dolist (tr triples)
            (txlog-write graph :remove (triple-subject tr) (triple-predicate tr)
                         (triple-object tr)))
          (dolist (tr triples)
            (fire-graph-events graph :remove (triple-subject tr) (triple-predicate tr)
                               (triple-object tr)))
          (length triples)))
      (loop for tr in (get-triples graph)
            count (remove-triple graph (triple-subject tr) (triple-predicate tr)
                                 (triple-object tr)))))

(defun sparql-update-clear-drop (g op named)
  "CLEAR and DROP (SPARQL 1.1 Update 3.1.2, 3.2.2): CLEAR removes the
triples of the target graphs, DROP removes named graphs from the store
(their alist entries; the graph objects are left as they are). The
default graph always exists, so DROP DEFAULT is CLEAR DEFAULT. A missing
GRAPH target is an error. The count includes the triples of dropped
graphs. Returns (values count named)."
  (let* ((drop (eq (first op) :drop))
         (target (getf (rest op) :target))
         (what (if drop "DROP" "CLEAR"))
         (count 0))
    (flet ((empty-named ()
             ;; CLEAR empties the graphs; DROP leaves them and only counts them
             (dolist (entry named)
               (incf count (if drop (triple-count (cdr entry)) (sparql-update-empty-graph (cdr entry)))))
             (when drop (setf named nil))))
      (cond ((eq target :default) (incf count (sparql-update-empty-graph g)))
            ((eq target :named) (empty-named))
            ((eq target :all) (incf count (sparql-update-empty-graph g)) (empty-named))
            (t (let* ((iri (second target))
                      (graph (sparql-update-require-graph iri named what)))
                 (if drop
                     (progn (incf count (triple-count graph))
                            (setf named (remove iri named :key #'car :test #'equal)))
                     (incf count (sparql-update-empty-graph graph)))))))
    (values count named)))

(defun sparql-update-transfer (g op named)
  "ADD, COPY and MOVE (SPARQL 1.1 Update 3.2.4-3.2.6) from one graph (or
DEFAULT) to another. ADD inserts the source triples into the destination
(created if missing), COPY empties the destination first, MOVE is COPY
followed by DROP of the source (a named source loses its alist entry,
DEFAULT is emptied). Nothing happens when source and destination are the
same graph: the same name, or two names (or DEFAULT and a name) for the
same graph object. A missing source graph is an error. Returns (values
count named)."
  (destructuring-bind (&key silent from to) (rest op)
    (declare (ignore silent))
    (let* ((kind (first op))
           (what (symbol-name kind))
           (source (if (eq from :default) g (sparql-update-require-graph from named what)))
           (old-dest (if (eq to :default) g (sparql-update-graph to named)))
           (count 0))
      (unless (or (equal from to) (eq source old-dest))
        ;; Take the source triples before the destination is emptied
        (let ((triples (get-triples source))
              (dest g))
          (unless (eq to :default)
            (multiple-value-setq (dest named) (sparql-update-add-graph to named)))
          (when (member kind '(:copy :move))
            (incf count (sparql-update-empty-graph dest)))
          (dolist (tr triples)
            (incf count (sparql-update-insert dest (triple-subject tr) (triple-predicate tr)
                                              (triple-object tr))))
          (when (eq kind :move)
            (if (eq from :default)
                (incf count (sparql-update-empty-graph source))
                (progn (incf count (length triples))
                       (setf named (remove from named :key #'car :test #'equal)))))))
      (values count named))))

(defun sparql-update-execute (g op named)
  "Apply the parsed operation OP to the graph store with default graph G
and named graphs NAMED. Returns (values count named)."
  (ecase (first op)
    (:insert-data
     ;; One fresh blank node per label (or [ ]) of the operation, also
     ;; across its GRAPH blocks
     (let ((bnodes (make-hash-table :test 'equal))
           (count 0))
       (dolist (q (second op))
         (flet ((term (x)
                  (if (sparql-update-bnode-p x)
                      (or (gethash x bnodes)
                          (setf (gethash x bnodes) (sparql-update-fresh-bnode g named)))
                      x)))
           (let ((s (term (first q))) (p (term (second q))) (o (term (third q)))
                 (graph (fourth q)))
             (when (sparql-update-valid-triple-p s p o)
               (let ((target (cond ((null graph) g)
                                   ((sparql-update-graph graph named))
                                   (t (let ((ng (make-graph :name graph)))
                                        (setf named (append named (list (cons graph ng))))
                                        ng)))))
                 (incf count (sparql-update-insert target s p o)))))))
       (values count named)))
    (:delete-data
     (values (loop for (s p o graph) in (second op)
                   for target = (if graph (sparql-update-graph graph named) g)
                   when target
                     sum (sparql-update-remove target s p o))
             named))
    (:delete-where
     ;; The quad pattern is evaluated as one group pattern (a join), then
     ;; its instances are removed (SPARQL 1.1 Update 3.1.3.3)
     (let ((solutions (sparql-evaluate-parsed (sparql-update-quad-pattern (second op)) g named)))
       (values (sparql-update-delete-instances g named (second op) solutions) named)))
    (:modify (sparql-update-modify g op named))
    (:load (sparql-update-load g op named))
    ((:clear :drop) (sparql-update-clear-drop g op named))
    (:create
     (let ((iri (getf (rest op) :graph)))
       (when (sparql-update-graph iri named)
         (error "SPARQL Update: CREATE: graph <~A> already exists" iri))
       (values 0 (nth-value 1 (sparql-update-add-graph iri named)))))
    ((:add :move :copy) (sparql-update-transfer g op named))))

(defun sparql-update (g update-string &optional named-graphs)
  "Execute the SPARQL 1.1 Update request UPDATE-STRING against a graph
store whose default graph is G (modified in place) and whose named graphs
are NAMED-GRAPHS, an alist (iri . graph) as SPARQL-VIA-ALGEBRA takes it.
A named graph exists iff it has an entry (possibly an empty graph).

Returns (values count named-graphs). COUNT is the number of triples
actually added plus actually removed by all operations (inserting a
triple that is already there, or deleting one that is not, counts 0;
CLEAR, DROP, COPY and MOVE count the triples they remove and add).
NAMED-GRAPHS is the updated alist: graphs already in it are modified in
place, graphs the request creates (CREATE, INSERT or LOAD into a new
graph, ADD / COPY / MOVE to a new graph) are added to a copy of the
list, and DROP and MOVE remove entries (the graph object of a removed
entry is not changed). Callers that use named graphs must keep the
returned list.

All operations are implemented: INSERT DATA, DELETE DATA, DELETE WHERE,
DELETE / INSERT ... WHERE with WITH, USING and USING NAMED, LOAD, CLEAR,
DROP, CREATE, ADD, MOVE and COPY. Blank nodes in INSERT DATA become new
blank nodes, one per label per request; INSERT templates and LOADed
documents get new blank nodes per solution and per document. LOAD reads
only the schemes in *SPARQL-UPDATE-LOAD-SCHEMES* (none by default; file:,
http: and https: can be allowed).

Errors: the whole request is parsed first (PARSE-SPARQL-UPDATE), so a
syntax error changes nothing. Then the operations run in order; an
operation that fails (CREATE of an existing graph, CLEAR / DROP of a
missing one, ADD / COPY / MOVE from a missing graph, a LOAD that can't
read or parse its document) signals an error and ends the request, and
the changes of the operations before it stay. With SILENT the error is
ignored and the operation does nothing."
  (sparql-update-run g (parse-sparql-update update-string) named-graphs))

(defun sparql-update-run (g operations named)
  "Run the parsed OPERATIONS (from PARSE-SPARQL-UPDATE) in order against
the graph store (G . NAMED), as SPARQL-UPDATE does. Returns (values
count named)."
  (let ((count 0))
    (dolist (op operations)
      (multiple-value-bind (n new-named)
          (if (and (member (first op) '(:load :clear :drop :create :add :move :copy))
                   (getf (rest op) :silent))
              (handler-case (sparql-update-execute g op named)
                (error () (values 0 named)))
              (sparql-update-execute g op named))
        (incf count n)
        (setf named new-named)))
    (values count named)))

(defun resolve-sparql-token (tok prefixes)
  "Resolve a SPARQL token using prefixes."
  (cond
    ((and (> (length tok) 1) (char= #\< (char tok 0)) (char= #\> (char tok (1- (length tok)))))
     (subseq tok 1 (1- (length tok))))
    ((sparql-string-token-p tok)
     (multiple-value-bind (raw rest) (split-sparql-string-token tok)
       (let ((str (unescape-sparql-string raw)))
       (cond
         ((and (>= (length rest) 2) (string= "^^" (subseq rest 0 2)))
          (let* ((type-tok (subseq rest 2))
                 (type-uri (if (and (> (length type-tok) 0) (char= #\< (char type-tok 0)))
                               (subseq type-tok 1 (1- (length type-tok)))
                               (let* ((colon (position #\: type-tok))
                                      (prefix (when colon (subseq type-tok 0 (1+ colon))))
                                      (local (when colon (subseq type-tok (1+ colon))))
                                      (base (when prefix (gethash prefix prefixes))))
                                 (if base (concatenate 'string base local) type-tok)))))
            (convert-typed-literal str type-uri)))
         ((and (> (length rest) 0) (char= #\@ (char rest 0)))
          (intern-literal str +rdf-langstring+ (string-downcase (subseq rest 1))))
         (t (intern-literal str +xsd-string+))))))
    ((position #\: tok)
     (let* ((colon (position #\: tok))
            (prefix (subseq tok 0 (1+ colon)))
            (local (subseq tok (1+ colon)))
            (base (gethash prefix prefixes)))
       (if base (concatenate 'string base local) tok)))
    (t tok)))
