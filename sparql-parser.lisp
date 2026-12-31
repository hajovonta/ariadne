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
  "Parse a SPARQL query string into an Ariadne DSL expression."
  (let ((tokens (sparql-tokenize str))
        (prefixes (make-hash-table :test 'equal)))
    (let ((result (sparql-parse-query tokens prefixes)))
      (validate-sparql result)
      result)))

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

(defun sparql-tokenize (str)
  "Tokenize a SPARQL query string per SPARQL 1.1 grammar."
  (let ((tokens nil)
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
                     ;; ?x and $x are the same variable (grammar [108]-[109])
                     (push (intern (concatenate 'string "?" (string-upcase (subseq str (1+ start) pos))))
                           tokens))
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
                 (push (let ((*read-eval* nil))
                         (read-from-string (string-left-trim "+" (subseq str start pos))))
                       tokens)))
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
    (nreverse tokens)))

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

(defun sparql-parse-query (tokens prefixes)
  "Parse tokens into an Ariadne DSL expression. FROM / FROM NAMED become
(from iris) / (from-named iris) clauses at the end of the expression."
  (let ((toks tokens)
        (base-uri nil))
    ;; Parse BASE and PREFIX declarations
    (loop while (and toks (or (string-equal (car toks) "PREFIX")
                              (string-equal (car toks) "BASE"))) do
      (cond
        ((string-equal (car toks) "BASE")
         (pop toks)
         ;; A relative BASE resolves against the previous one
         (setf base-uri (let ((b (pop toks)))
                          (if (gethash "" prefixes) (resolve-iri-reference b (gethash "" prefixes)) b)))
         (setf (gethash "" prefixes) base-uri))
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
  ;; Check for DISTINCT
  (when (and toks (string-equal (car toks) "DISTINCT"))
    (pop toks)
    (setf distinct-p t))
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
                           (push alias vars)
                           (push (cons alias expr-part) projections))
                         ;; No AS — old style (COUNT ?var)
                         (let ((fn (intern (string-upcase (princ-to-string (first expr-toks)))))
                               (var (second expr-toks)))
                           (push (list fn var) vars)))))
                 (push (pop toks) vars)))
    (setf vars (nreverse vars))
    ;; Expect WHERE
    (when (and toks (string-equal (car toks) "WHERE"))
      (pop toks))
    ;; Expect {
    (when (and toks (string= (car toks) "{"))
      (pop toks))
    ;; Parse patterns and filters
    (multiple-value-bind (patterns filters toks-rest optionals unions binds)
        (sparql-parse-body toks prefixes)
      (setf toks toks-rest)
      ;; Expect }
      (when (and toks (string= (car toks) "}"))
        (pop toks))
      ;; Parse trailing clauses
      (let ((clauses nil))
        (loop while toks do
          (cond
            ((string-equal (car toks) "LIMIT")
             (pop toks)
             (push (list 'limit (pop toks)) clauses))
            ((string-equal (car toks) "OFFSET")
             (pop toks)
             (push (list 'offset (pop toks)) clauses))
            ((string-equal (car toks) "ORDER")
             (pop toks)
             (when (and toks (string-equal (car toks) "BY"))
               (pop toks))
             ;; OrderCondition+ (19.8 [23]-[24]): a variable, ASC(e) / DESC(e),
             ;; a bracketted expression or a function call; up to LIMIT /
             ;; OFFSET / VALUES or the end. Always a list of conditions.
             (let ((conditions nil))
               (loop while (and toks
                                (not (and (stringp (car toks))
                                          (member (car toks) '("LIMIT" "OFFSET" "VALUES" "}")
                                                  :test #'string-equal))))
                     do (if (variable-p (car toks))
                            (push (pop toks) conditions)
                            (multiple-value-bind (expr rest) (parse-unary-expr toks prefixes)
                              (when (eq rest toks)
                                (error "SPARQL: invalid ORDER BY condition ~S" (car toks)))
                              (push expr conditions)
                              (setf toks rest))))
               (unless conditions (error "SPARQL: ORDER BY without a condition"))
               (push (list 'order-by (nreverse conditions)) clauses)))
            ((string-equal (car toks) "GROUP")
             (pop toks)
             (when (and toks (stringp (car toks)) (string-equal (car toks) "BY"))
               (pop toks))
             ;; Parse one or more GROUP BY items: ?var or (expr AS ?var)
             (let ((group-vars nil))
               (loop while (and toks
                                (not (and (stringp (car toks))
                                          (member (car toks) '("HAVING" "ORDER" "LIMIT" "OFFSET" "VALUES")
                                                  :test #'string-equal)))
                                (not (and (stringp (car toks)) (string= (car toks) "}"))))
                     do
                 (if (and (stringp (car toks)) (string= (car toks) "("))
                     ;; (expr AS ?var)
                     (let ((depth 1) (expr-toks nil))
                       (pop toks)
                       (loop while (and toks (> depth 0)) do
                         (cond ((and (stringp (car toks)) (string= (car toks) "(")) (incf depth))
                               ((and (stringp (car toks)) (string= (car toks) ")")) (decf depth)))
                         (when (> depth 0) (push (pop toks) expr-toks))
                         (when (= depth 0) (pop toks)))
                       (setf expr-toks (nreverse expr-toks))
                       (let ((as-pos (position "AS" expr-toks :test #'string-equal
                                               :key (lambda (x) (if (stringp x) x "")))))
                         (if as-pos
                             (let ((alias (nth (1+ as-pos) expr-toks))
                                   (e-toks (subseq expr-toks 0 as-pos)))
                               (push alias group-vars)
                               (push (list 'group-by-expr alias
                                           (parse-projection-expr e-toks prefixes)) clauses))
                             ;; Expression without AS — not a simple variable GROUP BY
                             (push (list 'group-by-expr-only
                                         (parse-projection-expr expr-toks prefixes)) clauses))))
                     ;; Simple variable
                     (push (pop toks) group-vars)))
               (if (= 1 (length group-vars))
                   (push (list 'group-by (first group-vars)) clauses)
                   (push (list 'group-by-multi (nreverse group-vars)) clauses))))
            ((string-equal (car toks) "HAVING")
             (pop toks)
             ;; Parse HAVING expressions — each parenthesized condition
             (let ((exprs nil))
               (loop while (and toks (stringp (car toks)) (string= (car toks) "(")) do
                 (multiple-value-bind (expr rest) (parse-or-expr toks prefixes)
                   (setf toks rest)
                   (when expr (push expr exprs))))
               (push (list 'having (nreverse exprs)) clauses)))
            ((string-equal (car toks) "VALUES")
             (pop toks)
             ;; VALUES ?var { val1 val2 ... } or VALUES (?v1 ?v2) { (v1 v2) ... }
             (let ((val-vars nil) (val-data nil))
               (if (and toks (stringp (car toks)) (string= (car toks) "("))
                   ;; Multi-variable: VALUES (?v1 ?v2) { ... }
                   (progn
                     (pop toks)
                     (loop until (or (null toks) (and (stringp (car toks)) (string= (car toks) ")"))) do
                       (push (pop toks) val-vars))
                     (when toks (pop toks))
                     (setf val-vars (nreverse val-vars)))
                   ;; Single variable
                   (push (pop toks) val-vars))
               ;; Parse { val1 val2 ... } or { (v1 v2) (v3 v4) ... }
               (when (and toks (stringp (car toks)) (string= (car toks) "{"))
                 (pop toks)
                 (loop until (or (null toks) (and (stringp (car toks)) (string= (car toks) "}"))) do
                   (if (and (stringp (car toks)) (string= (car toks) "("))
                       (progn
                         (pop toks)
                         (let ((row nil))
                           (loop until (or (null toks) (and (stringp (car toks)) (string= (car toks) ")"))) do
                             (let ((tok (pop toks)))
                               (push (if (and (stringp tok) (string-equal tok "UNDEF"))
                                         nil
                                         (sparql-resolve-term tok prefixes))
                                     row)))
                           (when toks (pop toks))
                           (push (nreverse row) val-data)))
                       (let ((tok (pop toks)))
                         (push (list (if (and (stringp tok) (string-equal tok "UNDEF"))
                                        nil
                                        (sparql-resolve-term tok prefixes)))
                               val-data))))
                 (when toks (pop toks)))
               (push (list 'values val-vars (nreverse val-data)) clauses)))
            ((string-equal (car toks) "BINDINGS")
             (error "BINDINGS is not valid SPARQL 1.1 syntax; use VALUES"))
            (t (return))))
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
  "Parse expression tokens from SELECT (expr AS ?var) into evaluable form."
  (multiple-value-bind (expr rest) (parse-or-expr toks prefixes)
    (declare (ignore rest))
    expr))

(defun sparql-parse-ask (toks prefixes)
  "Parse ASK query."
  (when (and toks (stringp (car toks)) (string-equal (car toks) "WHERE"))
    (pop toks))
  (when (and toks (string= (car toks) "{"))
    (pop toks))
  (multiple-value-bind (patterns filters toks-rest optionals unions binds)
      (sparql-parse-body toks prefixes)
    (declare (ignore toks-rest optionals unions))
    (let ((expr (list 'ask (cons 'where patterns))))
      (when filters (nconc expr (list (cons 'filter filters))))
      (dolist (b binds) (nconc expr (list (cons 'bind b))))
      expr)))

;;; ==========================================================================
;;; FILTER expression parser
;;; ==========================================================================

(defun parse-sparql-filter-expr (toks prefixes)
  "Parse a FILTER expression. Returns (values expr remaining-toks)."
  ;; Consume opening paren if present
  (when (and toks (string= (car toks) "("))
    (pop toks))
  (multiple-value-bind (expr rest) (parse-or-expr toks prefixes)
    ;; Consume closing paren if present
    (when (and rest (stringp (car rest)) (string= (car rest) ")"))
      (pop rest))
    (values expr rest)))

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
integer -0 reads as 0 and can't be told apart.)"
  (and (realp tok)
       (or (minusp tok) (and (floatp tok) (minusp (float-sign tok))))))

(defun parse-additive-expr (toks prefixes)
  "Parse additive: expr (+|-) expr. A negative number right after an
operand is added to it (grammar [116]: ?x -1 is ?x + -1), because the
tokenizer reads -1 as one token."
  (multiple-value-bind (left rest) (parse-multiplicative-expr toks prefixes)
    (loop while (and rest
                     (or (and (symbolp (car rest)) (member (car rest) '(+ -) :test #'eq))
                         (and (stringp (car rest)) (member (car rest) '("+" "-") :test #'string=))
                         (sparql-negative-number-token-p (car rest)))) do
      (if (realp (car rest))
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
  "Parse (val1, val2, ...). Returns (list-of-values . remaining-toks)."
  (when (and toks (stringp (car toks)) (string= (car toks) "("))
    (pop toks))
  (let ((vals nil))
    (loop until (or (null toks) (and (stringp (car toks)) (string= (car toks) ")"))) do
      (multiple-value-bind (v rest) (parse-or-expr toks prefixes)
        (push v vals)
        (setf toks rest))
      (when (and toks (stringp (car toks)) (string= (car toks) ","))
        (pop toks)))
    (when (and toks (stringp (car toks)) (string= (car toks) ")"))
      (pop toks))
    (cons (nreverse vals) toks)))

(defun parse-unary-expr (toks prefixes)
  "Parse unary: !expr, NOT EXISTS { }, EXISTS { }, or primary"
  (cond
    ;; NOT EXISTS { ... }
    ((and toks (stringp (car toks)) (string-equal (car toks) "NOT")
          (cdr toks) (stringp (cadr toks)) (string-equal (cadr toks) "EXISTS"))
     (pop toks) (pop toks)
     (when (and toks (stringp (car toks)) (string= (car toks) "{"))
       (pop toks))
     (multiple-value-bind (pats filts rest)
         (sparql-parse-body toks prefixes)
       (setf toks rest)
       (when (and toks (stringp (car toks)) (string= (car toks) "}"))
         (pop toks))
       (let ((elts (if filts (append pats (mapcar (lambda (f) (list 'filter f)) filts)) pats)))
         (values (cons 'not-exists elts) toks))))
    ;; EXISTS { ... }
    ((and toks (stringp (car toks)) (string-equal (car toks) "EXISTS"))
     (pop toks)
     (when (and toks (stringp (car toks)) (string= (car toks) "{"))
       (pop toks))
     (multiple-value-bind (pats filts rest)
         (sparql-parse-body toks prefixes)
       (setf toks rest)
       (when (and toks (stringp (car toks)) (string= (car toks) "}"))
         (pop toks))
       (let ((elts (if filts (append pats (mapcar (lambda (f) (list 'filter f)) filts)) pats)))
         (values (cons 'exists elts) toks))))
    ;; ! (NOT) — also handles ! EXISTS { ... }
    ((and toks (symbolp (car toks)) (string= (symbol-name (car toks)) "!"))
     (pop toks)
     (if (and toks (stringp (car toks)) (string-equal (car toks) "EXISTS"))
         ;; ! EXISTS { ... } → NOT EXISTS
         (progn
           (pop toks)
           (when (and toks (stringp (car toks)) (string= (car toks) "{"))
             (pop toks))
           (multiple-value-bind (pats filts rest)
               (sparql-parse-body toks prefixes)
             (setf toks rest)
             (when (and toks (stringp (car toks)) (string= (car toks) "}"))
               (pop toks))
             (let ((elts (if filts (append pats (mapcar (lambda (f) (list 'filter f)) filts)) pats)))
               (values (cons 'not-exists elts) toks))))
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
    ((null toks) (values nil nil))
    ;; Parenthesized expression
    ((and (stringp (car toks)) (string= (car toks) "("))
     (pop toks)
     (multiple-value-bind (expr rest) (parse-or-expr toks prefixes)
       (when (and rest (stringp (car rest)) (string= (car rest) ")"))
         (pop rest))
       (values expr rest)))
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
          (alpha-char-p (char (car toks) 0)))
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
           (loop until (or (null toks)
                           (and (stringp (car toks)) (string= (car toks) ")"))
                           (and (stringp (car toks)) (string= (car toks) ";"))) do
             (multiple-value-bind (arg rest) (parse-or-expr toks prefixes)
               (push arg args)
               (setf toks rest))
             (when (and toks (stringp (car toks)) (string= (car toks) ","))
               (pop toks)))
           ;; Handle SEPARATOR in GROUP_CONCAT
           (let ((separator nil))
             (when (and toks (stringp (car toks)) (string= (car toks) ";"))
               (pop toks)
               (when (and toks (stringp (car toks)) (string-equal (car toks) "SEPARATOR"))
                 (pop toks)
                 (when toks
                   (let ((eq-tok (car toks)))
                     (when (or (and (stringp eq-tok) (string= eq-tok "="))
                               (and (symbolp eq-tok) (string= (symbol-name eq-tok) "=")))
                       (pop toks)
                       (setf separator (sparql-resolve-term (pop toks) prefixes)))))))
             (when (and toks (stringp (car toks)) (string= (car toks) ")"))
               (pop toks))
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
         ;; FILTER NOT EXISTS { ... }
         (if (and toks (stringp (car toks)) (string-equal (car toks) "NOT")
                  (cdr toks) (stringp (cadr toks)) (string-equal (cadr toks) "EXISTS"))
             (progn
               (pop toks) (pop toks)
               (when (and toks (stringp (car toks)) (string= (car toks) "{"))
                 (pop toks))
               (multiple-value-bind (ne-pats ne-filts ne-rest)
                   (sparql-parse-body toks prefixes)
                 (setf toks ne-rest)
                 (when (and toks (stringp (car toks)) (string= (car toks) "}"))
                   (pop toks))
                 (let ((elts (if ne-filts (append ne-pats (mapcar (lambda (f) (list 'filter f)) ne-filts)) ne-pats)))
                   (push (cons 'not-exists elts) patterns))))
             ;; FILTER EXISTS { ... }
             (if (and toks (stringp (car toks)) (string-equal (car toks) "EXISTS"))
                 (progn
                   (pop toks)
                   (when (and toks (stringp (car toks)) (string= (car toks) "{"))
                     (pop toks))
                   (multiple-value-bind (e-pats e-filts e-rest)
                       (sparql-parse-body toks prefixes)
                     (setf toks e-rest)
                     (when (and toks (stringp (car toks)) (string= (car toks) "}"))
                       (pop toks))
                     (let ((elts (if e-filts (append e-pats (mapcar (lambda (f) (list 'filter f)) e-filts)) e-pats)))
                       (push (cons 'exists elts) patterns))))
                 ;; Regular FILTER expression
                 (multiple-value-bind (expr rest) (parse-sparql-filter-expr toks prefixes)
                   (setf toks rest)
                   (when expr (push expr filters)))))
         (when (and toks (stringp (car toks)) (string= (car toks) "."))
           (pop toks)))
        ;; BIND (expr AS ?var)
        ((string-equal (car toks) "BIND")
         (pop toks)
         (when (and toks (stringp (car toks)) (string= (car toks) "("))
           (pop toks))
         ;; Parse expression using full expression parser
         (multiple-value-bind (expr rest) (parse-or-expr toks prefixes)
           (setf toks rest)
           (when (and toks (stringp (car toks)) (string-equal (car toks) "AS"))
             (pop toks))
           (let ((var (pop toks)))
             (push (list 'bind var expr) binds)
             (push (list 'inline-bind var expr) patterns))
           (when (and toks (stringp (car toks)) (string= (car toks) ")"))
             (pop toks))
           (when (and toks (stringp (car toks)) (string= (car toks) "."))
             (pop toks))))
        ;; VALUES inside WHERE clause
        ((string-equal (car toks) "VALUES")
         (pop toks)
         (let ((val-vars nil) (val-data nil))
           (if (and toks (stringp (car toks)) (string= (car toks) "("))
               (progn
                 (pop toks)
                 (loop until (or (null toks) (string= (car toks) ")")) do
                   (push (pop toks) val-vars))
                 (when toks (pop toks))
                 (setf val-vars (nreverse val-vars)))
               (push (pop toks) val-vars))
           (when (and toks (stringp (car toks)) (string= (car toks) "{"))
             (pop toks)
             (loop until (or (null toks) (and (stringp (car toks)) (string= (car toks) "}"))) do
               (if (and (stringp (car toks)) (string= (car toks) "("))
                   (progn
                     (pop toks)
                     (let ((row nil))
                       (loop until (or (null toks) (and (stringp (car toks)) (string= (car toks) ")"))) do
                         (let ((tok (pop toks)))
                           (push (if (and (stringp tok) (string-equal tok "UNDEF"))
                                     nil (sparql-resolve-term tok prefixes))
                                 row)))
                       (when toks (pop toks))
                       (push (nreverse row) val-data)))
                   (let ((tok (pop toks)))
                     (push (list (if (and (stringp tok) (string-equal tok "UNDEF"))
                                     nil (sparql-resolve-term tok prefixes)))
                           val-data))))
             (when toks (pop toks)))
           (let ((nv (length val-vars)))
             (dolist (row val-data)
               (unless (= (length row) nv)
                 (error "VALUES row length ~A does not match ~A variables" (length row) nv))))
           (push (list 'values val-vars (nreverse val-data)) patterns)))
        ;; SERVICE <url> { ... }
        ((string-equal (car toks) "SERVICE")
         (pop toks)
         (let ((url (sparql-resolve-term (pop toks) prefixes)))
           (when (and toks (string= (car toks) "{"))
             (pop toks))
           (multiple-value-bind (svc-patterns svc-filters svc-rest)
               (sparql-parse-body toks prefixes)
             (setf toks svc-rest)
             (when (and toks (string= (car toks) "}"))
               (pop toks))
             (let ((elts (if svc-filters (append svc-patterns (mapcar (lambda (f) (list 'filter f)) svc-filters)) svc-patterns)))
               (push (list 'service url elts) patterns)))))
        ;; GRAPH <uri> { ... }
        ((string-equal (car toks) "GRAPH")
         (pop toks)
         (let ((graph-uri (sparql-resolve-term (pop toks) prefixes)))
           (when (and toks (stringp (car toks)) (string= (car toks) "{"))
             (pop toks))
           ;; Check for subquery inside GRAPH: GRAPH ?g { SELECT ... }
           (if (and toks (stringp (car toks)) (string-equal (car toks) "SELECT"))
               (let ((sub-toks nil) (depth 1))
                 (loop while (and toks (> depth 0)) do
                   (let ((tok (pop toks)))
                     (when (stringp tok)
                       (cond ((string= tok "{") (incf depth))
                             ((string= tok "}") (decf depth))))
                     (when (> depth 0) (push tok sub-toks))))
                 (let ((st (nreverse sub-toks)))
                   (when (and st (stringp (car st)) (string-equal (car st) "SELECT"))
                     (pop st))
                   (push (list 'graph graph-uri
                               (list (list 'subquery (sparql-parse-select st prefixes nil))))
                         patterns)))
               (multiple-value-bind (g-pats g-filts g-rest)
                   (sparql-parse-body toks prefixes)
                 (setf toks g-rest)
                 (when (and toks (stringp (car toks)) (string= (car toks) "}"))
                   (pop toks))
                 (let ((elts (if g-filts
                                 (append g-pats (mapcar (lambda (f) (list 'filter f)) g-filts))
                                 g-pats)))
                   (push (list 'graph graph-uri elts) patterns))))))
        ;; OPTIONAL { ... }
        ((string-equal (car toks) "OPTIONAL")
         (pop toks)
         (when (and toks (string= (car toks) "{"))
           (pop toks))
         (multiple-value-bind (opt-patterns opt-filters opt-rest)
             (sparql-parse-body toks prefixes)
           (setf toks opt-rest)
           (when (and toks (string= (car toks) "}"))
             (pop toks))
           (let ((elts (if opt-filters
                           (append opt-patterns (mapcar (lambda (f) (list 'filter f)) opt-filters))
                           opt-patterns)))
             (push (cons 'optional elts) patterns))))
        ;; MINUS { ... }
        ((string-equal (car toks) "MINUS")
         (pop toks)
         (when (and toks (string= (car toks) "{"))
           (pop toks))
         (multiple-value-bind (m-pats m-filts m-rest m-opts)
             (sparql-parse-body toks prefixes)
           (setf toks m-rest)
           (when (and toks (string= (car toks) "}"))
             (pop toks))
           (let ((clause (cons 'minus m-pats)))
             (when m-filts (nconc clause (list (cons 'filter m-filts))))
             (when m-opts (nconc clause m-opts))
             (push clause patterns))))
        ;; GroupOrUnionGraphPattern: { ... } ( UNION { ... } )*
        ((string= (car toks) "{")
         (pop toks)
         ;; Parse first GroupGraphPattern content
         (let ((first-branch
                 (if (and toks (stringp (car toks)) (string-equal (car toks) "SELECT"))
                     ;; Subquery
                     (let ((sub-toks nil) (depth 1))
                       (loop while (and toks (> depth 0)) do
                         (let ((tok (pop toks)))
                           (when (stringp tok)
                             (cond ((string= tok "{") (incf depth))
                                   ((string= tok "}") (decf depth))))
                           (when (> depth 0) (push tok sub-toks))))
                       (let ((st (nreverse sub-toks)))
                         (when (and st (stringp (car st)) (string-equal (car st) "SELECT"))
                           (pop st))
                         (list (list 'subquery (sparql-parse-select st prefixes nil)))))
                     ;; Regular group
                     (multiple-value-bind (u-pats u-filts u-rest)
                         (sparql-parse-body toks prefixes)
                       (setf toks u-rest)
                       (when (and toks (string= (car toks) "}"))
                         (pop toks))
                       (if u-filts
                           (append u-pats (mapcar (lambda (f) (list 'filter f)) u-filts))
                           u-pats)))))
           ;; Check for UNION chain
           (if (and toks (string-equal (car toks) "UNION"))
               (let ((branches (list (cons 'where first-branch))))
                 (loop while (and toks (string-equal (car toks) "UNION")) do
                   (pop toks)
                   (when (and toks (string= (car toks) "{"))
                     (pop toks))
                   (let ((branch
                           (if (and toks (stringp (car toks)) (string-equal (car toks) "SELECT"))
                               (let ((sub-toks nil) (depth 1))
                                 (loop while (and toks (> depth 0)) do
                                   (let ((tok (pop toks)))
                                     (when (stringp tok)
                                       (cond ((string= tok "{") (incf depth))
                                             ((string= tok "}") (decf depth))))
                                     (when (> depth 0) (push tok sub-toks))))
                                 (let ((st (nreverse sub-toks)))
                                   (when (and st (stringp (car st)) (string-equal (car st) "SELECT"))
                                     (pop st))
                                   (list (list 'subquery (sparql-parse-select st prefixes nil)))))
                               (multiple-value-bind (u-pats u-filts u-rest)
                                   (sparql-parse-body toks prefixes)
                                 (setf toks u-rest)
                                 (when (and toks (string= (car toks) "}"))
                                   (pop toks))
                                 (if u-filts
                                     (append u-pats (mapcar (lambda (f) (list 'filter f)) u-filts))
                                     u-pats)))))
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
         (let ((s-tok (pop toks)))
           ;; Handle blank node [ pred obj ; ... ] as subject or object
           (when (and (stringp s-tok) (string= s-tok "["))
             (let ((bnode (intern (format nil "?_ANON~A" (incf *sparql-anon-counter*)))))
               ;; Parse predicate-object pairs inside [ ]
               (loop while (and toks (not (string= (car toks) "]"))) do
                 (let* ((bp-result (parse-sparql-path toks prefixes))
                        (bp (car bp-result))
                        (bo-toks (cdr bp-result))
                        (bo-tok (pop bo-toks))
                        (bo (if (and (stringp bo-tok) (string= bo-tok "["))
                                ;; Nested blank node
                                (let ((inner (intern (format nil "?_ANON~A" (incf *sparql-anon-counter*)))))
                                  (loop while (and bo-toks (not (string= (car bo-toks) "]"))) do
                                    (pop bo-toks))
                                  (when bo-toks (pop bo-toks))
                                  inner)
                                (let ((v (sparql-resolve-term bo-tok prefixes)))
                                  (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v)))))
                   (setf toks bo-toks)
                   (push (list bnode bp bo) patterns)
                   (when (and toks (stringp (car toks)) (string= (car toks) ";"))
                     (pop toks))))
               (when (and toks (string= (car toks) "]"))
                 (pop toks))
               (setf s-tok bnode)))
           ;; After blank node subject: PropertyListPath is optional per grammar
           ;; If next token is . } or end, skip predicate-object reading
           (unless (and (symbolp s-tok)
                        (let ((n (symbol-name s-tok)))
                          (and (> (length n) 6) (string= "?_ANON" (subseq n 0 6))))
                        (or (null toks)
                            (and (stringp (car toks))
                                 (member (car toks) '("." "}" ";" ")") :test #'string=))))
           (let* ((s (sparql-resolve-term s-tok prefixes))
                ;; Parse property path expression
                (path-result (parse-sparql-path toks prefixes))
                (p (car path-result))
                (o-toks (cdr path-result))
                (o (let ((o-tok (pop o-toks)))
                     (cond
                       ((and (stringp o-tok) (string= o-tok "["))
                         ;; Blank node as object
                         (let ((bnode (intern (format nil "?_ANON~A" (incf *sparql-anon-counter*)))))
                           (loop while (and o-toks (not (string= (car o-toks) "]"))) do
                             (let* ((bp-r (parse-sparql-path o-toks prefixes))
                                    (bp (car bp-r))
                                    (bo-toks (cdr bp-r))
                                    (bo (let ((v (sparql-resolve-term (pop bo-toks) prefixes)))
                                          (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v))))
                               (setf o-toks bo-toks)
                               (push (list bnode bp bo) patterns)
                               (when (and o-toks (stringp (car o-toks)) (string= (car o-toks) ";"))
                                 (pop o-toks))))
                           (when (and o-toks (string= (car o-toks) "]"))
                             (pop o-toks))
                           bnode))
                       ((and (stringp o-tok) (string= o-tok "("))
                         ;; RDF collection as object
                         (let ((items nil))
                           (loop while (and o-toks (not (and (stringp (car o-toks)) (string= (car o-toks) ")")))) do
                             (let ((item-tok (pop o-toks)))
                               (if (and (stringp item-tok) (string= item-tok "["))
                                   ;; Blank node in collection
                                   (let ((bn (intern (format nil "?_ANON~A" (incf *sparql-anon-counter*)))))
                                     (loop while (and o-toks (not (and (stringp (car o-toks)) (string= (car o-toks) "]")))) do
                                       (let* ((bp-r (parse-sparql-path o-toks prefixes))
                                              (bp (car bp-r))
                                              (bo-toks (cdr bp-r))
                                              (bo (let ((v (sparql-resolve-term (pop bo-toks) prefixes)))
                                                    (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v))))
                                         (setf o-toks bo-toks)
                                         (push (list bn bp bo) patterns)
                                         (when (and o-toks (stringp (car o-toks)) (string= (car o-toks) ";"))
                                           (pop o-toks))))
                                     (when (and o-toks (string= (car o-toks) "]"))
                                       (pop o-toks))
                                     (push bn items))
                                   (push (sparql-resolve-pattern-term item-tok prefixes) items))))
                           (when (and o-toks (string= (car o-toks) ")"))
                             (pop o-toks))
                           ;; Build rdf:first/rdf:rest chain
                           (setf items (nreverse items))
                           (let ((rdf-first "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")
                                 (rdf-rest "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest")
                                 (rdf-nil "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil"))
                           (if (null items)
                               rdf-nil
                               (let ((head (intern (format nil "?_COLL~A" (incf *sparql-anon-counter*))))
                                     (cur nil))
                                 (dolist (item items)
                                   (let ((node (if cur (intern (format nil "?_COLL~A" (incf *sparql-anon-counter*))) head)))
                                     (when cur
                                       (push (list cur rdf-rest node) patterns))
                                     (push (list node rdf-first item) patterns)
                                     (setf cur node)))
                                 (push (list cur rdf-rest rdf-nil) patterns)
                                 head)))))
                       (t (let ((v (sparql-resolve-term o-tok prefixes)))
                            (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v)))))))
           (setf toks o-toks)
           ;; Validate triple terms are not punctuation (catches malformed patterns)
           (when (or (and (stringp s) (member s '("." "}" "{" ";" ",") :test #'string=))
                     (and (stringp p) (member p '("." "}" "{" ";" ",") :test #'string=))
                     (and (stringp o) (member o '("." "}" "{" ";" ",") :test #'string=)))
             (error "Malformed triple pattern"))
           (push (list s p o) patterns)
           ;; Handle ; (same subject, new predicate-object pairs)
           (loop while (and toks (stringp (car toks)) (string= (car toks) ";")
                            (cdr toks) (not (string= (cadr toks) "}"))) do
             (pop toks)
             (let* ((pr (parse-sparql-path toks prefixes))
                    (p2 (car pr))
                    (o2-toks (cdr pr))
                    (o2 (let ((o2-tok (pop o2-toks)))
                          (if (and (stringp o2-tok) (string= o2-tok "["))
                              (let ((bnode (intern (format nil "?_ANON~A" (incf *sparql-anon-counter*)))))
                                (loop while (and o2-toks (not (string= (car o2-toks) "]"))) do
                                  (let* ((bp-r (parse-sparql-path o2-toks prefixes))
                                         (bp (car bp-r))
                                         (bo-toks (cdr bp-r))
                                         (bo (let ((v (sparql-resolve-term (pop bo-toks) prefixes)))
                                               (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v))))
                                    (setf o2-toks bo-toks)
                                    (push (list bnode bp bo) patterns)
                                    (when (and o2-toks (stringp (car o2-toks)) (string= (car o2-toks) ";"))
                                      (pop o2-toks))))
                                (when (and o2-toks (string= (car o2-toks) "]"))
                                  (pop o2-toks))
                                bnode)
                              (let ((v (sparql-resolve-term o2-tok prefixes)))
                                (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v))))))
               (setf toks o2-toks)
               (push (list s p2 o2) patterns)
               ;; Handle , (same subject and predicate, new object)
               (loop while (and toks (stringp (car toks)) (string= (car toks) ",")) do
                 (pop toks)
                 (let ((o3 (let ((v (sparql-resolve-term (pop toks) prefixes)))
                             (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v))))
                   (push (list s p2 o3) patterns)))))
           ;; Handle , after first triple (same subject and predicate, new object)
           (loop while (and toks (stringp (car toks)) (string= (car toks) ",")) do
             (pop toks)
             (let ((o2 (let ((v (sparql-resolve-term (pop toks) prefixes)))
                         (if (numberp v) (intern-literal v (if (integerp v) +xsd-integer+ +xsd-decimal+)) v))))
               (push (list s p o2) patterns))))))
         (when (and toks (stringp (car toks)) (string= (car toks) "."))
           (pop toks)))))
    (values (nreverse patterns) (nreverse filters) toks (nreverse optionals) (nreverse unions) (nreverse binds))))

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
        (when (and toks (stringp (car toks)) (string= (car toks) "{"))
          (pop toks))
        (multiple-value-bind (patterns filters toks-rest)
            (sparql-parse-body toks prefixes)
          (declare (ignore toks-rest))
          (when filters
            (error "FILTER not allowed in CONSTRUCT WHERE shorthand"))
          (dolist (p patterns)
            (when (and (consp p) (symbolp (car p))
                       (string-equal (symbol-name (car p)) "GRAPH"))
              (error "GRAPH not allowed in CONSTRUCT WHERE shorthand")))
          (list 'construct patterns (cons 'where patterns))))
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
              (when (and toks (stringp (car toks)) (string= (car toks) "{"))
                (pop toks))
              (multiple-value-bind (patterns filters toks-rest)
                  (sparql-parse-body toks prefixes)
                (declare (ignore filters toks-rest))
                (let ((result (list 'construct patterns (cons 'where patterns))))
                  (when from-default (setf result (append result (list (list 'from (nreverse from-default))))))
                  (when from-named (setf result (append result (list (list 'from-named (nreverse from-named))))))
                  result))))
      ;; Normal CONSTRUCT { template } WHERE { patterns }
      (progn
        (when (and toks (string= (car toks) "{"))
          (pop toks))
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
                  ;; subject and predicate) and a for rdf:type
                  (flet ((pred (tok)
                           (if (equal tok "a")
                               "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
                               (sparql-resolve-term tok prefixes))))
                    (let* ((s (sparql-resolve-term (pop toks) prefixes))
                           (p (pred (pop toks))))
                      (loop
                        (push (list s p (sparql-resolve-term (pop toks) prefixes)) template)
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
          (when (and toks (string= (car toks) "}"))
            (pop toks))
          (when (and toks (string-equal (car toks) "WHERE"))
            (pop toks))
          (when (and toks (string= (car toks) "{"))
            (pop toks))
          (multiple-value-bind (patterns filters toks-rest)
              (sparql-parse-body toks prefixes)
            (declare (ignore filters toks-rest))
            (list 'construct (nreverse template) (cons 'where patterns))))))))

(defun sparql-parse-describe (toks prefixes)
  "Parse DESCRIBE <resource>."
  (let ((resource (sparql-resolve-term (pop toks) prefixes)))
    (list 'describe resource)))

;;; ==========================================================================
;;; SPARQL UPDATE
;;; ==========================================================================

(defun sparql-update (g update-string)
  "Execute a SPARQL UPDATE string (INSERT DATA / DELETE DATA)."
  (let ((prefixes (make-hash-table :test 'equal))
        (s (string-trim '(#\Space #\Tab #\Newline #\Return) update-string)))
    ;; Parse PREFIX declarations
    (loop while (and (> (length s) 7)
                     (string-equal "PREFIX" (subseq s 0 6)))
          do (let* ((rest (string-trim '(#\Space #\Tab) (subseq s 6)))
                    (colon (position #\: rest))
                    (prefix (subseq rest 0 (1+ colon)))
                    (after (string-trim '(#\Space #\Tab) (subseq rest (1+ colon))))
                    (uri-end (position #\> after))
                    (uri (subseq after 1 uri-end)))
               (setf (gethash prefix prefixes) uri)
               (setf s (string-trim '(#\Space #\Tab #\Newline #\Return)
                                    (subseq after (1+ uri-end))))))
    ;; Determine operation
    (cond
      ((and (>= (length s) 11) (string-equal "INSERT DATA" (subseq s 0 11)))
       (let ((triples (parse-update-triples (subseq s 11) prefixes)))
         (dolist (tr triples)
           (add-triple g (first tr) (second tr) (third tr)))
         (length triples)))
      ((and (>= (length s) 11) (string-equal "DELETE DATA" (subseq s 0 11)))
       (let ((triples (parse-update-triples (subseq s 11) prefixes)))
         (dolist (tr triples)
           (remove-triple g (first tr) (second tr) (third tr)))
         (length triples)))
      ((and (>= (length s) 12) (string-equal "DELETE WHERE" (subseq s 0 12)))
       (let* ((body (subseq s 12))
              (trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) body))
              (inner (if (and (> (length trimmed) 1)
                              (char= #\{ (char trimmed 0)))
                         (subseq trimmed 1 (position #\} trimmed :from-end t))
                         trimmed))
              (tokens (sparql-tokenize inner))
              (count 0))
         ;; Parse pattern triples, keeping ?vars as-is
         (let ((patterns nil))
           (loop while (>= (length tokens) 3) do
             (let ((s-tok (pop tokens))
                   (p-tok (pop tokens))
                   (o-tok (pop tokens)))
               (flet ((to-pat (tok)
                        (if (and (symbolp tok)
                                 (char= #\? (char (symbol-name tok) 0)))
                            tok
                            (resolve-sparql-token tok prefixes))))
                 (push (list (to-pat s-tok) (to-pat p-tok) (to-pat o-tok)) patterns)))
             (when (and tokens (stringp (car tokens)) (string= "." (car tokens)))
               (pop tokens)))
           (dolist (pat (nreverse patterns))
             (let ((matches (match-pattern g pat)))
               (dolist (bindings matches)
                 (let ((ms (if (variable-p (first pat))
                               (cdr (assoc (first pat) bindings))
                               (first pat)))
                       (mp (if (variable-p (second pat))
                               (cdr (assoc (second pat) bindings))
                               (second pat)))
                       (mo (if (variable-p (third pat))
                               (cdr (assoc (third pat) bindings))
                               (third pat))))
                   (when (remove-triple g ms mp mo)
                     (incf count)))))))
         count))
      (t (error "Unsupported SPARQL UPDATE operation")))))

(defun parse-update-triples (body prefixes)
  "Parse { s p o . s p o . } into list of (s p o) lists."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) body))
         (inner (if (and (> (length trimmed) 1)
                         (char= #\{ (char trimmed 0)))
                    (subseq trimmed 1 (position #\} trimmed :from-end t))
                    trimmed))
         (tokens (sparql-tokenize inner))
         (result nil))
    (loop while (>= (length tokens) 3) do
      (let ((s (resolve-sparql-token (pop tokens) prefixes))
            (p (resolve-sparql-token (pop tokens) prefixes))
            (o (resolve-sparql-token (pop tokens) prefixes)))
        (push (list s p o) result)
        ;; Skip optional dot
        (when (and tokens (string= "." (car tokens)))
          (pop tokens))))
    (nreverse result)))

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
