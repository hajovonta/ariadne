;;;; import-export.lisp
;;;; N-Triples, Turtle, N-Quads import/export

(in-package #:ariadne)

;;; ==========================================================================
;;; Blank node labels of importers
;;; ==========================================================================

(defvar *bnode-high-water* (make-hash-table :test 'eq :weakness :key)
  "Graph -> hash table from a label kind (\"anon\", \"list\", \"rdfxml\")
to the last number an importer generated a _:KINDn label with for that
graph. Accessed with *BNODE-HIGH-WATER-LOCK* held. CLEAR-GRAPH drops the
graph's entry.")

(defvar *graph-import-locks* (make-hash-table :test 'eq :weakness :key)
  "Graph -> the lock WITH-GRAPH-IMPORT-LOCK holds for the whole of an
import into that graph. Accessed with *BNODE-HIGH-WATER-LOCK* held.")

(defvar *bnode-high-water-lock* (bt:make-lock "bnode-high-water"))

(defun reserve-bnode-number (g kind counter)
  "The number n of the next blank node label _:KINDn an importer generates
for the graph G: one more than COUNTER or than the last number reserved
for G and KIND, whichever is higher. It is recorded as the last one, so
later imports into G start after it instead of probing past every label
earlier imports generated. Each call returns a number no other call
returned for G and KIND (until CLEAR-GRAPH of G), also across threads;
an importer passes the last number it got as COUNTER, so the numbers of
one import keep growing when CLEAR-GRAPH of G runs during it. This alone
does not make the label free in G, which the importer checks,
and the importers hold WITH-GRAPH-IMPORT-LOCK so that imports into G do
not interleave between that check and the triples they add. With G NIL,
(1+ COUNTER)."
  (if (null g)
      (1+ counter)
      (bt:with-lock-held (*bnode-high-water-lock*)
        (let* ((marks (or (gethash g *bnode-high-water*)
                          (setf (gethash g *bnode-high-water*)
                                (make-hash-table :test 'equal))))
               (n (1+ (max counter (gethash kind marks 0)))))
          (setf (gethash kind marks) n)))))

(defmethod clear-graph :after ((g graph))
  "The first import into G after CLEAR-GRAPH numbers its generated blank
node labels as the first import into a new graph does. An import that
runs while G is cleared keeps numbering after the last number it used,
since each importer passes that number as COUNTER to
RESERVE-BNODE-NUMBER."
  (bt:with-lock-held (*bnode-high-water-lock*)
    (remhash g *bnode-high-water*)))

(defun graph-import-lock (g)
  "The import lock of the graph G (see WITH-GRAPH-IMPORT-LOCK), made at
the first import into G."
  (bt:with-lock-held (*bnode-high-water-lock*)
    (or (gethash g *graph-import-locks*)
        (setf (gethash g *graph-import-locks*)
              (bt:make-recursive-lock "graph-import")))))

(defmacro with-graph-import-lock ((g) &body body)
  "Run BODY holding the import lock of the graph G (nothing with G NIL).
Every importer holds it for the whole import, so imports into one graph
run one after another: an import decides whether a blank node label is
new to G before it adds the triples with the label, and no other import
into G can add the label in between. ADD-TRIPLE does not take this lock,
so other writers to G are not held back. It is a recursive lock, separate
from the GRAPH-LOCK that ADD-TRIPLE takes."
  (let ((graph (gensym "G")) (fn (gensym "BODY")))
    `(let ((,graph ,g))
       (flet ((,fn () ,@body))
         (if ,graph
             (bt:with-recursive-lock-held ((graph-import-lock ,graph)) (,fn))
             (,fn))))))

(defun graph-has-term-p (g term &optional graph-name)
  "True when TERM is the subject, predicate or object of a triple of G, the
name of a named graph of G, or GRAPH-NAME. Uses the indexes of G, read
with the GRAPH-LOCK of G held when G is a GRAPH, since CLEAR-GRAPH (as
SPARQL CLEAR and DROP call it, with that lock held) empties them. The
importers call this with their import lock held, and take GRAPH-LOCK
after it as ADD-TRIPLE does, so the lock order does not change."
  (flet ((has-term-p ()
           (or (equal term graph-name)
               (get-triples g :subject term)
               (get-triples g :object term)
               (get-triples g :predicate term)
               (and (typep g 'graph)
                    (nth-value 1 (gethash term (graph-graph-index g)))))))
    (if (typep g 'graph)
        (with-graph-lock (g) (has-term-p))
        (has-term-p))))

(defun written-bnode-label-p (term)
  "True when TERM is a blank node label (_:x) as the N-Triples tokenizer
returns it."
  (and (stringp term) (> (length term) 1)
       (char= #\_ (char term 0)) (char= #\: (char term 1))))

(defun make-written-bnode-mapper (g reuse-bnode-labels)
  "A function from a term of one N-Triples, N-Quads or JSON-LD document
(one call of an importer) to the term to add to G. A blank node label the
document writes names one node throughout the document: it is kept as
written unless G already has a node with that label when it first occurs,
then it names a fresh _:anonN (RESERVE-BNODE-NUMBER) that is not a label
the document wrote before and not a node of G. A label written later that
equals such a fresh label is in G by then, so it names another fresh
node. Each fresh n is greater than the one before, also when CLEAR-GRAPH
of G runs during the import. Other terms are returned unchanged. With
REUSE-BNODE-LABELS true, every term is returned unchanged (labels are
shared with G)."
  (if reuse-bnode-labels
      #'identity
      (let ((nodes (make-hash-table :test 'equal))
            (generated (make-hash-table :test 'equal))
            (last-number 0))
        (flet ((fresh ()
                 (loop for n = (setf last-number (reserve-bnode-number g "anon" last-number))
                       for label = (format nil "_:anon~D" n)
                       unless (or (gethash label nodes) (graph-has-term-p g label))
                         do (setf (gethash label generated) t)
                            (return label))))
          (lambda (term)
            (if (written-bnode-label-p term)
                (or (gethash term nodes)
                    (setf (gethash term nodes)
                          (if (or (gethash term generated) (graph-has-term-p g term))
                              (fresh)
                              term)))
                term))))))

;;; ==========================================================================
;;; N-Triples Import
;;; ==========================================================================

(defun import-ntriples (g data &key reuse-bnode-labels)
  "Import N-Triples format string into graph G. Blank node labels are per
document as IMPORT-NTRIPLES-STREAM describes."
  (with-input-from-string (s data)
    (import-ntriples-stream g s :reuse-bnode-labels reuse-bnode-labels)))

(defun import-ntriples-stream (g stream &key reuse-bnode-labels)
  "Import N-Triples from a character stream, line by line.
Blank nodes: a label the stream writes (_:x) names one node throughout the
stream. It is kept as written unless G already has a node with that label;
then it names a fresh _:anonN, since the blank nodes of two documents are
different nodes. With REUSE-BNODE-LABELS true the label is always kept, so
it names the node G already has (the behaviour of earlier versions).
Returns the number of triples the stream writes, a triple G already has
included. Each triple is added with ADD-TRIPLE-FAST under the GRAPH-LOCK
of G, so ADD-TRIPLE and REMOVE-TRIPLE calls of other threads on G do not
corrupt its indexes. As with ADD-TRIPLE, each triple new to G fires the
on-match triggers and :add graph events of G and is written to its
transaction log."
  (with-graph-import-lock (g)
    (let ((term (make-written-bnode-mapper g reuse-bnode-labels)))
      (loop for line = (read-line stream nil nil)
            with count fixnum = 0
            while line do
            (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
              (when (and (> (length trimmed) 0)
                         (char/= #\# (char trimmed 0)))
                (multiple-value-bind (subj pred obj)
                    (parse-ntriple-line trimmed)
                  (when (and subj pred obj)
                    (let ((subj (intern-string (funcall term subj)))
                          (pred (intern-string pred))
                          (obj (let ((o (funcall term obj)))
                                 (if (rdf-literal-p o) o (intern-string o)))))
                      (with-graph-lock (g)
                        ;; What ADD-TRIPLE does after adding a new triple
                        (let ((tr (add-triple-fast g subj pred obj)))
                          (when tr
                            (when (graph-triggers g)
                              (check-triggers g tr))
                            (txlog-write g :add subj pred obj)
                            (fire-graph-events g :add subj pred obj)))))
                    (incf count)))))
            finally (return count)))))

(defun import-ntriples-file (g path &key reuse-bnode-labels)
  "Import N-Triples from a file (streaming). Blank node labels are per
file as IMPORT-NTRIPLES-STREAM describes."
  (with-open-file (s path :direction :input :external-format :utf-8)
    (import-ntriples-stream g s :reuse-bnode-labels reuse-bnode-labels)))

(defun parse-ntriple-line (line)
  "Parse a single N-Triples line into subject, predicate, object."
  ;; Remove trailing " ."
  (let ((line (string-right-trim '(#\Space #\Tab) line)))
    (when (and (> (length line) 1)
               (char= #\. (char line (1- (length line)))))
      (setf line (string-right-trim '(#\Space #\Tab)
                                     (subseq line 0 (1- (length line))))))
    (let ((tokens (tokenize-ntriple line)))
      (when (>= (length tokens) 3)
        (values (first tokens) (second tokens) (third tokens))))))

(defun tokenize-ntriple (line)
  "Tokenize an N-Triples line into components."
  (let ((tokens nil)
        (pos 0)
        (len (length line)))
    (flet ((skip-ws ()
             (loop while (and (< pos len)
                              (member (char line pos) '(#\Space #\Tab)))
                   do (incf pos))))
      (loop while (< pos len) do
        (skip-ws)
        (when (< pos len)
          (cond
            ;; URI: <...>
            ((char= #\< (char line pos))
             (let ((end (position #\> line :start (1+ pos))))
               (when end
                 (push (turtle-unescape (subseq line (1+ pos) end)) tokens)
                 (setf pos (1+ end)))))
            ;; Literal: "..."
            ((char= #\" (char line pos))
             (let ((str (parse-ntriple-string line pos)))
               (push (car str) tokens)
               (setf pos (cdr str))))
            ;; Blank node: _:...
            ((and (< (1+ pos) len)
                  (char= #\_ (char line pos))
                  (char= #\: (char line (1+ pos))))
             (let ((end (or (position #\Space line :start pos)
                            len)))
               (push (subseq line pos end) tokens)
               (setf pos end)))
            (t (incf pos))))))
    (nreverse tokens)))

(defun parse-ntriple-string (line start)
  "Parse a quoted string starting at START. Returns (value . end-pos).
Escapes (\\t \\b \\n \\r \\f \\\" \\' \\\\ \\uXXXX \\UXXXXXXXX) are replaced by
their characters."
  (let* ((pos (1+ start))
         (len (length line)))
    ;; Read until the closing quote, skipping escaped characters
    (loop while (and (< pos len) (char/= #\" (char line pos)))
          do (incf pos (if (char= #\\ (char line pos)) 2 1)))
    (setf pos (min pos len))
    ;; Check for type annotation ^^<...> or language tag @...
    (let ((value (turtle-unescape (subseq line (1+ start) pos))))
      (when (< pos len) (incf pos)) ; skip closing quote
      (cond
        ;; Typed literal: "30"^^<xsd:integer>
        ((and (< (1+ pos) len)
              (char= #\^ (char line pos))
              (char= #\^ (char line (1+ pos))))
         (setf pos (+ pos 2))
         (when (and (< pos len) (char= #\< (char line pos)))
           (let ((end (position #\> line :start pos)))
             (when end
               (let ((type-uri (subseq line (1+ pos) end)))
                 (setf pos (1+ end))
                 (setf value (convert-typed-literal value type-uri)))))))
        ;; Language tag: "Alice"@en
        ((and (< pos len) (char= #\@ (char line pos)))
         (let ((end (or (position #\Space line :start pos) len)))
           (setf value (intern-literal value +rdf-langstring+
                                       (string-downcase (subseq line (1+ pos) end))))
           (setf pos end)))
        ;; Plain string
        (t (setf value (intern-literal value +xsd-string+))))
      (cons value pos))))

(defparameter +xsd-whitespace+ '(#\Space #\Tab #\Newline #\Return))

(defun read-xsd-number (s)
  "Read the decimal or floating-point number S (already checked against
the XSD lexical space) with the Lisp reader, without *read-eval*. A
float too large for *read-default-float-format* (1e40 for single
floats) is read as a double float; beyond that the reader signals an
error."
  (let ((*read-eval* nil) (*read-base* 10)
        (s (string-trim +xsd-whitespace+ s)))
    (handler-case (read-from-string s)
      (reader-error ()
        (let ((*read-default-float-format* 'double-float))
          (read-from-string s))))))

(defun convert-typed-literal (value type-uri)
  "Convert a typed literal with the lexical form VALUE (a string) to an
interned rdf-literal. xsd:integer, xsd:decimal, xsd:float, xsd:double
and xsd:boolean literals whose lexical form is in the datatype's lexical
space get their value (a number, T or NIL); any other lexical form is
ill-typed and kept as the value, as for other datatypes. The lexical form
is passed on, so a non-canonical one such as \"01\" or \"1\"^^xsd:boolean
stays a distinct term (INTERN-LITERAL)."
  (flet ((lit (v) (intern-literal v type-uri nil value))
         (read-number (s) (read-xsd-number s)))
    (handler-case
        (cond
          ((search "integer" type-uri)
           (if (cl-ppcre:scan "^\\s*[+-]?[0-9]+\\s*$" value)
               (lit (parse-integer value))
               (lit value)))
          ((search "decimal" type-uri)
           (if (cl-ppcre:scan "^\\s*[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)\\s*$" value)
               (lit (read-number value))
               (lit value)))
          ((or (search "float" type-uri) (search "double" type-uri))
           ;; INF, -INF and NaN are kept as strings, as before
           (if (cl-ppcre:scan "^\\s*[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?\\s*$" value)
               (lit (read-number value))
               (lit value)))
          ((search "boolean" type-uri)
           (cond ((member value '("true" "1") :test #'string=) (lit t))
                 ((member value '("false" "0") :test #'string=) (lit nil))
                 (t (lit value))))
          (t (lit value)))
      (error () (lit value)))))


;;; ==========================================================================
;;; N-Triples Export
;;; ==========================================================================

;;; --------------------------------------------------------------------------
;;; RDF terms as the exporters write them (N-Triples, N-Quads, Turtle)
;;; --------------------------------------------------------------------------

(defun export-bnode-p (term)
  "True when TERM is a blank node: a string starting with _:."
  (and (stringp term) (>= (length term) 2)
       (char= #\_ (char term 0)) (char= #\: (char term 1))))

(defun iriref-forbidden-char-p (c)
  "True for the characters IRIREF of Turtle and N-Triples does not allow
unescaped: #x00-#x20, < > \" { } | ^ ` and backslash."
  (or (<= (char-code c) #x20) (find c "<>\"{}|^`\\")))

(defun absolute-iri-string-p (s)
  "True when the string S starts with an IRI scheme (a letter, then letters,
digits, +, - or ., then a colon) and contains no character IRIREF does not
allow (IRIREF-FORBIDDEN-CHAR-P: whitespace, other characters up to #x20,
< > \" { } | ^ ` and backslash) and no other control character (#x7F-#x9F),
e.g. http://example.org/a, urn:x:y, mailto:a@example.org. The Turtle
export writes such an object string as <S>; it writes a string such as
ID:<1> or C:\\temp, which no IRI reader accepts, as a string literal."
  (and (stringp s)
       (cl-ppcre:scan "^[A-Za-z][A-Za-z0-9+.-]*:" s)
       (notany (lambda (c) (or (iriref-forbidden-char-p c) (<= #x7F (char-code c) #x9F))) s)))

(defun turtle-pn-chars-base-p (c)
  "PN_CHARS_BASE of the Turtle grammar."
  (let ((code (char-code c)))
    (or (char<= #\A c #\Z) (char<= #\a c #\z)
        (<= #xC0 code #xD6) (<= #xD8 code #xF6) (<= #xF8 code #x2FF)
        (<= #x370 code #x37D) (<= #x37F code #x1FFF) (<= #x200C code #x200D)
        (<= #x2070 code #x218F) (<= #x2C00 code #x2FEF) (<= #x3001 code #xD7FF)
        (<= #xF900 code #xFDCF) (<= #xFDF0 code #xFFFD) (<= #x10000 code #xEFFFF))))

(defun turtle-pn-chars-u-p (c)
  "PN_CHARS_U of the Turtle grammar: PN_CHARS_BASE or _."
  (or (char= c #\_) (turtle-pn-chars-base-p c)))

(defun turtle-pn-chars-p (c)
  "PN_CHARS of the Turtle grammar."
  (let ((code (char-code c)))
    (or (turtle-pn-chars-u-p c) (char= c #\-) (char<= #\0 c #\9) (= code #xB7)
        (<= #x300 code #x36F) (<= #x203F code #x2040))))

(defun pn-name-body-p (s start first-char-p)
  "True when S from START is FIRST-CHAR-P of its first character, then
PN_CHARS or dots, not ending in a dot. The common shape of PN_PREFIX,
PN_LOCAL without escapes and BLANK_NODE_LABEL."
  (and (< start (length s))
       (funcall first-char-p (char s start))
       (loop for i from (1+ start) below (length s)
             always (or (turtle-pn-chars-p (char s i)) (char= #\. (char s i))))
       (char/= #\. (char s (1- (length s))))))

(defun blank-node-label-valid-p (label)
  "True when LABEL (with its _:) is a BLANK_NODE_LABEL of Turtle and N-Triples."
  (and (export-bnode-p label)
       (pn-name-body-p label 2 (lambda (c) (or (turtle-pn-chars-u-p c) (char<= #\0 c #\9))))))

(defun turtle-prefix-label-valid-p (label)
  "True when LABEL is a PN_PREFIX (possibly empty)."
  (or (zerop (length label)) (pn-name-body-p label 0 #'turtle-pn-chars-base-p)))

(defun turtle-plain-local-name-p (local)
  "True when LOCAL can be written as the local part of a prefixed name
without escapes: empty, or a first character that is PN_CHARS_U or a
digit, then PN_CHARS or dots, not ending in a dot. Characters such as
: / # % ~ are not accepted, so such IRIs are written in full."
  (or (zerop (length local))
      (pn-name-body-p local 0 (lambda (c) (or (turtle-pn-chars-u-p c) (char<= #\0 c #\9))))))

(defun make-export-bnode-labels (bnodes &key (keep-p #'blank-node-label-valid-p))
  "Return a hash table mapping each blank node of the list BNODES to the
label an exporter writes for it: the node itself when KEEP-P accepts it,
else a generated _:bN that is no other node's label. Nodes are numbered
in STRING< order, so the labels do not depend on the order of BNODES."
  (let* ((nodes (let ((seen (make-hash-table :test 'equal)))
                  ;; An EQUAL hash table: REMOVE-DUPLICATES with STRING=
                  ;; compares every pair of nodes
                  (dolist (b bnodes) (setf (gethash b seen) t))
                  (sort (loop for b being the hash-keys of seen collect b) #'string<)))
         (table (make-hash-table :test 'equal))
         (taken (make-hash-table :test 'equal))
         (n 0))
    (dolist (b nodes)
      (when (funcall keep-p b)
        (setf (gethash b table) b (gethash b taken) t)))
    (dolist (b nodes)
      (unless (gethash b table)
        (let ((label (loop for l = (format nil "_:b~D" (incf n))
                           unless (gethash l taken) return l)))
          (setf (gethash b table) label (gethash label taken) t))))
    table))

(defvar *export-bnode-labels* nil
  "While an exporter runs: the table from MAKE-EXPORT-BNODE-LABELS for
its blank nodes. FORMAT-NT-TERM and FORMAT-NT-RESOURCE write blank nodes
with these labels.")

(defun export-bnode-label (b)
  "The label written for the blank node B: from *EXPORT-BNODE-LABELS*
when it has B, else B itself when it is a valid label, else _:x followed
by the code of each character of B as six hex digits (one-to-one, so
different nodes keep different labels)."
  (or (and *export-bnode-labels* (gethash b *export-bnode-labels*))
      (if (blank-node-label-valid-p b)
          b
          (format nil "_:x~{~6,'0X~}" (map 'list #'char-code (subseq b 2))))))

(defun escape-iri-string (iri)
  "IRI with every character IRIREF does not allow (IRIREF-FORBIDDEN-CHAR-P:
#x00-#x20, < > \" { } | ^ ` and backslash) written as a \\uXXXX escape.
Such a string is not a valid IRI. import-turtle rejects the escapes for a
space, < and > (\\u0020, \\u003C, \\u003E) and reads the other escapes back
as the character; other parsers may reject all of them. The output stays
well-formed up to that IRI."
  (if (notany #'iriref-forbidden-char-p iri)
      iri
      (with-output-to-string (out)
        (loop for c across iri
              do (if (iriref-forbidden-char-p c)
                     (format out "\\u~4,'0X" (char-code c))
                     (write-char c out))))))

(defun format-iri-ref (iri)
  "IRI as <...>, escaped with ESCAPE-IRI-STRING."
  (concatenate 'string "<" (escape-iri-string iri) ">"))

(defun rational-decimal-string (r)
  "xsd:decimal lexical form of the rational R: its exact decimal
expansion when it has a finite one (1/4 is 0.25), else R rounded half up
to 20 digits after the decimal point (1/3 is 0.33333333333333333333).
Always with a decimal point and at least one digit on each side."
  (let* ((den (denominator r))
         (exact-digits (let ((twos 0) (fives 0) (d den))
                         (loop while (evenp d) do (setf d (/ d 2)) (incf twos))
                         (loop while (zerop (mod d 5)) do (setf d (/ d 5)) (incf fives))
                         (and (= d 1) (max twos fives))))
         (digits (or exact-digits 20))
         (scaled (floor (+ (* (abs r) (expt 10 digits)) 1/2))))
    (multiple-value-bind (int frac) (floor scaled (expt 10 digits))
      (let ((frac-str (string-right-trim "0" (format nil "~v,'0D" digits frac))))
        (format nil "~:[~;-~]~D.~A" (and (minusp r) (plusp scaled)) int
                (if (zerop (length frac-str)) "0" frac-str))))))

(defun float-decimal-string (x)
  "xsd:decimal lexical form of the finite float X: the digits Lisp prints
for it (the shortest that read back as X), without an exponent, e.g.
100000000000000000000.0 for 1.0e20."
  (let* ((printed (let ((*read-default-float-format* (type-of x)) (*print-base* 10))
                    (princ-to-string (abs x))))
         (e-pos (position-if (lambda (c) (find c "eEdDfFsSlL")) printed))
         (mantissa (subseq printed 0 e-pos))
         (exponent (if e-pos (parse-integer printed :start (1+ e-pos)) 0))
         (point (or (position #\. mantissa) (length mantissa)))
         (digits (remove #\. mantissa))
         (r (* (parse-integer digits)
               (expt 10 (- exponent (- (length digits) point))))))
    (rational-decimal-string (if (minusp x) (- r) r))))

(defun export-literal-parts (term)
  "The literal TERM as (values lexical-form datatype language), TERM being
an rdf-literal or a bare Lisp value: T and NIL are xsd:boolean true and
false; an integer is xsd:integer; a double float is xsd:double with
CANONICAL-LEXICAL-FORM (1.5, 1.0e40), and INF, -INF, NaN for infinities
and NaN of any float type; another float or a ratio is xsd:decimal
(FLOAT-DECIMAL-STRING, RATIONAL-DECIMAL-STRING), the datatypes SPARQL
DATATYPE gives these values; a string is an xsd:string with itself as
lexical form; any other value is the xsd:string PRINC writes for it. An
rdf-literal keeps its lexical form (LITERAL-LEXICAL-FORM); one without a
datatype is an xsd:string."
  (cond ((rdf-literal-p term)
         (values (literal-lexical-form term)
                 (or (rdf-literal-datatype term) +xsd-string+)
                 (rdf-literal-language term)))
        ((eq term t) (values "true" +xsd-boolean+ nil))
        ((null term) (values "false" +xsd-boolean+ nil))
        ((integerp term) (values (canonical-lexical-form term) +xsd-integer+ nil))
        ((floatp term)
         (cond ((#+sbcl sb-ext:float-nan-p #-sbcl (lambda (x) (/= x x)) term)
                (values "NaN" +xsd-double+ nil))
               ((> (abs term) (if (typep term 'double-float)
                                  most-positive-double-float
                                  most-positive-single-float))
                (values (if (plusp term) "INF" "-INF") +xsd-double+ nil))
               ((typep term 'double-float)
                (values (canonical-lexical-form term) +xsd-double+ nil))
               (t (values (float-decimal-string term) +xsd-decimal+ nil))))
        ((rationalp term) (values (rational-decimal-string term) +xsd-decimal+ nil))
        ((stringp term) (values term +xsd-string+ nil))
        (t (values (princ-to-string term) +xsd-string+ nil))))

(defun export-ntriples (g)
  "Export graph as N-Triples format string. Subjects and predicates are
IRIs or blank nodes, objects as FORMAT-NT-TERM writes them; blank nodes
keep their labels when they are valid N-Triples labels, others get a
generated _:bN."
  (let* ((triples (get-triples g))
         (*export-bnode-labels* (make-export-bnode-labels (export-triples-bnodes triples))))
    (with-output-to-string (s)
      (dolist (tr triples)
        (format s "~A ~A ~A .~%"
                (format-nt-resource (triple-subject tr))
                (format-nt-resource (triple-predicate tr))
                (format-nt-term (triple-object tr)))))))

(defun export-triples-bnodes (triples &optional graph-names)
  "Blank nodes among the subjects, predicates and objects of TRIPLES and
in the list GRAPH-NAMES."
  (let ((seen (make-hash-table :test 'equal)))
    (flet ((note (x) (when (export-bnode-p x) (setf (gethash x seen) t))))
      (dolist (tr triples)
        (note (triple-subject tr)) (note (triple-predicate tr)) (note (triple-object tr)))
      (mapc #'note graph-names))
    (loop for b being the hash-keys of seen collect b)))

(defun format-nt-resource (term)
  "Format a subject, predicate or graph name for N-Triples / N-Quads: a
blank node as its label (EXPORT-BNODE-LABEL), anything else as an IRI
<...> (ESCAPE-IRI-STRING; a non-string as PRINC writes it)."
  (cond
    ((export-bnode-p term) (export-bnode-label term))
    ((stringp term) (format-iri-ref term))
    (t (format-iri-ref (princ-to-string term)))))

(defun escape-nt-string (s)
  "Escape a string for an N-Triples, Turtle or SPARQL string literal
between double quotes: backslash, double quote, newline, return and tab
as \\\\ \\\" \\n \\r \\t, other control characters (#x00-#x1F, #x7F) as
\\uXXXX."
  (with-output-to-string (out)
    (loop for c across s do
      (case c
        (#\\ (write-string "\\\\" out))
        (#\" (write-string "\\\"" out))
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (#\Tab (write-string "\\t" out))
        (t (if (or (< (char-code c) #x20) (= (char-code c) #x7F))
               (format out "\\u~4,'0X" (char-code c))
               (write-char c out)))))))

(defun format-nt-term (term)
  "Format an object for N-Triples output. An rdf-literal, T, NIL or a
number is a literal (EXPORT-LITERAL-PARTS: the lexical form, with @lang,
or ^^<datatype> unless the datatype is xsd:string); a blank node is its
label (EXPORT-BNODE-LABEL); any other string is an IRI, as Ariadne
stores IRIs as strings; another value is an xsd:string literal."
  (cond
    ((export-bnode-p term) (export-bnode-label term))
    ((stringp term) (format-iri-ref term))
    (t
     (multiple-value-bind (lexical datatype language) (export-literal-parts term)
       (cond
         (language (format nil "\"~A\"@~A" (escape-nt-string lexical) language))
         ((equal datatype +xsd-string+) (format nil "\"~A\"" (escape-nt-string lexical)))
         (t (format nil "\"~A\"^^~A" (escape-nt-string lexical) (format-iri-ref datatype))))))))

;;; ==========================================================================
;;; Turtle Import (simplified)
;;; ==========================================================================

;;; ==========================================================================
;;; Turtle Validation
;;; ==========================================================================

(defun validate-uri-token (tok)
  "Signal error if URI token contains invalid characters or escapes."
  (let ((uri (subseq tok 1 (1- (length tok)))))
    ;; No character escapes allowed in URIs (only \uXXXX and \UXXXXXXXX)
    (let ((i 0))
      (loop while (< i (length uri)) do
        (let ((c (char uri i)))
          (when (member c '(#\Space #\{ #\} #\| #\^ #\` #\< #\>))
            (error "Invalid character in URI: ~A" tok))
          (when (char= c #\\)
            (if (>= (1+ i) (length uri))
                (error "Trailing backslash in URI: ~A" tok)
                (let ((next (char uri (1+ i))))
                  (cond
                    ((char= next #\u)
                     (when (or (> (+ i 6) (length uri))
                               (not (every (lambda (c) (digit-char-p c 16))
                                           (coerce (subseq uri (+ i 2) (min (+ i 6) (length uri))) 'list))))
                       (error "Bad \\u escape in URI: ~A" tok))
                     ;; Check resolved char is valid in URI
                     (let ((code (parse-integer (subseq uri (+ i 2) (+ i 6)) :radix 16)))
                       (when (member (code-char code) '(#\Space #\< #\>))
                         (error "URI escape resolves to invalid character: ~A" tok)))
                     (incf i 5))
                    ((char= next #\U)
                     (when (or (> (+ i 10) (length uri))
                               (not (every (lambda (c) (digit-char-p c 16))
                                           (coerce (subseq uri (+ i 2) (min (+ i 10) (length uri))) 'list))))
                       (error "Bad \\U escape in URI: ~A" tok))
                     (let ((code (parse-integer (subseq uri (+ i 2) (+ i 10)) :radix 16)))
                       (when (member (code-char code) '(#\Space #\< #\>))
                         (error "URI escape resolves to invalid character: ~A" tok)))
                     (incf i 9))
                    (t (error "Only \\u and \\U escapes allowed in URIs: ~A" tok)))))))
        (incf i)))))

(defun validate-escape-sequences (str start end)
  "Signal error on invalid escape sequences in string content."
  (let ((i start))
    (loop while (< i end) do
      (cond
        ((char= #\\ (char str i))
         (if (>= (1+ i) end)
             (error "Trailing backslash in string")
             (let ((next (char str (1+ i))))
               (unless (member next '(#\t #\n #\r #\\ #\" #\' #\u #\U #\b #\f))
                 (error "Invalid escape sequence: \\~C" next))
               (when (char= next #\u)
                 (when (or (> (+ i 6) end)
                           (not (every (lambda (c) (digit-char-p c 16))
                                       (coerce (subseq str (+ i 2) (min (+ i 6) end)) 'list))))
                   (error "Bad \\u escape")))
               (when (char= next #\U)
                 (when (or (> (+ i 10) end)
                           (not (every (lambda (c) (digit-char-p c 16))
                                       (coerce (subseq str (+ i 2) (min (+ i 10) end)) 'list))))
                   (error "Bad \\U escape")))
               (incf i))))  ; skip past escaped char
        (t nil))
      (incf i))))

(defun turtle-unescape (str)
  "Process Turtle escape sequences in a string."
  (if (not (position #\\ str))
      str
      (with-output-to-string (out)
        (let ((i 0) (len (length str)))
          (loop while (< i len) do
            (let ((ch (char str i)))
              (if (and (char= ch #\\) (< (1+ i) len))
                  (let ((next (char str (1+ i))))
                    (case next
                      (#\t (write-char #\Tab out))
                      (#\n (write-char #\Newline out))
                      (#\r (write-char #\Return out))
                      (#\b (write-char #\Backspace out))
                      (#\f (write-char #\Page out))
                      (#\\ (write-char #\\ out))
                      (#\" (write-char #\" out))
                      (#\' (write-char #\' out))
                      (#\u (let ((cp (parse-integer str :start (+ i 2) :end (min (+ i 6) len) :radix 16)))
                             (write-char (code-char cp) out))
                           (incf i 4))
                      (#\U (let ((cp (parse-integer str :start (+ i 2) :end (min (+ i 10) len) :radix 16)))
                             (write-char (code-char cp) out))
                           (incf i 8))
                      (otherwise (write-char ch out) (write-char next out)))
                    (incf i 2))
                  (progn (write-char ch out) (incf i)))))))))


(defun validate-number-token (tok)
  "Signal error if token looks like a number but is malformed."
  ;; Reject double signs like +-1
  (when (and (>= (length tok) 2)
             (member (char tok 0) '(#\+ #\-))
             (member (char tok 1) '(#\+ #\-)))
    (error "Malformed numeric literal: ~A" tok))
  (unless (or (cl-ppcre:scan "^[+-]?[0-9]+$" tok)
              (cl-ppcre:scan "^[+-]?[0-9]*\\.[0-9]+$" tok)
              (cl-ppcre:scan "^[+-]?[0-9]+\\.[0-9]*$" tok)
              (cl-ppcre:scan "^[+-]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)[eE][+-]?[0-9]+$" tok))
    (error "Malformed numeric literal: ~A" tok)))

(defun validate-lang-tag (tag)
  "Signal error if language tag is invalid."
  (unless (cl-ppcre:scan "^[a-zA-Z]+(-[a-zA-Z0-9]+)*$" tag)
    (error "Invalid language tag: @~A" tag)))

(defun validate-pname (token prefixes)
  "Signal error if prefixed name is invalid."
  (let ((colon-pos (position #\: token)))
    (when colon-pos
      (let ((prefix-part (subseq token 0 colon-pos))
            (local-part (subseq token (1+ colon-pos))))
        ;; Prefix must not start or end with dot
        (when (and (> (length prefix-part) 0)
                   (or (char= #\. (char prefix-part 0))
                       (char= #\. (char prefix-part (1- (length prefix-part))))))
          (error "Invalid prefix name: ~A" token))
        ;; Local name must not start with dash
        (when (and (> (length local-part) 0)
                   (char= #\- (char local-part 0)))
          (error "Local name cannot start with dash: ~A" token))
        ;; Reject ~ unescaped in local name (but \~ is valid escape)
        (let ((i 0))
          (loop while (< i (length local-part)) do
            (cond
              ((char= #\\ (char local-part i)) (incf i)) ; skip escaped char
              ((or (char= #\~ (char local-part i))
                   (char= #\^ (char local-part i)))
               (error "Unescaped special char in local name: ~A" token)))
            (incf i)))
        ;; Reject \\u in local name (not valid pname escape)
        (when (search "\\u" local-part)
          (error "\\u escape not valid in prefixed name: ~A" token))
        ;; Validate %-escapes: must be %HH
        (let ((i 0))
          (loop while (< i (length local-part)) do
            (when (char= #\% (char local-part i))
              (when (or (> (+ i 3) (length local-part))
                        (not (digit-char-p (char local-part (+ i 1)) 16))
                        (not (digit-char-p (char local-part (+ i 2)) 16)))
                (error "Bad %%-escape in local name: ~A" token)))
            (incf i)))
        ;; Check prefix is defined (only when prefixes table provided)
        (when prefixes
          (let ((prefix-key (concatenate 'string prefix-part ":")))
            (when (and (not (gethash prefix-key prefixes))
                       (not (string= prefix-part ""))
                       (not (string= prefix-part "_")))  ; _: is blank node, not prefix
              (error "Undefined prefix: ~A" prefix-key))))))))

(defun validate-prefix-decl (name)
  "Validate a prefix name in @prefix declaration."
  (let ((body (if (and (> (length name) 0)
                       (char= #\: (char name (1- (length name)))))
                  (subseq name 0 (1- (length name)))
                  name)))
    (when (> (length body) 0)
      (when (not (alpha-char-p (char body 0)))
        (error "Prefix name must start with letter: ~A" name))
      (when (char= #\. (char body (1- (length body))))
        (error "Prefix name cannot end with dot: ~A" name)))))

;;; ==========================================================================
;;; Turtle Import
;;; ==========================================================================

(defun import-turtle (g data &key (bnode-counter-start 0) graph-name base-uri
                                  reuse-bnode-labels)
  "Import Turtle format string into graph G.
Tokenizes the entire input then processes token stream.

Blank nodes: a label the document writes (_:x) names one node throughout
the document. It is kept as written unless G already has a node with that
label; then it names a fresh _:anonN instead, since the blank nodes of two
documents are different nodes. With REUSE-BNODE-LABELS true the label is
always kept, so it names the node G already has (the behaviour of earlier
versions). [ ] and ( ) nodes get labels _:anonN and _:listN, with n
greater than BNODE-COUNTER-START and than every n generated before for G,
skipping labels the document writes and nodes G has. GRAPH-NAME puts
every triple of the document into that named graph. Imports into one
graph run one after another (WITH-GRAPH-IMPORT-LOCK), so the blank nodes
of documents imported by concurrent threads stay apart too."
  (let ((prefixes (make-hash-table :test 'equal))
        (tokens (turtle-tokenize data)))
    (with-graph-import-lock (g)
      (turtle-parse-tokens g tokens prefixes bnode-counter-start graph-name base-uri
                           reuse-bnode-labels))))

(defun turtle-tokenize (data)
  "Tokenize Turtle input into a flat list of tokens.
Handles quoted strings, URIs, and punctuation (; , .)."
  (let ((tokens nil)
        (pos 0)
        (len (length data)))
    (flet ((skip-ws ()
             (loop while (and (< pos len)
                              (member (char data pos) '(#\Space #\Tab #\Newline #\Return)))
                   do (incf pos)))
           (skip-comment ()
             (loop while (and (< pos len) (char/= #\Newline (char data pos)))
                   do (incf pos))))
      (loop while (< pos len) do
        (skip-ws)
        (when (< pos len)
          (let ((ch (char data pos)))
            (cond
              ;; Comment
              ((char= ch #\#) (skip-comment))
              ;; Punctuation (. is only punctuation if followed by whitespace/EOF/newline)
              ((member ch '(#\; #\, #\( #\) #\[ #\]))
               (push (string ch) tokens)
               (incf pos))
              ((char= ch #\.)
               (if (or (>= (1+ pos) len)
                       (member (char data (1+ pos)) '(#\Space #\Tab #\Newline #\Return)))
                   (progn (push (string ch) tokens) (incf pos))
                   ;; Dot is part of a token (e.g. prefixed name with dots)
                   (let ((start pos))
                     (loop while (and (< pos len)
                                      (not (member (char data pos)
                                                   '(#\Space #\Tab #\Newline #\Return
                                                     #\; #\,))))
                           do (if (and (char= (char data pos) #\.)
                                       (or (>= (1+ pos) len)
                                           (member (char data (1+ pos))
                                                   '(#\Space #\Tab #\Newline #\Return))))
                                  (return)
                                  (incf pos)))
                     (when (> pos start)
                       (push (subseq data start pos) tokens)))))
              ;; URI <...>
              ((char= ch #\<)
               (let ((end (position #\> data :start (1+ pos))))
                 (if end
                     (let ((tok (subseq data pos (1+ end))))
                       (validate-uri-token tok)
                       (push tok tokens)
                       (setf pos (1+ end)))
                     (error "Unterminated URI"))))
              ;; String — check for long literals first (""" or ''')
              ((char= ch #\")
               (let ((start pos))
                 (if (and (< (+ pos 2) len)
                          (char= #\" (char data (1+ pos)))
                          (char= #\" (char data (+ pos 2))))
                     ;; Long literal """..."""
                     (progn
                       (incf pos 3) ; skip opening """
                       (let ((found nil))
                         (loop while (< pos len) do
                           (if (and (<= (+ pos 2) len)
                                    (char= #\" (char data pos))
                                    (< (1+ pos) len)
                                    (char= #\" (char data (1+ pos)))
                                    (< (+ pos 2) len)
                                    (char= #\" (char data (+ pos 2))))
                               (progn (incf pos 3) (setf found t) (return))
                               (progn
                                 (when (and (< pos len) (char= #\\ (char data pos)))
                                   (incf pos))
                                 (incf pos))))
                         (unless found
                           (error "Unterminated long string literal"))))
                     ;; Short literal "..."
                     (progn
                       (incf pos) ; skip opening "
                       (loop while (and (< pos len) (char/= #\" (char data pos)))
                             do (when (char= #\\ (char data pos)) (incf pos))
                                (incf pos))
                       (if (< pos len)
                           (incf pos) ; skip closing "
                           (error "Unclosed string literal in Turtle input"))))
                 ;; Validate escape sequences in the string body
                 (let ((q-len (if (and (>= (- pos start) 6)
                                       (char= #\" (char data (1+ start)))
                                       (char= #\" (char data (+ start 2))))
                                  3 1)))
                   (validate-escape-sequences data (+ start q-len) (- pos q-len)))
                 ;; Check for ^^type or @lang suffix
                 (when (and (< (1+ pos) len)
                            (char= #\^ (char data pos))
                            (char= #\^ (char data (1+ pos))))
                   (incf pos 2)
                   (if (and (< pos len) (char= #\< (char data pos)))
                       (let ((end (position #\> data :start pos)))
                         (when end (setf pos (1+ end))))
                       (loop while (and (< pos len)
                                        (not (member (char data pos)
                                                     '(#\Space #\Tab #\Newline #\Return
                                                       #\. #\; #\, #\( #\) #\[ #\]))))
                             do (incf pos))))
                 (when (and (< pos len) (char= #\@ (char data pos)))
                   ;; Check not also ^^
                   (let ((lang-start (1+ pos)))
                     (loop while (and (< pos len)
                                      (not (member (char data pos)
                                                   '(#\Space #\Tab #\Newline #\Return
                                                     #\. #\; #\,))))
                           do (incf pos))
                     (validate-lang-tag (subseq data lang-start pos))))
                 ;; Reject both @lang and ^^type
                 (let ((tok (subseq data start pos)))
                   (when (and (search "@" tok) (search "^^" tok)
                              (< (position #\@ tok :start 1) (search "^^" tok)))
                     (error "Literal cannot have both language tag and datatype: ~A" tok))
                   (push tok tokens))))
              ;; Single-quoted strings (also check for long ''')
              ((char= ch #\')
               (let ((start pos))
                 (if (and (< (+ pos 2) len)
                          (char= #\' (char data (1+ pos)))
                          (char= #\' (char data (+ pos 2))))
                     ;; Long literal '''...'''
                     (progn
                       (incf pos 3)
                       (let ((found nil))
                         (loop while (< pos len) do
                           (if (and (<= (+ pos 2) len)
                                    (char= #\' (char data pos))
                                    (< (1+ pos) len)
                                    (char= #\' (char data (1+ pos)))
                                    (< (+ pos 2) len)
                                    (char= #\' (char data (+ pos 2))))
                               (progn (incf pos 3) (setf found t) (return))
                               (progn
                                 (when (and (< pos len) (char= #\\ (char data pos)))
                                   (incf pos))
                                 (incf pos))))
                         (unless found
                           (error "Unterminated long string literal"))))
                     ;; Short literal '...'
                     (progn
                       (incf pos)
                       (loop while (and (< pos len) (char/= #\' (char data pos)))
                             do (when (char= #\\ (char data pos)) (incf pos))
                                (incf pos))
                       (if (< pos len)
                           (incf pos)
                           (error "Unclosed string literal"))))
                 ;; Validate escapes
                 (let ((q-len (if (and (>= (- pos start) 6)
                                       (char= #\' (char data (1+ start)))
                                       (char= #\' (char data (+ start 2))))
                                  3 1)))
                   (validate-escape-sequences data (+ start q-len) (- pos q-len)))
                 ;; Check for ^^type or @lang suffix
                 (when (and (< (1+ pos) len)
                            (char= #\^ (char data pos))
                            (char= #\^ (char data (1+ pos))))
                   (incf pos 2)
                   (if (and (< pos len) (char= #\< (char data pos)))
                       (let ((end (position #\> data :start pos)))
                         (when end (setf pos (1+ end))))
                       (loop while (and (< pos len)
                                        (not (member (char data pos)
                                                     '(#\Space #\Tab #\Newline #\Return
                                                       #\. #\; #\, #\( #\) #\[ #\]))))
                             do (incf pos))))
                 (when (and (< pos len) (char= #\@ (char data pos)))
                   (let ((lang-start (1+ pos)))
                     (loop while (and (< pos len)
                                      (not (member (char data pos)
                                                   '(#\Space #\Tab #\Newline #\Return
                                                     #\. #\; #\,))))
                           do (incf pos))
                     (validate-lang-tag (subseq data lang-start pos))))
                 (push (subseq data start pos) tokens)))
              ;; @prefix / @base
              ((char= ch #\@)
               (let ((start pos))
                 (loop while (and (< pos len)
                                  (not (member (char data pos)
                                               '(#\Space #\Tab #\Newline #\Return))))
                       do (incf pos))
                 (push (subseq data start pos) tokens)))
              ;; Blank node _:...
              ((and (char= ch #\_) (< (1+ pos) len) (char= #\: (char data (1+ pos))))
               (let ((start pos))
                 ;; Read including dots (don't stop at dot); # starts a comment
                 (loop while (and (< pos len)
                                  (not (member (char data pos)
                                               '(#\Space #\Tab #\Newline #\Return
                                                 #\; #\, #\( #\) #\[ #\] #\#))))
                       do (incf pos))
                 (let ((tok (subseq data start pos)))
                   ;; Check if label ends with dot — invalid per W3C
                   (when (and (> (length tok) 2)
                              (char= #\. (char tok (1- (length tok)))))
                     (error "Blank node label cannot end with dot: ~A" tok))
                   (push tok tokens))))
              ;; Other token (prefixed name, number, etc.)
              (t
               (let ((start pos))
                 (loop while (< pos len) do
                   (let ((c (char data pos)))
                     (cond
                       ((member c '(#\Space #\Tab #\Newline #\Return
                                    #\; #\, #\( #\) #\[ #\]))
                        (return))
                       ;; An unescaped # starts a comment, also right
                       ;; after a prefixed name (p:o#comment)
                       ((char= c #\#)
                        (return))
                       ;; Backslash escape: skip next char
                       ((char= c #\\)
                        (incf pos)
                        (when (< pos len) (incf pos)))
                       ;; Dot: stop only if followed by ws/punct/EOF
                       ((char= c #\.)
                        (if (or (>= (1+ pos) len)
                                (member (char data (1+ pos))
                                        '(#\Space #\Tab #\Newline #\Return
                                          #\; #\, #\( #\) #\[ #\])))
                            (return)
                            (incf pos)))
                       (t (incf pos)))))
                 (when (> pos start)
                   (push (subseq data start pos) tokens)))))))))
    (nreverse tokens)))

(defvar *turtle-taken-bnode-label-p* nil
  "Bound by TURTLE-PARSE-TOKENS to a function of one blank node label that
is true when import-turtle must not generate that label for a [ ] or ( )
node: the document writes the label, or the target graph already has a
node (or graph name) with it.")

(defvar *turtle-target-graph* nil
  "Bound by TURTLE-PARSE-TOKENS to the graph import-turtle adds to.")

(defvar *turtle-graph-name* nil
  "Bound by TURTLE-PARSE-TOKENS to the :graph-name of import-turtle, the
named graph every triple of the document goes into (NIL for none).")

(defvar *turtle-written-bnode-node* nil
  "Bound by TURTLE-PARSE-TOKENS to a function from a blank node label the
document writes (_:x) to the blank node it names in the target graph.")

(defvar *turtle-last-bnode-numbers* nil
  "Bound by TURTLE-PARSE-TOKENS to a hash table from a label kind (\"anon\",
\"list\") to the last number TURTLE-FRESH-BNODE-LABEL used in this import.")

(defun turtle-fresh-bnode-label (kind counter)
  "Return a label _:KINDn that *TURTLE-TAKEN-BNODE-LABEL-P* does not
reject, and that n as the second value. n is greater than COUNTER, than
every number this import used before for KIND (*TURTLE-LAST-BNODE-NUMBERS*),
also when CLEAR-GRAPH of the graph runs during the import, and than every
number generated before for *TURTLE-TARGET-GRAPH* and KIND
(RESERVE-BNODE-NUMBER). For the first import into a graph and without
clashes this is _:KIND(COUNTER+1), the label import-turtle always made."
  (let ((last (if *turtle-last-bnode-numbers*
                  (max counter (gethash kind *turtle-last-bnode-numbers* 0))
                  counter)))
    (loop
      (setf last (reserve-bnode-number *turtle-target-graph* kind last))
      (when *turtle-last-bnode-numbers*
        (setf (gethash kind *turtle-last-bnode-numbers*) last))
      (let ((label (format nil "_:~A~D" kind last)))
        (unless (and *turtle-taken-bnode-label-p*
                     (funcall *turtle-taken-bnode-label-p* label))
          (return (values label last)))))))

(defmacro turtle-next-bnode-label (kind counter-place)
  "A fresh blank node label _:KINDn (TURTLE-FRESH-BNODE-LABEL); sets
COUNTER-PLACE to its n."
  (let ((label (gensym "LABEL")) (counter (gensym "COUNTER")))
    `(multiple-value-bind (,label ,counter)
         (turtle-fresh-bnode-label ,kind ,counter-place)
       (setf ,counter-place ,counter)
       ,label)))

(defun parse-bnode-contents (g toks prefixes anon-counter bnode &optional base-uri)
  "Parse predicate-object pairs inside a blank node [...]. Returns (toks anon-counter)."
  (loop while (and toks (not (string= "]" (car toks)))) do
    (let ((bp (turtle-resolve (pop toks) prefixes base-uri))
          (bo nil))
      (cond
        ;; Object is a collection
        ((and toks (string= "(" (car toks)))
         (pop toks)
         (let ((r (parse-collection g toks prefixes anon-counter base-uri)))
           (setf toks (first r) anon-counter (second r) bo (third r))))
        ;; Object is a blank node
        ((and toks (string= "[" (car toks)))
         (pop toks)
         (let ((inner (turtle-next-bnode-label "anon" anon-counter)))
           (setf bo inner)
           (if (and toks (string= "]" (car toks)))
               (pop toks)
               (progn
                 (multiple-value-bind (new-toks new-ac)
                     (parse-bnode-contents g toks prefixes anon-counter inner base-uri)
                   (setf toks new-toks anon-counter new-ac))
                 (when (and toks (string= "]" (car toks))) (pop toks))))))
        ;; Simple object
        (toks (setf bo (turtle-resolve (pop toks) prefixes base-uri))))
      (when (and bp bo) (add-triple g bnode bp bo :graph-name *turtle-graph-name*))
      ;; Handle , for multiple objects
      (loop while (and toks (string= "," (car toks))) do
        (pop toks)
        (let ((extra nil))
          (cond
            ((and toks (string= "(" (car toks)))
             (pop toks)
             (let ((r (parse-collection g toks prefixes anon-counter base-uri)))
               (setf toks (first r) anon-counter (second r) extra (third r))))
            ((and toks (string= "[" (car toks)))
             (pop toks)
             (let ((inner (turtle-next-bnode-label "anon" anon-counter)))
               (setf extra inner)
               (if (and toks (string= "]" (car toks)))
                   (pop toks)
                   (progn
                     (multiple-value-bind (new-toks new-ac)
                         (parse-bnode-contents g toks prefixes anon-counter inner base-uri)
                       (setf toks new-toks anon-counter new-ac))
                     (when (and toks (string= "]" (car toks))) (pop toks))))))
            (toks (setf extra (turtle-resolve (pop toks) prefixes base-uri))))
          (when (and bp extra) (add-triple g bnode bp extra :graph-name *turtle-graph-name*))))
      (when (and toks (string= ";" (car toks))) (pop toks))))
  (values toks anon-counter))

(defun parse-collection (g toks prefixes anon-counter &optional base-uri)
  "Parse an RDF collection from token stream (after opening paren consumed).
Returns (remaining-toks anon-counter list-head-node)."
  (let* ((rdf-first "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")
         (rdf-rest "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest")
         (rdf-nil "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil")
         (head nil)
         (prev nil))
    (loop while (and toks (not (string= ")" (car toks)))) do
      (let ((node (turtle-next-bnode-label "list" anon-counter))
            (item nil))
        (unless head (setf head node))
        (when prev (add-triple g prev rdf-rest node :graph-name *turtle-graph-name*))
        (cond
          ;; Nested collection
          ((string= "(" (car toks))
           (pop toks)
           (let ((result (parse-collection g toks prefixes anon-counter base-uri)))
             (setf toks (first result) anon-counter (second result) item (third result))))
          ;; Blank node property list
          ((string= "[" (car toks))
           (pop toks)
           (let ((bnode (turtle-next-bnode-label "anon" anon-counter)))
             (setf item bnode)
             (if (and toks (string= "]" (car toks)))
                 (pop toks)
                 (progn
                   (multiple-value-bind (new-toks new-ac)
                       (parse-bnode-contents g toks prefixes anon-counter bnode base-uri)
                     (setf toks new-toks anon-counter new-ac))
                   (when (and toks (string= "]" (car toks))) (pop toks))))))
          ;; Simple value
          (t (setf item (turtle-resolve (pop toks) prefixes base-uri))))
        (add-triple g node rdf-first item :graph-name *turtle-graph-name*)
        (setf prev node)))
    (when prev (add-triple g prev rdf-rest rdf-nil :graph-name *turtle-graph-name*))
    (unless head (setf head rdf-nil))
    (when (and toks (string= ")" (car toks))) (pop toks))
    (list toks anon-counter head)))

(defun turtle-parse-tokens (g tokens prefixes &optional (anon-start 0) graph-name initial-base-uri
                                                    reuse-bnode-labels)
  "Parse a token stream into triples. Uses a context stack for nested blank nodes.
A blank node label the document writes names a node of its own (see
IMPORT-TURTLE), or with REUSE-BNODE-LABELS the node of G with that label."
  (let ((toks tokens)
        (subject nil)
        (predicate nil)
        (base-uri initial-base-uri)
        (anon-counter anon-start)
        (had-predicate nil)
        (expect-punct nil)
        (bracket-depth 0)
        (context-stack nil)
        (document-bnode-labels (make-hash-table :test 'equal))
        (written-nodes (make-hash-table :test 'equal))
        ;; Dynamic bindings for this call, the function ones set below
        (*turtle-taken-bnode-label-p* nil)
        (*turtle-written-bnode-node* nil)
        (*turtle-target-graph* g)
        (*turtle-last-bnode-numbers* (make-hash-table :test 'equal))
        (*turtle-graph-name* graph-name))
    ;; Reject N3/TriG tokens at top level; collect the blank node labels
    ;; the document writes, which generated labels must not reuse
    (dolist (tok tokens)
      (when (and (> (length tok) 1) (char= #\_ (char tok 0)) (char= #\: (char tok 1)))
        (setf (gethash tok document-bnode-labels) t))
      (when (or (string= tok "=") (string= tok "=>") (string= tok "<=")
                (and (> (length tok) 0) (char= #\{ (char tok 0)))
                (string-equal tok "@forSome") (string-equal tok "@forAll")
                (string-equal tok "@keywords")
                (string= tok "is") (string= tok "of"))
        (error "N3/TriG syntax not valid in Turtle: ~A" tok)))
    ;; A label generated for [ ] or ( ) is never written in the document
    ;; and never a node already in G (or the target graph name)
    (setf *turtle-taken-bnode-label-p*
          (lambda (label)
            (or (gethash label document-bnode-labels)
                (graph-has-term-p g label graph-name))))
    ;; A label the document writes names the same node everywhere in the
    ;; document. The blank nodes of another document are other nodes, so
    ;; when G already has the label (from an earlier import, say), the
    ;; label stands for a fresh _:anonN, decided at its first occurrence,
    ;; before this import adds anything with it.
    (setf *turtle-written-bnode-node*
          (lambda (label)
            (or (gethash label written-nodes)
                (setf (gethash label written-nodes)
                      (if (and (not reuse-bnode-labels) (graph-has-term-p g label))
                          (values (turtle-fresh-bnode-label "anon" anon-start))
                          label)))))
    (loop while toks do
      (let ((tok (car toks)))
        (cond
          ;; @prefix
          ((string-equal tok "@prefix")
           (unless (string= tok "@prefix")
             (error "@prefix must be lowercase: ~A" tok))
           (pop toks)
           (let ((prefix-name (pop toks))
                 (uri (pop toks)))
             (unless (and prefix-name (> (length prefix-name) 0)
                          (char= #\: (char prefix-name (1- (length prefix-name)))))
               (error "Malformed @prefix declaration"))
             (unless (and uri (> (length uri) 1) (char= #\< (char uri 0)))
               (error "Malformed @prefix: missing URI"))
             (validate-prefix-decl prefix-name)
             (setf (gethash prefix-name prefixes) (turtle-iri uri base-uri))
             (when (and toks (string= "." (car toks)))
               (pop toks))))
          ;; @base
          ((string-equal tok "@base")
           (unless (string= tok "@base")
             (error "@base must be lowercase: ~A" tok))
           (pop toks)
           (let ((uri (pop toks)))
             (unless (and uri (> (length uri) 1) (char= #\< (char uri 0)))
               (error "Malformed @base: missing URI"))
             (setf base-uri (turtle-iri uri base-uri))
             (when (and toks (string= "." (car toks)))
               (pop toks))))
          ;; SPARQL-style PREFIX (no dot after)
          ((string-equal tok "PREFIX")
           (pop toks)
           (let ((prefix-name (pop toks))
                 (uri (pop toks)))
             (when (and prefix-name uri)
               (setf (gethash prefix-name prefixes) (turtle-iri uri base-uri)))))
          ;; SPARQL-style BASE (no dot after)
          ((string-equal tok "BASE")
           (pop toks)
           (let ((uri (pop toks)))
             (when uri
               (setf base-uri (turtle-iri uri base-uri)))
             ;; SPARQL BASE must NOT have trailing dot
             (when (and toks (string= "." (car toks)))
               (error "SPARQL BASE must not end with dot"))))
          ;; "."  — end of statement
          ((string= tok ".")
           (pop toks)
           ;; Dot is not valid inside blank node property lists
           (when (> bracket-depth 0)
             (error "Unexpected dot inside blank node property list"))
           (when (and (null subject) (null predicate) (not had-predicate))
             (error "Unexpected dot without statement"))
           (when (and subject (null predicate) (not had-predicate))
             (error "Incomplete statement: subject without predicate"))
           (setf subject nil predicate nil had-predicate nil expect-punct nil))
          ;; ";" — same subject, new predicate
          ((string= tok ";")
           (pop toks)
           (setf predicate nil had-predicate t expect-punct nil)
           ;; Trailing ; without next predicate — check for dot or EOF
           (when (or (null toks) (string= "." (car toks)))
             ;; Trailing ; before . is allowed in Turtle
             nil))
          ;; "]" — closing blank node, restore context
          ((string= tok "]")
           (pop toks)
           (decf bracket-depth)
           (let ((bnode subject))
             (if context-stack
                 (let ((ctx (pop context-stack)))
                   (setf subject (first ctx)
                         predicate (second ctx)
                         had-predicate (third ctx))
                   ;; The blank node fills the role in the outer context
                   (cond
                     ;; Was in subject position
                     ((and (null subject) (null predicate))
                      (setf subject bnode had-predicate t expect-punct nil))
                     ;; Was in object position (subject+predicate were set)
                     ((and subject predicate)
                      (add-triple g subject predicate bnode :graph-name graph-name)
                      (setf expect-punct t))
                     ;; Subject set but no predicate — blank node is done as subject
                     (t (setf subject bnode expect-punct nil))))
                 ;; No context to restore — top-level blank node subject
                 (setf expect-punct nil))))
          ;; ")" — stray close paren (collections handle their own)
          ((string= tok ")")
           (pop toks)
           (decf bracket-depth))
          ;; "[" — blank node property list
          ((string= tok "[")
           (pop toks)
           (incf bracket-depth)
           (setf expect-punct nil)
           (let ((bnode (turtle-next-bnode-label "anon" anon-counter)))
             (cond
               ;; [] empty blank node
               ((and toks (string= "]" (car toks)))
                (pop toks)
                (decf bracket-depth)
                (cond
                  ((null subject) (setf subject bnode))
                  ((null predicate) (error "Blank nodes cannot be predicates"))
                  (t (add-triple g subject predicate bnode :graph-name graph-name)
                     (setf expect-punct t))))
               ;; Non-empty: push context, parse contents with bnode as subject
               (t
                (push (list subject predicate had-predicate) context-stack)
                (setf subject bnode predicate nil had-predicate nil expect-punct nil)))))
          ;; "(" — RDF collection
          ((string= tok "(")
           (pop toks)
           (setf expect-punct nil)
           (let ((result (parse-collection g toks prefixes anon-counter base-uri)))
             (setf toks (first result)
                   anon-counter (second result))
             (let ((list-node (third result)))
               (cond
                 ((null subject) (setf subject list-node))
                 ((null predicate) (error "Collection cannot be a predicate"))
                 (t (add-triple g subject predicate list-node :graph-name graph-name)
                    (setf expect-punct t))))))
          ;; "," — same subject and predicate, new object
          ((string= tok ",")
           (pop toks)
           (setf expect-punct nil)
           (when (and subject predicate toks)
             (cond
               ;; Blank node as object
               ((string= (car toks) "[")
                (pop toks)
                (let ((bnode (turtle-next-bnode-label "anon" anon-counter)))
                  (multiple-value-bind (new-toks new-ac)
                      (parse-bnode-contents g toks prefixes anon-counter bnode base-uri)
                    (setf toks new-toks anon-counter new-ac))
                  ;; Consume this blank node's "]" here: left in the stream,
                  ;; the "]" branch would close the enclosing [ ... ] instead
                  ;; (a third object of the list then went to the outer subject).
                  (if (and toks (string= "]" (car toks)))
                      (pop toks)
                      (error "Unterminated blank node property list"))
                  (add-triple g subject predicate bnode :graph-name graph-name)
                  (setf expect-punct t)))
               ;; Collection as object
               ((string= (car toks) "(")
                (pop toks)
                (let ((result (parse-collection g toks prefixes anon-counter base-uri)))
                  (setf toks (first result) anon-counter (second result))
                  (add-triple g subject predicate (third result) :graph-name graph-name)
                  (setf expect-punct t)))
               ;; Regular object
               (t (let ((obj (turtle-resolve (pop toks) prefixes base-uri)))
                    (add-triple g subject predicate obj :graph-name graph-name)
                    (setf expect-punct t))))))
          ;; Regular token
          (t
           (when (and expect-punct (= 0 bracket-depth))
             (error "Expected . ; or , after object, got: ~A" tok))
           (cond
             ;; Need subject
             ((null subject)
              (let ((tok (pop toks)))
                ;; Reject literals as subjects
                (when (and (> (length tok) 0)
                           (or (char= #\" (char tok 0))
                               (char= #\' (char tok 0))))
                  (error "Literals cannot be subjects: ~A" tok))
                ;; Reject bare keywords as subjects
                (when (member tok '("true" "false" "a") :test #'string=)
                  (when (not (position #\: tok))
                    (error "Keywords cannot be subjects: ~A" tok)))
                (setf subject (turtle-resolve tok prefixes base-uri))))
             ;; Need predicate
             ((null predicate)
              (let ((tok (pop toks)))
                ;; Reject literals as predicates (only at top level)
                (when (and (= 0 bracket-depth)
                           (> (length tok) 0)
                           (or (char= #\" (char tok 0))
                               (char= #\' (char tok 0))))
                  (error "Literals cannot be predicates: ~A" tok))
                ;; Reject blank nodes as predicates
                (when (or (and (> (length tok) 1)
                               (char= #\_ (char tok 0))
                               (char= #\: (char tok 1)))
                          (string= tok "["))
                  (error "Blank nodes cannot be predicates: ~A" tok))
                ;; Reject bare keywords as predicates (except 'a')
                (when (and (member tok '("true" "false") :test #'string=)
                           (not (position #\: tok)))
                  (error "Keywords cannot be predicates: ~A" tok))
                ;; Reject uppercase A
                (when (string= tok "A")
                  (error "'a' shorthand must be lowercase"))
                (setf predicate (turtle-resolve tok prefixes base-uri)
                      had-predicate t)))
             ;; Have both — this is the object
             (t
              (let* ((obj-tok (pop toks))
                     (obj (turtle-resolve obj-tok prefixes base-uri)))
                ;; 'a' is only valid as predicate at top level
                (when (and (string= obj-tok "a") (= 0 bracket-depth))
                  (error "'a' is only valid as predicate, not object"))
                (add-triple g subject predicate obj :graph-name graph-name)
                (setf expect-punct t)))))))
      )
    ;; If we have a subject but no dot was seen, that's an error
    (when subject
      (error "Unterminated triple statement"))))
(defun turtle-iri (token base-uri)
  "The IRI of the IRIREF TOKEN (<...>): \\u and \\U escapes replaced by
their characters, and a relative IRI resolved against BASE-URI as RFC
3986 section 5.2 says (RESOLVE-IRI-REFERENCE). Without a base IRI a
relative IRI stays as it is written."
  (let ((iri (turtle-unescape (subseq token 1 (1- (length token))))))
    (if (and base-uri (> (length base-uri) 0))
        (resolve-iri-reference iri base-uri)
        iri)))

(defun turtle-unescape-local-name (local)
  "The local part of a prefixed name with its reserved character escapes
(\\~, \\., \\- and the others of PN_LOCAL_ESC) replaced by the characters.
%-escapes stay as they are written."
  (if (not (position #\\ local))
      local
      (with-output-to-string (out)
        (loop with i = 0 while (< i (length local))
              do (let ((c (char local i)))
                   (if (and (char= c #\\) (< (1+ i) (length local)))
                       (progn (write-char (char local (1+ i)) out) (incf i 2))
                       (progn (write-char c out) (incf i))))))))

(defun turtle-resolve (token prefixes &optional base-uri)
  "Resolve a Turtle token to a value."
  (flet ((expand-prefix (term)
           (let ((colon-pos (position #\: term)))
             (if colon-pos
                 (let* ((prefix (concatenate 'string (subseq term 0 (1+ colon-pos))))
                        (local (turtle-unescape-local-name (subseq term (1+ colon-pos))))
                        (base (gethash prefix prefixes)))
                   (if base
                       (concatenate 'string base local)
                       (error "Undefined prefix: ~A" prefix)))
                 term))))
    (cond
    ;; URI: <http://...>
    ((and (> (length token) 1)
          (char= #\< (char token 0)))
     (turtle-iri token base-uri))
    ;; Quoted string (possibly with type/lang)
    ((and (> (length token) 0)
          (or (char= #\" (char token 0))
              (char= #\' (char token 0))))
     (let* ((long-p (and (>= (length token) 6)
                         (let ((q (char token 0)))
                           (and (char= q (char token 1))
                                (char= q (char token 2))))))
            (delim-len (if long-p 3 1))
            (q (char token 0))
            ;; Find closing delimiter, skipping escapes
            (end (if long-p
                     (let ((i 3) (tlen (length token)))
                       (loop while (< i tlen) do
                         (cond
                           ((and (char= #\\ (char token i)) (< (1+ i) tlen))
                            (incf i 2))  ; skip escape
                           ((and (<= (+ i 2) tlen)
                                 (char= q (char token i))
                                 (char= q (char token (1+ i)))
                                 (char= q (char token (+ i 2))))
                            (return i))
                           (t (incf i)))))
                     (let ((i 1) (tlen (length token)))
                       (loop while (< i tlen) do
                         (cond
                           ((and (char= #\\ (char token i)) (< (1+ i) tlen))
                            (incf i 2))
                           ((char= q (char token i))
                            (return i))
                           (t (incf i))))))))
       (if end
           (let ((str (turtle-unescape (subseq token delim-len end)))
                 (rest (subseq token (+ end delim-len))))
             (cond
               ((and (>= (length rest) 2)
                     (string= "^^" (subseq rest 0 2)))
                (let* ((type-tok (subseq rest 2))
                       (type-uri (if (and (> (length type-tok) 0) (char= #\< (char type-tok 0)))
                                     (turtle-iri type-tok base-uri)
                                     (expand-prefix type-tok))))
                  (convert-typed-literal str type-uri)))
               ;; Language tag: @en, @fr-FR, etc.
               ((and (> (length rest) 0) (char= #\@ (char rest 0)))
                (intern-literal str +rdf-langstring+ (string-downcase (subseq rest 1))))
               (t (intern-literal str +xsd-string+))))
           token)))
    ;; Number (DECIMAL and DOUBLE may start with a dot: .1, .5e3)
    ((and (> (length token) 0)
          (or (digit-char-p (char token 0))
              (and (> (length token) 1)
                   (char= #\. (char token 0))
                   (digit-char-p (char token 1)))
              (and (> (length token) 1)
                   (member (char token 0) '(#\+ #\-))
                   (or (digit-char-p (char token 1))
                       (char= #\. (char token 1))
                       (member (char token 1) '(#\+ #\-))))))
     (validate-number-token token)
     (let ((val (ignore-errors (read-xsd-number token))))
       (if (numberp val)
           (intern-literal val (cond ((integerp val) +xsd-integer+)
                                     ((floatp val)
                                      (if (or (search "e" token) (search "E" token))
                                          +xsd-double+ +xsd-decimal+))
                                     (t +xsd-decimal+))
                           nil token)
           ;; Out of the range of Lisp floats (1e400): the literal keeps
           ;; the token as its value, like other unreadable lexical forms
           (intern-literal token (if (find #\e token :test #'char-equal)
                                     +xsd-double+ +xsd-decimal+)
                           nil token))))
    ;; Blank node _:... (the node the document's label names in the graph)
    ((and (> (length token) 1)
          (char= #\_ (char token 0))
          (char= #\: (char token 1)))
     (if *turtle-written-bnode-node*
         (funcall *turtle-written-bnode-node* token)
         token))
    ;; Prefixed name
    ((position #\: token)
     (validate-pname token prefixes)
     (expand-prefix token))
    ;; 'a' shorthand for rdf:type
    ((string= token "a")
     "http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
    ;; Boolean literals
    ((string= token "true") t)
    ((string= token "false") nil)
    ;; Reject N3 keywords
    ((member token '("{" "}" "=" "=>" "<=" "is" "of" "@forSome" "@forAll" "@keywords")
             :test #'string=)
     (error "N3 syntax not valid in Turtle: ~A" token))
    (t token))))

;;; ==========================================================================
;;; Turtle Export
;;; ==========================================================================

(defparameter +turtle-export-rdf-type+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
(defparameter +turtle-export-rdf-first+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")
(defparameter +turtle-export-rdf-rest+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest")
(defparameter +turtle-export-rdf-nil+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil")

(defun export-term-kind (term &optional (position :object))
  "How the Turtle export writes TERM in POSITION (:subject, :predicate or
:object): :literal, :bnode or :iri. An rdf-literal, T, NIL, a number, or
any value that is not a string, is a literal (EXPORT-LITERAL-PARTS); a
string starting with _: is a blank node; another string is an IRI in
subject and predicate position, and in object position only when it is
an absolute IRI (ABSOLUTE-IRI-STRING-P, e.g. http://..., urn:x:y,
mailto:a@b), else it is an xsd:string literal. A non-string subject or
predicate is written as the IRI PRINC gives for it."
  (cond ((export-bnode-p term) :bnode)
        ((and (stringp term)
              (or (not (eq position :object)) (absolute-iri-string-p term)))
         :iri)
        ((not (eq position :object)) :iri)
        (t :literal)))

(defun export-unique-triples (triples)
  "TRIPLES without repeated (subject predicate object), first ones kept."
  (let ((seen (make-hash-table :test 'equal)))
    (loop for tr in triples
          for key = (list (triple-subject tr) (triple-predicate tr) (triple-object tr))
          unless (gethash key seen)
            collect (setf (gethash key seen) tr))))

(defun export-sort-key (term position)
  "Sort key of TERM for the Turtle export: (rank . text), IRIs before blank
nodes before literals, then by IRI, label, or lexical form, datatype and
language."
  (ecase (export-term-kind term position)
    (:iri (cons 0 (if (stringp term) term (princ-to-string term))))
    (:bnode (cons 1 term))
    (:literal (multiple-value-bind (lexical datatype language) (export-literal-parts term)
                (cons 2 (format nil "~A~C~A~C~A" lexical (code-char 0) datatype
                                (code-char 0) (or language "")))))))

(defun export-sort-key< (a b)
  (or (< (car a) (car b))
      (and (= (car a) (car b)) (string< (cdr a) (cdr b)) t)))

(defun detect-prefixes (g &optional (triples (get-triples g)))
  "Detect common IRI prefixes in the graph: each base (URI-BASE) of an
IRI written in TRIPLES, the triples of G by default, that occurs at least
twice, counting datatype IRIs of literals. Returns a hash table from
prefix label to base. Bases are named in STRING< order; a base gets its
well-known label (KNOWN-PREFIX) unless an earlier base took it, else the
next free nsN."
  (let ((uri-counts (make-hash-table :test 'equal))
        (prefixes (make-hash-table :test 'equal))
        (prefix-id 0))
    (flet ((note (iri)
             (when (and (stringp iri) (search "://" iri))
               (let ((base (uri-base iri)))
                 (when base (incf (gethash base uri-counts 0)))))))
      (dolist (tr triples)
        (let ((s (triple-subject tr)) (p (triple-predicate tr)) (o (triple-object tr)))
          (unless (export-bnode-p s) (note s))
          (unless (export-bnode-p p) (note p))
          (ecase (export-term-kind o)
            (:iri (note o))
            (:bnode nil)
            (:literal (multiple-value-bind (lexical datatype language) (export-literal-parts o)
                        (declare (ignore lexical))
                        (unless (or language (equal datatype +xsd-string+))
                          (note datatype))))))))
    (dolist (base (sort (loop for base being the hash-keys of uri-counts using (hash-value count)
                              when (>= count 2) collect base)
                        #'string<))
      (let ((name (known-prefix base)))
        (when (or (null name) (gethash name prefixes))
          (setf name (loop for label = (format nil "ns~A" (incf prefix-id))
                           unless (gethash label prefixes) return label)))
        (setf (gethash name prefixes) base)))
    prefixes))

(defun uri-base (uri)
  "Extract the base of a URI (up to last / or #)."
  (let ((hash-pos (position #\# uri :from-end t))
        (slash-pos (position #\/ uri :from-end t)))
    (let ((split (or hash-pos slash-pos)))
      (when (and split (> split 8))  ; skip http://
        (subseq uri 0 (1+ split))))))

(defun known-prefix (base)
  "Return a well-known prefix name for a URI base, or nil."
  (cond
    ((search "www.w3.org/1999/02/22-rdf-syntax-ns#" base) "rdf")
    ((search "www.w3.org/2000/01/rdf-schema#" base) "rdfs")
    ((search "www.w3.org/2002/07/owl#" base) "owl")
    ((search "www.w3.org/2001/XMLSchema#" base) "xsd")
    ((search "www.w3.org/ns/shacl#" base) "sh")
    ((search "xmlns.com/foaf/0.1/" base) "foaf")
    ((search "purl.org/dc/terms/" base) "dct")
    ((search "purl.org/dc/elements/1.1/" base) "dc")
    ((search "schema.org/" base) "schema")
    ((search "example.org/" base) "ex")
    ((search "example.com/" base) "ex")
    (t nil)))

(defun turtle-prefix-index (prefixes)
  "The alist PREFIXES ((label . base) ...) indexed for TURTLE-IRI-TEXT: a
cons of a hash table from each base to its entries in the order of
PREFIXES and the distinct lengths of the bases, longest first."
  (let ((by-base (make-hash-table :test 'equal))
        (lengths (make-hash-table)))
    (dolist (entry (reverse prefixes))
      (push entry (gethash (cdr entry) by-base))
      (setf (gethash (length (cdr entry)) lengths) t))
    (cons by-base (sort (loop for len being the hash-keys of lengths collect len) #'>))))

(defun turtle-iri-text (iri prefix-index &optional used)
  "IRI as Turtle writes it: a prefixed name with the longest base of the
prefixes of PREFIX-INDEX (TURTLE-PREFIX-INDEX of an alist ((label . base)
...); the first such entry when two have that base) for which the label
is a PN_PREFIX and the rest of IRI a local name that needs no escapes
(TURTLE-PLAIN-LOCAL-NAME-P), else <IRI> (FORMAT-IRI-REF). The label used
is recorded in the hash table USED when given. Looks up the start of IRI
for each length of a base, so the time does not grow with the number of
prefixes."
  (let ((best (and (> (length iri) 0)
                   (loop for len in (cdr prefix-index)
                         for entries = (and (<= len (length iri))
                                            (gethash (subseq iri 0 len) (car prefix-index)))
                         for entry = (and entries
                                          (turtle-plain-local-name-p (subseq iri len))
                                          (find-if #'turtle-prefix-label-valid-p entries :key #'car))
                         when entry return entry))))
    (if best
        (progn (when used (setf (gethash (car best) used) t))
               (concatenate 'string (car best) ":" (subseq iri (length (cdr best)))))
        (format-iri-ref iri))))

(defun prefix-table-alist (prefixes)
  "The hash table PREFIXES (label -> base) as an alist sorted by label."
  (sort (loop for label being the hash-keys of prefixes using (hash-value base)
              collect (cons label base))
        #'string< :key #'car))

(defun shorten-uri (uri prefixes)
  "URI as Turtle writes it with the prefixes of the hash table PREFIXES
(label -> base): see TURTLE-IRI-TEXT. A non-string is written as the IRI
PRINC gives for it."
  (turtle-iri-text (if (stringp uri) uri (princ-to-string uri))
                   (turtle-prefix-index (prefix-table-alist prefixes))))

(defun turtle-literal-text (term prefix-index &optional used)
  "The literal TERM (see EXPORT-LITERAL-PARTS) as Turtle writes it: bare
T and NIL as true and false; the lexical form bare when the datatype is
xsd:integer, xsd:decimal or xsd:double and the lexical form is a Turtle
INTEGER, DECIMAL or DOUBLE token of that datatype (so 01 stays 01 but
\"1.5\"^^xsd:double stays quoted); else the lexical form quoted and
escaped (ESCAPE-NT-STRING) with @lang, nothing for xsd:string, or ^^ and
the datatype (TURTLE-IRI-TEXT with PREFIX-INDEX and USED)."
  (multiple-value-bind (lexical datatype language) (export-literal-parts term)
    (flet ((matches (regex) (cl-ppcre:scan regex lexical)))
      (cond
        (language (format nil "\"~A\"@~A" (escape-nt-string lexical) language))
        ((or (eq term t) (null term)) lexical)
        ((equal datatype +xsd-string+) (format nil "\"~A\"" (escape-nt-string lexical)))
        ((or (and (equal datatype +xsd-integer+) (matches "^[+-]?[0-9]+$"))
             (and (equal datatype +xsd-decimal+) (matches "^[+-]?[0-9]*\\.[0-9]+$"))
             (and (equal datatype +xsd-double+)
                  (matches "^[+-]?([0-9]+\\.[0-9]*|\\.[0-9]+|[0-9]+)[eE][+-]?[0-9]+$")))
         lexical)
        (t (format nil "\"~A\"^^~A" (escape-nt-string lexical)
                   (turtle-iri-text datatype prefix-index used)))))))

(defun format-turtle-object (obj prefixes)
  "OBJ in object position as Turtle writes it with the prefixes of the
hash table PREFIXES (label -> base), see EXPORT-TERM-KIND; a blank node
is written with its label when it is a valid one (EXPORT-BNODE-LABEL)."
  (let ((index (turtle-prefix-index (prefix-table-alist prefixes))))
    (ecase (export-term-kind obj)
      (:iri (turtle-iri-text obj index))
      (:bnode (export-bnode-label obj))
      (:literal (turtle-literal-text obj index)))))

(defun export-turtle (g)
  "Export the triples of G as a Turtle string that import-turtle reads back
into an isomorphic graph (same IRIs, literals with the same lexical form,
datatype and language tag, blank nodes up to renaming), when the terms of
G are valid RDF terms.

Terms (EXPORT-TERM-KIND): a string starting with _: is a blank node; any
other string is an IRI, except in object position, where it is an IRI
only when it starts with a scheme (http:, urn:, mailto:, ...) and has no
whitespace, control character or other character IRIREF does not allow
(ABSOLUTE-IRI-STRING-P), and else an xsd:string literal, so (add-triple
g s p \"Alice\") writes \"Alice\" and \"ID:<1>\" stays a string literal.
rdf-literals keep their lexical form,
datatype and language tag; bare Lisp values are literals too: T and NIL
are true and false, an integer an xsd:integer, a double float an
xsd:double (1.5 is \"1.5\"^^xsd:double), another float or a ratio an
xsd:decimal with a decimal expansion, rounded to 20 fraction digits for
a ratio such as 1/3 that has no finite one (EXPORT-LITERAL-PARTS).

Layout: @prefix lines (DETECT-PREFIXES) for the prefixes used, sorted;
then one statement per subject, IRIs before blank nodes, in sorted
order, with predicates (rdf:type first, written a) separated by ; and
objects by , in sorted order. An IRI is a prefixed name with the longest
matching prefix when the rest is a local name that needs no escapes
(TURTLE-IRI-TEXT), else <IRI>. Characters IRIREF does not allow are
written as \\u escapes (ESCAPE-IRI-STRING); such a string, which can only
be a subject or predicate here, is not a valid IRI, and import-turtle
rejects the escapes for a space, < and >. A blank node that is the
object of exactly one triple, is not a predicate and is not on a cycle
of such nodes is written in place as [ ... ] (or [] without triples of
its own), or as ( ... ) when it is the head of a well-formed collection
(each node has exactly one rdf:first and one rdf:rest and nothing else,
each rest node is such a node too, ending in rdf:nil). Other blank nodes
are labelled: with their own label when it is a valid BLANK_NODE_LABEL,
else with a fresh _:bN."
  (let* ((triples (export-unique-triples (get-triples g)))
         (prefixes (prefix-table-alist (detect-prefixes g triples)))
         (prefix-index (turtle-prefix-index prefixes))
         (used (make-hash-table :test 'equal))
         (by-subject (make-hash-table :test 'equal))
         (subjects nil)
         (obj-refs (make-hash-table :test 'equal))
         (parent (make-hash-table :test 'equal))
         (pred-bnodes (make-hash-table :test 'equal))
         (inlined (make-hash-table :test 'equal))
         (list-memo (make-hash-table :test 'equal)))
    ;; Index the triples
    (dolist (tr triples)
      (let ((s (triple-subject tr)) (p (triple-predicate tr)) (o (triple-object tr)))
        (unless (nth-value 1 (gethash s by-subject)) (push s subjects))
        (push (cons p o) (gethash s by-subject))
        (when (export-bnode-p p) (setf (gethash p pred-bnodes) t))
        (when (export-bnode-p o)
          (incf (gethash o obj-refs 0))
          (setf (gethash o parent) s))))
    ;; Blank nodes written in place: the object of exactly one triple, not
    ;; a predicate, and not on a cycle of such nodes (following PARENT)
    (flet ((candidate-p (b)
             (and (eql 1 (gethash b obj-refs)) (not (gethash b pred-bnodes)))))
      (let ((state (make-hash-table :test 'equal)))
        (loop for b being the hash-keys of obj-refs
              when (and (candidate-p b) (not (gethash b state)))
                do (let ((path nil) (x b))
                     (loop while (and (export-bnode-p x) (candidate-p x) (not (gethash x state)))
                           do (setf (gethash x state) :active)
                              (push x path)
                              (setf x (gethash x parent)))
                     (let ((in-cycle (and (eq (gethash x state) :active) x)))
                       (dolist (y path)
                         (setf (gethash y state) :done
                               (gethash y inlined) (not in-cycle))
                         (when (and in-cycle (equal y in-cycle))
                           (setf in-cycle nil))))))))
    (let ((bnode-labels (make-export-bnode-labels
                   (loop for b in (export-triples-bnodes triples)
                         unless (gethash b inlined) collect b))))
      (labels ((indent (depth) (make-string (* 4 depth) :initial-element #\Space))
               (resource-text (x)
                 (if (export-bnode-p x)
                     (gethash x bnode-labels)
                     (turtle-iri-text (if (stringp x) x (princ-to-string x)) prefix-index used)))
               (list-items (head)
                 ;; The items of the collection starting at HEAD, or :not
                 (let ((path nil) (node head) (result nil))
                   (loop
                     (multiple-value-bind (memo found) (gethash node list-memo)
                       (when found (setf result memo) (return)))
                     (let* ((pos (gethash node by-subject))
                            (first-po (find +turtle-export-rdf-first+ pos :key #'car :test #'equal))
                            (rest-po (find +turtle-export-rdf-rest+ pos :key #'car :test #'equal)))
                       (unless (and (gethash node inlined) (= 2 (length pos)) first-po rest-po)
                         (setf result :not) (return))
                       (push (cons node (cdr first-po)) path)
                       (let ((next (cdr rest-po)))
                         (cond ((equal next +turtle-export-rdf-nil+) (setf result nil) (return))
                               ((and (export-bnode-p next) (gethash next inlined))
                                (setf node next))
                               (t (setf result :not) (return))))))
                   (dolist (entry path)
                     (unless (eq result :not) (setf result (cons (cdr entry) result)))
                     (setf (gethash (car entry) list-memo) result))
                   result))
               (write-object (o depth s)
                 (ecase (export-term-kind o)
                   (:iri (write-string (turtle-iri-text o prefix-index used) s))
                   (:literal (write-string (turtle-literal-text o prefix-index used) s))
                   (:bnode
                    (cond
                      ((not (gethash o inlined)) (write-string (gethash o bnode-labels) s))
                      ((not (eq (list-items o) :not))
                       (write-string "(" s)
                       (dolist (item (list-items o))
                         (write-char #\Space s)
                         (write-object item depth s))
                       (write-string " )" s))
                      ((gethash o by-subject)
                       (let ((pos (gethash o by-subject)))
                         (if (and (= 1 (length pos))
                                  (not (and (export-bnode-p (cdar pos)) (gethash (cdar pos) inlined))))
                             ;; One triple, no nested [ ] or ( ): on one line
                             (progn (write-string "[ " s)
                                    (write-po-list pos depth s)
                                    (write-string " ]" s))
                             (progn (format s "[~%~A" (indent (1+ depth)))
                                    (write-po-list pos (1+ depth) s)
                                    (format s "~%~A]" (indent depth))))))
                      (t (write-string "[]" s))))))
               (write-po-list (pos depth s)
                 (let ((by-pred (make-hash-table :test 'equal)) (preds nil))
                   (dolist (po pos)
                     (unless (nth-value 1 (gethash (car po) by-pred)) (push (car po) preds))
                     (push (cdr po) (gethash (car po) by-pred)))
                   (setf preds (sort preds (lambda (a b)
                                             (cond ((equal a +turtle-export-rdf-type+) (not (equal b a)))
                                                   ((equal b +turtle-export-rdf-type+) nil)
                                                   (t (export-sort-key< (export-sort-key a :predicate)
                                                                        (export-sort-key b :predicate)))))))
                   (loop for (p . more) on preds
                         do (write-string (if (equal p +turtle-export-rdf-type+) "a" (resource-text p)) s)
                            (loop for (o . more-objects)
                                    on (sort (gethash p by-pred) #'export-sort-key<
                                             :key (lambda (o) (export-sort-key o :object)))
                                  do (write-char #\Space s)
                                     (write-object o depth s)
                                     (when more-objects (write-char #\, s)))
                            (when more (format s " ;~%~A" (indent depth)))))))
        (let ((body (with-output-to-string (s)
                      (dolist (subj (sort (remove-if (lambda (x) (gethash x inlined)) subjects)
                                          #'export-sort-key<
                                          :key (lambda (x) (export-sort-key x :subject))))
                        (write-string (resource-text subj) s)
                        (write-char #\Space s)
                        (write-po-list (gethash subj by-subject) 1 s)
                        (format s " .~%")))))
          (with-output-to-string (s)
            (loop for (label . base) in prefixes
                  when (gethash label used)
                    do (format s "@prefix ~A: ~A .~%" label (format-iri-ref base)))
            (when (plusp (hash-table-count used)) (terpri s))
            (write-string body s)))))))

;;; ==========================================================================
;;; N-Quads Import
;;; ==========================================================================

(defun import-nquads (g data &key reuse-bnode-labels)
  "Import N-Quads format (triples with optional graph name). Blank node
labels, also those of graph names, are per document as
IMPORT-NTRIPLES-STREAM describes; REUSE-BNODE-LABELS true keeps them as
written. Returns the number of statements the document writes, as
IMPORT-NTRIPLES counts them."
  (with-input-from-string (s data)
    (import-nquads-stream g s :reuse-bnode-labels reuse-bnode-labels)))

(defun import-nquads-stream (g stream &key reuse-bnode-labels)
  "Import N-Quads from a character stream, line by line, with one blank
node label mapping for the whole stream (see IMPORT-NQUADS). A statement
with a fourth element is added with ADD-QUAD, the others with
ADD-TRIPLE. Returns the number of statements read, a triple G already
has included."
  (with-graph-import-lock (g)
    (let ((term (make-written-bnode-mapper g reuse-bnode-labels))
          (count 0))
      (loop for line = (read-line stream nil nil)
            while line do
            (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
              (when (and (> (length trimmed) 0)
                         (char/= #\# (char trimmed 0)))
                (let ((tokens (tokenize-ntriple trimmed)))
                  (when (>= (length tokens) 3)
                    (let ((subj (funcall term (first tokens)))
                          (obj (funcall term (third tokens))))
                      (if (>= (length tokens) 4)
                          (add-quad g subj (second tokens) obj
                                    (funcall term (fourth tokens)))
                          (add-triple g subj (second tokens) obj))
                      (incf count)))))))
      count)))


;;; ==========================================================================
;;; N-Quads Export
;;; ==========================================================================

(defun export-nquads (g)
  "Export graph as N-Quads format string, including graph names. Terms
are written as EXPORT-NTRIPLES writes them; a graph name is an IRI or a
blank node."
  (let* ((named (let ((acc nil))
                  (maphash (lambda (graph-name members)
                             (declare (ignore members))
                             (push (cons graph-name (named-graph-triples g graph-name)) acc))
                           (graph-graph-index g))
                  (nreverse acc)))
         (default (remove-if #'triple-graph (get-triples g)))
         (*export-bnode-labels*
           (make-export-bnode-labels
            (export-triples-bnodes (append default (loop for (nil . trs) in named append trs))
                                   (mapcar #'car named)))))
    (with-output-to-string (s)
      ;; Triples with graph names
      (loop for (graph-name . triples) in named
            do (dolist (tr triples)
                 (format s "~A ~A ~A ~A .~%"
                         (format-nt-resource (triple-subject tr))
                         (format-nt-resource (triple-predicate tr))
                         (format-nt-term (triple-object tr))
                         (format-nt-resource graph-name))))
      ;; Triples without graph names
      (dolist (tr default)
        (format s "~A ~A ~A .~%"
                (format-nt-resource (triple-subject tr))
                (format-nt-resource (triple-predicate tr))
                (format-nt-term (triple-object tr)))))))
