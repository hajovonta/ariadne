;;;; ariadne.lisp
;;;; Core triple store with SPO/POS/OSP indexing

(in-package #:ariadne)

;;; ==========================================================================
;;; String Interning
;;; ==========================================================================

;; Every access to *INTERN-TABLE* and *LITERAL-INTERN* holds *INTERN-LOCK*.
;; On ECL (21.2.1) they are not :SYNCHRONIZED: adding to a synchronized
;; hash table there signals "Thread already owns this lock" once the
;; table grows (at about a thousand interned strings), so a graph could
;; not hold more than a few hundred distinct triples.
(defvar *intern-table* (make-hash-table :test 'equal :weakness :value #-ecl :synchronized #-ecl t))
(defvar *intern-lock* (bt:make-lock "intern-lock"))

(defun intern-string (s)
  "Return a shared copy of string S, deduplicating repeated strings.
Entries are held weakly: once nothing but this table references an interned
string, it can be GC'd and the slot reused for a new value."
  (bt:with-lock-held (*intern-lock*)
    (or (gethash s *intern-table*)
        (setf (gethash s *intern-table*) s))))

(defun clear-intern-table ()
  "Drop all interned strings and literals.
Only safe when no live graph still references them: this breaks the EQ
sharing those graphs rely on. With the tables now weak on value, this is
rarely needed; GC reclaims dead entries on its own."
  (bt:with-lock-held (*intern-lock*)
    (clrhash *intern-table*)
    (clrhash *literal-intern*)))

;;; ==========================================================================
;;; Triple
;;; ==========================================================================

(defstruct (triple (:constructor %make-triple (subject predicate object &optional graph)))
  subject predicate object graph)

(defstruct (rdf-literal (:constructor %make-rdf-literal (value datatype &optional language lexical)))
  value datatype language
  ;; The lexical form the literal was written with, when it is not the
  ;; one Ariadne prints for VALUE (see INTERN-LITERAL); NIL otherwise.
  lexical
  ;; The exact number SPARQL computes with when it is read from the
  ;; lexical form (SPARQL-EXACT-NUMBER), once read; NIL before. Interned
  ;; literals don't change, so it never goes stale.
  (exact nil))

(defvar *literal-intern* (make-hash-table :test 'equal :weakness :value #-ecl :synchronized #-ecl t))

(defun canonical-lexical-form (value)
  "The lexical form Ariadne writes for the literal value VALUE: a string
as it is, T and NIL as true and false, a float without a Lisp exponent
marker (INF, -INF and NaN for infinities and NaN, the XSD forms), another
number as PRINC prints it."
  (let ((*print-base* 10) (*print-radix* nil))
    (cond ((stringp value) value)
          ((eq value t) "true")
          ((null value) "false")
          ((and (floatp value) #+sbcl (sb-ext:float-nan-p value) #-sbcl (/= value value))
           "NaN")
          ((and (floatp value) #+sbcl (sb-ext:float-infinity-p value)
                #-sbcl (> (abs value) most-positive-double-float))
           (if (plusp value) "INF" "-INF"))
          ((floatp value)
           (let ((*read-default-float-format* (type-of value))) (princ-to-string value)))
          (t (princ-to-string value)))))

(defun intern-literal (value datatype &optional language lexical)
  "Return an interned rdf-literal. Identical literals are EQ.
LEXICAL is the lexical form the literal was written with. It is kept
only when it differs from the form Ariadne prints for VALUE
(CANONICAL-LEXICAL-FORM), e.g. \"01\" for the integer 1: such a literal
is a different RDF term than the literal written \"1\", although both
have the value 1. Without LEXICAL, or with the canonical form, the
result is the same EQ literal as before.
Entries are held weakly, same as *intern-table*: see intern-string."
  (let* ((lexical (and lexical
                       (not (string= lexical (canonical-lexical-form value)))
                       lexical))
         (key (list value datatype language lexical)))
    (bt:with-lock-held (*intern-lock*)
      (or (gethash key *literal-intern*)
          (setf (gethash key *literal-intern*)
                (%make-rdf-literal value datatype language lexical))))))

(defun literal-lexical-form (x)
  "Lexical form of the literal X: the one it was written with if that is
kept (RDF-LITERAL-LEXICAL), else the form Ariadne prints for its value.
A bare Lisp value (string, T, NIL, number) gives CANONICAL-LEXICAL-FORM."
  (if (rdf-literal-p x)
      (or (rdf-literal-lexical x) (canonical-lexical-form (rdf-literal-value x)))
      (canonical-lexical-form x)))

(defmethod print-object ((lit rdf-literal) stream)
  (if *print-escape*
      (let ((lex (rdf-literal-lexical lit)))
        (cond ((rdf-literal-language lit)
               (format stream "#<rdf-literal ~S@~A>" (rdf-literal-value lit) (rdf-literal-language lit)))
              (lex
               (format stream "#<rdf-literal ~S (lexical ~S)^^~A>"
                       (rdf-literal-value lit) lex (rdf-literal-datatype lit)))
              (t
               (format stream "#<rdf-literal ~S^^~A>" (rdf-literal-value lit) (rdf-literal-datatype lit)))))
      (princ (rdf-literal-value lit) stream)))

(defparameter +xsd-string+ "http://www.w3.org/2001/XMLSchema#string")
(defparameter +xsd-integer+ "http://www.w3.org/2001/XMLSchema#integer")
(defparameter +xsd-decimal+ "http://www.w3.org/2001/XMLSchema#decimal")
(defparameter +xsd-double+ "http://www.w3.org/2001/XMLSchema#double")
(defparameter +xsd-float+ "http://www.w3.org/2001/XMLSchema#float")
(defparameter +xsd-boolean+ "http://www.w3.org/2001/XMLSchema#boolean")
(defparameter +xsd-datetime+ "http://www.w3.org/2001/XMLSchema#dateTime")
(defparameter +xsd-date+ "http://www.w3.org/2001/XMLSchema#date")
(defparameter +rdf-langstring+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString")

;;; ==========================================================================
;;; Graph
;;; ==========================================================================

(defclass graph ()
  ((name :initarg :name :initform nil :accessor graph-name)
   (spo :initform (make-hash-table :test 'equal) :accessor graph-spo)
   (sp  :initform (make-hash-table :test 'equal) :accessor graph-sp)
   (s   :initform (make-hash-table :test 'equal) :accessor graph-s)
   (p   :initform (make-hash-table :test 'equal) :accessor graph-p)
   (po  :initform (make-hash-table :test 'equal) :accessor graph-po)
   (o   :initform (make-hash-table :test 'equal) :accessor graph-o)
   (os  :initform (make-hash-table :test 'equal) :accessor graph-os)
   (count :initform 0 :accessor graph-count)
   (extra :initform nil :accessor graph-extra)
   ;; A triple (EQ) -> the graph names it was added with after it was
   ;; made, other than its TRIPLE-GRAPH (see ADD-TRIPLE, TRIPLE-GRAPH-NAMES)
   (triple-graph :initform (make-hash-table :test 'eq) :accessor graph-triple-graph)
   ;; A graph name -> the triples added with that name (GET-QUADS), see
   ;; NAMED-GRAPH-ADD
   (graph-index :initform (make-hash-table :test 'equal) :accessor graph-graph-index)
   (lock :initform (bt:make-lock "graph-lock") :accessor graph-lock)))

(defun make-graph (&key name)
  (make-instance 'graph :name name))

(defvar *held-graph-locks* nil
  "On Lisps other than SBCL and ECL, the graphs whose GRAPH-LOCK the
current thread took with WITH-GRAPH-LOCK (see GRAPH-LOCK-HELD-P). Unused
on SBCL and ECL, which tell which thread holds a lock.")

(defmacro with-graph-lock ((g) &body body)
  "Run BODY holding the GRAPH-LOCK of the graph G. Ariadne takes the lock
with this macro everywhere, so that GRAPH-LOCK-HELD-P is exact also on
Lisps whose locks do not tell which thread holds them."
  #+(or sbcl ecl)
  `(bt:with-lock-held ((graph-lock ,g)) ,@body)
  #-(or sbcl ecl)
  (let ((graph (gensym "G")))
    `(let ((,graph ,g))
       (bt:with-lock-held ((graph-lock ,graph))
         (let ((*held-graph-locks* (cons ,graph *held-graph-locks*)))
           ,@body)))))

(defun graph-lock-held-p (g)
  "True when the current thread holds the GRAPH-LOCK of G, as an event or
trigger callback that ADD-TRIPLE, REMOVE-TRIPLE or SPARQL CLEAR runs
does. Exact on SBCL and ECL, which tell which thread holds a lock. On
other Lisps it is true when the current thread took the lock with
WITH-GRAPH-LOCK (as every Ariadne function that takes it does), and NIL
when it took it with BT:WITH-LOCK-HELD of its own."
  #+sbcl (sb-thread:holding-mutex-p (graph-lock g))
  #+ecl (mp:holding-lock-p (graph-lock g))
  #-(or sbcl ecl) (and (member g *held-graph-locks* :test #'eq) t))

(defun triplep (x) (triple-p x))

(defun graphp (x) (typep x 'graph))

;;; ==========================================================================
;;; Generic functions for polymorphism
;;; ==========================================================================

(defgeneric triple-count (g &key snapshot))
(defgeneric add-triple (g subject predicate object &key graph-name))
(defgeneric remove-triple (g subject predicate object))
(defgeneric get-triples (g &key subject predicate object))
(defgeneric has-triple-p (g subject predicate object))
(defgeneric clear-graph (g))
(defgeneric query (g expr))

(defmethod triple-count ((g graph) &key snapshot)
  (declare (ignore snapshot))
  (graph-count g))

;;; ==========================================================================
;;; Index helpers
;;; ==========================================================================

(defun index-push (ht key triple)
  (push triple (gethash key ht)))

(defun nested-push (outer-ht outer-key inner-key triple)
  "Push triple into nested hash: outer-ht[outer-key][inner-key] → list."
  (let ((inner (gethash outer-key outer-ht)))
    (unless inner
      (setf inner (make-hash-table :test 'equal))
      (setf (gethash outer-key outer-ht) inner))
    (push triple (gethash inner-key inner))))

(defun add-triple-fast (g subject predicate object)
  "Fast bulk-insert: no lock, no prefix expansion, no events. Strings must be pre-interned."
  (let ((key (list subject predicate object)))
    (unless (gethash key (graph-spo g))
      (let ((tr (%make-triple subject predicate object nil)))
        (setf (gethash key (graph-spo g)) tr)
        (nested-push (graph-sp g) subject predicate tr)
        (push tr (gethash subject (graph-s g)))
        (push tr (gethash predicate (graph-p g)))
        (nested-push (graph-po g) predicate object tr)
        (push tr (gethash object (graph-o g)))
        (nested-push (graph-os g) object subject tr)
        (incf (graph-count g))
        tr))))

(defun index-delete (ht key triple)
  (setf (gethash key ht) (delete triple (gethash key ht) :test #'eq))
  (when (null (gethash key ht))
    (remhash key ht)))

;;; The triples of a named graph are a list while the graph is small and
;;; an EQ hash table once it is larger, so that REMOVE-TRIPLE takes a
;;; triple out of a large named graph without walking its list.

(defconstant +named-graph-list-limit+ 16
  "The most triples a named graph holds in a list (see NAMED-GRAPH-ADD).")

(defun named-graph-add (g name tr)
  "Record the triple TR as a triple of the named graph NAME of G."
  (let* ((index (graph-graph-index g))
         (members (gethash name index)))
    (cond ((hash-table-p members) (setf (gethash tr members) t))
          ((< (length members) +named-graph-list-limit+)
           (setf (gethash name index) (cons tr members)))
          (t (let ((table (make-hash-table :test 'eq)))
               (dolist (x (reverse members)) (setf (gethash x table) t))
               (setf (gethash tr table) t)
               (setf (gethash name index) table))))))

(defun named-graph-delete (g name tr)
  "Take the triple TR out of the named graph NAME of G. A name with no
triple left is no longer a named graph of G."
  (let* ((index (graph-graph-index g))
         (members (gethash name index)))
    (cond ((hash-table-p members)
           (remhash tr members)
           (when (zerop (hash-table-count members))
             (remhash name index)))
          (t (index-delete index name tr)))))

(defun named-graph-triples (g name)
  "The triples of the named graph NAME of G, as a list."
  (let ((members (gethash name (graph-graph-index g))))
    (if (hash-table-p members)
        (let ((acc nil))
          (maphash (lambda (tr v) (declare (ignore v)) (push tr acc)) members)
          acc)
        members)))

;;; ==========================================================================
;;; Add / Remove / Query
;;; ==========================================================================

(declaim (ftype function check-triggers))
(declaim (ftype function txlog-write))
(declaim (ftype function expand-if-prefixed))
(declaim (ftype function fire-graph-events))

(defmethod add-triple ((g graph) subject predicate object &key graph-name)
  (when (or (null subject) (null predicate))
    (error "Subject and predicate must not be NIL"))
  (when (stringp subject) (setf subject (intern-string (expand-if-prefixed g subject))))
  (when (stringp predicate) (setf predicate (intern-string (expand-if-prefixed g predicate))))
  (when (stringp object) (setf object (intern-string (expand-if-prefixed g object))))
  (with-graph-lock (g)
    (let ((key (list subject predicate object)))
      (when (gethash key (graph-spo g))
        (let ((existing (gethash key (graph-spo g))))
          ;; A triple is in the list of the graph name it was added with
          ;; (TRIPLE-GRAPH) since it was made; each other name it is
          ;; added with is kept in GRAPH-TRIPLE-GRAPH, so that
          ;; REMOVE-TRIPLE finds the lists it is in
          (when (and graph-name (not (equal graph-name (triple-graph existing)))
                     (not (member graph-name (gethash existing (graph-triple-graph g))
                                  :test #'equal)))
            (named-graph-add g graph-name existing)
            (push graph-name (gethash existing (graph-triple-graph g))))
          (return-from add-triple existing)))
      (let ((tr (%make-triple subject predicate object graph-name)))
        (setf (gethash key (graph-spo g)) tr)
        (nested-push (graph-sp g) subject predicate tr)
        (index-push (graph-s g) subject tr)
        (index-push (graph-p g) predicate tr)
        (nested-push (graph-po g) predicate object tr)
        (index-push (graph-o g) object tr)
        (nested-push (graph-os g) object subject tr)
        (incf (graph-count g))
        (when graph-name
          (named-graph-add g graph-name tr))
        (when (graph-triggers g)
          (check-triggers g tr))
        (txlog-write g :add subject predicate object)
        (fire-graph-events g :add subject predicate object)
        tr))))

(defun nested-delete (outer-ht outer-key inner-key triple)
  "Remove triple from nested hash. Cleans up empty inner tables."
  (let ((inner (gethash outer-key outer-ht)))
    (when inner
      (setf (gethash inner-key inner) (delete triple (gethash inner-key inner) :test #'eq))
      (when (null (gethash inner-key inner))
        (remhash inner-key inner))
      (when (zerop (hash-table-count inner))
        (remhash outer-key outer-ht)))))

(defun triple-graph-names (g tr)
  "The graph names the triple TR of G was added with (ADD-QUAD, or
ADD-TRIPLE with :GRAPH-NAME), the one it was made with (TRIPLE-GRAPH)
first."
  (let ((extra (gethash tr (graph-triple-graph g))))
    (if (triple-graph tr) (cons (triple-graph tr) extra) extra)))

(defmethod remove-triple ((g graph) subject predicate object)
  (with-graph-lock (g)
    (let* ((key (list subject predicate object))
           (tr (gethash key (graph-spo g))))
      (when tr
        (remhash key (graph-spo g))
        (nested-delete (graph-sp g) subject predicate tr)
        (index-delete (graph-s g) subject tr)
        (index-delete (graph-p g) predicate tr)
        (nested-delete (graph-po g) predicate object tr)
        (index-delete (graph-o g) object tr)
        (nested-delete (graph-os g) object subject tr)
        ;; Out of the lists of its named graphs; a name with no triple
        ;; left is no longer a named graph of G (NAMED-GRAPHS)
        (dolist (name (triple-graph-names g tr))
          (named-graph-delete g name tr))
        (remhash tr (graph-triple-graph g))
        (decf (graph-count g))
        (txlog-write g :remove subject predicate object)
        (fire-graph-events g :remove subject predicate object)
        t))))

(defun remove-triples (g &key subject predicate object)
  "Remove all triples matching the given constraints."
  (dolist (tr (get-triples g :subject subject :predicate predicate :object object))
    (remove-triple g (triple-subject tr) (triple-predicate tr) (triple-object tr))))

(defmethod get-triples ((g graph) &key subject predicate object)
  "Query triples using the best flat index."
  (when (stringp subject) (setf subject (expand-if-prefixed g subject)))
  (when (stringp predicate) (setf predicate (expand-if-prefixed g predicate)))
  (when (stringp object) (setf object (expand-if-prefixed g object)))
  (cond
    ((and subject predicate object)
     (let ((tr (gethash (list subject predicate object) (graph-spo g))))
       (when tr (list tr))))
    ((and subject predicate)
     (let ((inner (gethash subject (graph-sp g))))
       (when inner (copy-list (gethash predicate inner)))))
    ((and predicate object)
     (let ((inner (gethash predicate (graph-po g))))
       (when inner (copy-list (gethash object inner)))))
    ((and object subject)
     (let ((inner (gethash object (graph-os g))))
       (when inner (copy-list (gethash subject inner)))))
    (subject (copy-list (gethash subject (graph-s g))))
    (predicate (copy-list (gethash predicate (graph-p g))))
    (object (copy-list (gethash object (graph-o g))))
    (t (loop for tr being the hash-values of (graph-spo g) collect tr))))

(defmethod has-triple-p ((g graph) subject predicate object)
  (when (stringp subject) (setf subject (expand-if-prefixed g subject)))
  (when (stringp predicate) (setf predicate (expand-if-prefixed g predicate)))
  (when (stringp object) (setf object (expand-if-prefixed g object)))
  (not (null (gethash (list subject predicate object) (graph-spo g)))))

(defmethod clear-graph ((g graph))
  "Remove every triple of G, and with them its named graphs, holding its
GRAPH-LOCK, so that ADD-TRIPLE and REMOVE-TRIPLE calls of other threads
do not interleave with it. When the current thread already holds the
lock (GRAPH-LOCK-HELD-P), G is cleared without taking it again."
  (flet ((clear ()
           (clrhash (graph-spo g))
           (clrhash (graph-sp g))
           (clrhash (graph-s g))
           (clrhash (graph-p g))
           (clrhash (graph-po g))
           (clrhash (graph-o g))
           (clrhash (graph-os g))
           (clrhash (graph-graph-index g))
           (clrhash (graph-triple-graph g))
           (setf (graph-count g) 0)))
    (if (graph-lock-held-p g)
        (clear)
        (with-graph-lock (g) (clear)))))

;;; ==========================================================================
;;; Enumeration
;;; ==========================================================================

(defun collect-keys (ht)
  (let (keys) (maphash (lambda (k v) (declare (ignore v)) (push k keys)) ht) keys))

(defun all-subjects (g) (collect-keys (graph-s g)))
(defun all-predicates (g) (collect-keys (graph-p g)))
(defun all-objects (g) (collect-keys (graph-o g)))
(defun all-nodes (g)
  (remove-duplicates (append (all-subjects g) (all-objects g)) :test #'equal))

;;; ==========================================================================
;;; Named Graphs (Quads)
;;; ==========================================================================

(defun add-quad (g subject predicate object graph-name)
  "Add a triple associated with a named graph."
  (add-triple g subject predicate object :graph-name graph-name))

(defun get-quads (g &key graph subject predicate object)
  "Query triples, optionally filtered by graph name."
  (if graph
      (remove-if-not
       (lambda (tr)
         (and (or (null subject) (equal subject (triple-subject tr)))
              (or (null predicate) (equal predicate (triple-predicate tr)))
              (or (null object) (equal object (triple-object tr)))))
       (named-graph-triples g graph))
      (get-triples g :subject subject :predicate predicate :object object)))

(defun named-graphs (g)
  "List all named graph URIs."
  (collect-keys (graph-graph-index g)))
