;;;; graph-ops.lisp
;;;; Graph operations: merge, diff, copy

(in-package #:ariadne)

(defun merge-graphs (g1 g2)
  "Create a new graph containing all triples from G1 and G2."
  (let ((result (make-graph :name (graph-name g1))))
    (dolist (tr (get-triples g1))
      (add-triple result (triple-subject tr) (triple-predicate tr) (triple-object tr)))
    (dolist (tr (get-triples g2))
      (add-triple result (triple-subject tr) (triple-predicate tr) (triple-object tr)))
    result))

(defun merge-graphs-into (target source)
  "Add all triples from SOURCE into TARGET."
  (dolist (tr (get-triples source))
    (add-triple target (triple-subject tr) (triple-predicate tr) (triple-object tr)))
  target)

(defun diff-graphs (g1 g2)
  "Return triples in G1 that are not in G2."
  (remove-if (lambda (tr)
               (has-triple-p g2 (triple-subject tr) (triple-predicate tr) (triple-object tr)))
             (get-triples g1)))

(defun copy-graph (g)
  "Create an independent deep copy of G."
  (let ((result (make-graph :name (graph-name g))))
    (dolist (tr (get-triples g))
      (add-triple result (triple-subject tr) (triple-predicate tr) (triple-object tr)))
    result))


;;; ==========================================================================
;;; Export: Cytoscape JSON
;;; ==========================================================================

(defun export-cytoscape-json (g &key predicates center depth)
  "Export graph as Cytoscape.js compatible JSON elements array."
  (graph-to-cytoscape-json g :predicates predicates :center center :depth depth))

;;; ==========================================================================
;;; Export: JSON-LD
;;; ==========================================================================

(defun json-ld-export-value (obj)
  "The JSON value EXPORT-JSON-LD writes for the object OBJ: an rdf-literal
as a value object, {\"@value\": lexical form, \"@language\": tag} for a
language-tagged literal, {\"@value\": lexical form} for an xsd:string
literal and {\"@value\": lexical form, \"@type\": datatype} for any other;
a blank node or a string containing :// as {\"@id\": OBJ}; any other bare
Lisp value (string, number, T, NIL) as it is, which jzon writes as a
JSON string, number or boolean."
  (flet ((object (&rest keys-and-values)
           (let ((ht (make-hash-table :test 'equal)))
             (loop for (k v) on keys-and-values by #'cddr
                   do (setf (gethash k ht) v))
             ht)))
    (cond ((rdf-literal-p obj)
           (multiple-value-bind (lexical datatype language) (export-literal-parts obj)
             (cond (language (object "@value" lexical "@language" language))
                   ((equal datatype +xsd-string+) (object "@value" lexical))
                   (t (object "@value" lexical "@type" datatype)))))
          ((and (stringp obj) (or (blank-node-p obj) (search "://" obj)))
           (object "@id" obj))
          (t obj))))

(defun export-json-ld (g)
  "Export graph as JSON-LD string: an array with one node object per
subject, with \"@id\" the subject, \"@type\" its rdf:type IRIs and blank
nodes, and one key per other predicate (and for rdf:type objects that
are not strings) with the values JSON-LD-EXPORT-VALUE gives. A key with
one value has that value, a key with several has an array of them."
  (let ((by-subject (make-hash-table :test 'equal))
        (rdf-type "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"))
    (dolist (tr (get-triples g))
      (push tr (gethash (triple-subject tr) by-subject)))
    (flet ((one-or-array (values)
             (if (rest values) (coerce values 'vector) (first values))))
      (let ((objects nil))
        (maphash
         (lambda (subj triples)
           (let ((ht (make-hash-table :test 'equal))
                 (by-key (make-hash-table :test 'equal))
                 (keys nil))
             (setf (gethash "@id" ht) subj)
             (dolist (tr (reverse triples))
               (let* ((pred (triple-predicate tr))
                      (obj (triple-object tr))
                      (type-p (and (equal pred rdf-type) (stringp obj)))
                      (key (if type-p "@type" pred)))
                 (unless (nth-value 1 (gethash key by-key))
                   (push key keys))
                 (push (if type-p obj (json-ld-export-value obj))
                       (gethash key by-key))))
             (dolist (key (nreverse keys))
               (setf (gethash key ht) (one-or-array (reverse (gethash key by-key)))))
             (push ht objects)))
         by-subject)
        (jzon:stringify (coerce (nreverse objects) 'vector))))))


;;; ==========================================================================
;;; JSON-LD Import
;;; ==========================================================================

(defun json-ld-import-value (val term)
  "The triple object for the JSON-LD value VAL (not an array), as
IMPORT-JSON-LD reads it, or NIL as the second value when VAL gives no
triple (a JSON null or an {\"@value\": null} object). TERM maps blank
node labels (MAKE-WRITTEN-BNODE-MAPPER). A value object {\"@value\": v}
is a literal: with \"@language\" a language-tagged string (tag in lower
case, as the other importers store it), with \"@type\" the typed literal
CONVERT-TYPED-LITERAL makes of the lexical form (a JSON number or
boolean gives its lexical form first), else for a string v an
xsd:string literal and for a number or boolean v that bare Lisp value.
{\"@id\": x} is the IRI or blank node x, a JSON string a bare Lisp
string (a \"_:x\" string a blank node), a number or boolean that Lisp
value. Any other JSON object signals an error."
  (cond ((eq val 'null) (values nil nil))
        ((hash-table-p val)
         (multiple-value-bind (value value-p) (gethash "@value" val)
           (let ((language (gethash "@language" val))
                 (datatype (gethash "@type" val)))
             (cond ((and value-p (eq value 'null)) (values nil nil))
                   ((and value-p (stringp language))
                    (values (intern-literal (princ-to-string value) +rdf-langstring+
                                            (string-downcase language))
                            t))
                   ((and value-p (stringp datatype))
                    (values (convert-typed-literal (if (stringp value)
                                                       value
                                                       (canonical-lexical-form value))
                                                   datatype)
                            t))
                   ((and value-p (stringp value))
                    (values (intern-literal value +xsd-string+) t))
                   (value-p (values value t))
                   ((stringp (gethash "@id" val))
                    (values (funcall term (gethash "@id" val)) t))
                   (t (error "import-json-ld: unsupported JSON-LD value ~A"
                             (jzon:stringify val)))))))
        ((and (vectorp val) (not (stringp val)))
         (error "import-json-ld: an array in an array is not a JSON-LD value: ~A"
                (jzon:stringify val)))
        (t (values (funcall term val) t))))

(defun import-json-ld (g data &key reuse-bnode-labels)
  "Import JSON-LD string into graph G: an array of node objects as
EXPORT-JSON-LD writes them. For each node object with an \"@id\", every
\"@type\" value (a string or an array of strings) gives an rdf:type
triple and every other key a triple per value (one value, or each
element of an array), the object read by JSON-LD-IMPORT-VALUE.
Blank nodes: a label the document writes (\"_:x\" as an @id, an {\"@id\": ...}
value, an @type or a bare string value) names one node throughout the
document. It is kept as written
unless G already has a node with that label; then it names a fresh
_:anonN, since the blank nodes of two documents are different nodes. With
REUSE-BNODE-LABELS true the label is always kept, so it names the node G
already has (the behaviour of earlier versions). Imports into one graph
run one after another (WITH-GRAPH-IMPORT-LOCK)."
  (let ((parsed (jzon:parse data))
        (rdf-type "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"))
    (flet ((each-value (fn val)
             (if (and (vectorp val) (not (stringp val)))
                 (map nil fn val)
                 (funcall fn val))))
      (with-graph-import-lock (g)
        (let ((term (make-written-bnode-mapper g reuse-bnode-labels)))
          (loop for obj across parsed do
            (let ((id (gethash "@id" obj)))
              (when id
                (let ((id (funcall term id)))
                  (maphash (lambda (key val)
                             (cond
                               ((equal key "@id") nil)
                               ((equal key "@type")
                                (each-value (lambda (type)
                                              (unless (stringp type)
                                                (error "import-json-ld: an @type value is not a string: ~A"
                                                       (jzon:stringify type)))
                                              (add-triple g id rdf-type (funcall term type)))
                                            val))
                               (t
                                (each-value
                                 (lambda (v)
                                   (multiple-value-bind (object object-p)
                                       (json-ld-import-value v term)
                                     (when object-p
                                       (add-triple g id key object))))
                                 val))))
                           obj))))))))))

(defun blank-node-p (s)
  "Return T if S is a blank node string."
  (and (stringp s) (>= (length s) 2) (char= (char s 0) #\_) (char= (char s 1) #\:)))

(defun skolemize-blank-nodes (g &key (base "https://ariadne.example"))
  "Replace all blank nodes in G with stable well-known URIs."
  (let ((mapping (make-hash-table :test 'equal))
        (triples (get-triples g)))
    (flet ((skolem-uri (bnode)
             (or (gethash bnode mapping)
                 (setf (gethash bnode mapping)
                       (format nil "~A/.well-known/genid/~A" base (subseq bnode 2))))))
      (dolist (tr triples)
        (let ((s (triple-subject tr))
              (p (triple-predicate tr))
              (o (triple-object tr)))
          (when (or (blank-node-p s) (blank-node-p o))
            (remove-triple g s p o)
            (add-triple g
                        (if (blank-node-p s) (skolem-uri s) s)
                        p
                        (if (blank-node-p o) (skolem-uri o) o)))))))
  g)

;;; ==========================================================================
;;; Graph Versioning
;;; ==========================================================================

(defun graph-versions (g)
  "Return list of version plists (:name :timestamp) for graph G."
  (getf (graph-extra g) :versions))

(defun graph-checkpoint (g name)
  "Save current graph state as a named version."
  (let* ((snap (mapcar (lambda (tr)
                         (list (triple-subject tr)
                               (triple-predicate tr)
                               (triple-object tr)))
                       (get-triples g)))
         (entry (list :name name
                      :timestamp (get-universal-time)
                      :triples snap)))
    (setf (getf (graph-extra g) :versions)
          (append (graph-versions g) (list entry)))
    name))

(defun graph-restore (g name)
  "Restore graph G to the named version."
  (let ((version (find name (graph-versions g)
                       :key (lambda (v) (getf v :name))
                       :test #'string=)))
    (unless version (error "Unknown version: ~A" name))
    (clear-graph g)
    (dolist (spo (getf version :triples))
      (add-triple g (first spo) (second spo) (third spo)))
    g))

(defun query-at-version (g name expr)
  "Execute query EXPR against the named version of G without modifying G."
  (let ((tmp (make-graph :name (format nil "~A@~A" (graph-name g) name)))
        (version (find name (graph-versions g)
                       :key (lambda (v) (getf v :name))
                       :test #'string=)))
    (unless version (error "Unknown version: ~A" name))
    (dolist (spo (getf version :triples))
      (add-triple tmp (first spo) (second spo) (third spo)))
    (query tmp expr)))
