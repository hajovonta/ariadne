;;;; rdf-xml.lisp
;;;; RDF/XML import using CXML

(in-package #:ariadne)

(defvar *rdf-xml-string-literals* nil
  "Bound by IMPORT-RDF-XML :STRING-LITERALS.")

(defvar *rdf-xml-fresh-bnode* nil
  "Bound by IMPORT-RDF-XML to a function of no arguments that returns a new
blank node label _:rdfxmlN for the target graph.")

(defvar *rdf-xml-node-id-node* nil
  "Bound by IMPORT-RDF-XML to a function from an rdf:nodeID value to the
blank node it names in the target graph.")

(defun rdf-xml-fresh-bnode ()
  "A new blank node for a node element or property without rdf:about or
rdf:nodeID (see *RDF-XML-FRESH-BNODE*)."
  (funcall *rdf-xml-fresh-bnode*))

(defun rdf-xml-node-id-node (node-id)
  "The blank node the rdf:nodeID NODE-ID names (see *RDF-XML-NODE-ID-NODE*)."
  (funcall *rdf-xml-node-id-node* node-id))

(defun rdf-xml-document-node-ids (element table)
  "Add _:ID to the hash table TABLE for every rdf:nodeID=\"ID\" on ELEMENT
and the elements in it."
  (let ((id (rdf-attr element "nodeID")))
    (when id (setf (gethash (concatenate 'string "_:" id) table) t)))
  (stp:do-children (c element)
    (when (typep c 'stp:element)
      (rdf-xml-document-node-ids c table)))
  table)

(defun rdf-attr (element local-name)
  "Get attribute value by local-name in the RDF namespace."
  (dolist (a (stp:list-attributes element))
    (when (string= (stp:local-name a) local-name)
      (return (stp:value a)))))

(defun child-text (element)
  "Get concatenated text content of an element."
  (let ((parts nil))
    (stp:do-children (c element)
      (when (typep c 'stp:text)
        (push (stp:data c) parts)))
    (when parts (apply #'concatenate 'string (nreverse parts)))))

(defun elem-uri (element)
  "Get full URI for an element (namespace + local-name)."
  (concatenate 'string (stp:namespace-uri element) (stp:local-name element)))

(defun import-rdf-xml (g data &key base-uri string-literals reuse-bnode-labels)
  "Import RDF/XML format string into graph G. A plain literal is stored as
a Lisp string (which can't be told apart from an IRI), or, with
STRING-LITERALS, as an xsd:string literal like IMPORT-TURTLE stores it.

Blank nodes: rdf:nodeID=\"x\" names the blank node _:x throughout the
document, unless G already has a node _:x; then it names a fresh _:rdfxmlN,
since the blank nodes of two documents are different nodes. With
REUSE-BNODE-LABELS true it is always _:x, the node G may already have (the
behaviour of earlier versions). A node element or property without
rdf:about or rdf:nodeID gets a label _:rdfxmlN, with n greater than every
n generated before for G (RESERVE-BNODE-NUMBER) and than the document's
earlier ones (also when CLEAR-GRAPH of G runs during the import), skipping
labels of the document's rdf:nodeID values and nodes G has. Imports into
one graph run one after another (WITH-GRAPH-IMPORT-LOCK), so the blank
nodes of documents imported by concurrent threads stay apart too."
  (let* ((*rdf-xml-string-literals* string-literals)
         (rdf-type "http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
         (doc (cxml:parse (if (and (stringp data)
                                   (not (typep data '(array character (*)))))
                              ;; cxml reads a string of another element
                              ;; type, such as a BASE-STRING, as octets
                              (coerce data '(simple-array character (*)))
                              data)
                          (stp:make-builder)))
         (root (stp:document-element doc))
         (document-labels (rdf-xml-document-node-ids root (make-hash-table :test 'equal)))
         (node-id-nodes (make-hash-table :test 'equal))
         (last-number 0)
         (*rdf-xml-fresh-bnode*
           (lambda ()
             (loop for n = (setf last-number (reserve-bnode-number g "rdfxml" last-number))
                   for label = (format nil "_:rdfxml~D" n)
                   unless (or (gethash label document-labels) (graph-has-term-p g label))
                     return label)))
         (*rdf-xml-node-id-node*
           (lambda (node-id)
             (let ((label (concatenate 'string "_:" node-id)))
               ;; Decided at the first occurrence, before this import adds
               ;; anything with the label
               (or (gethash label node-id-nodes)
                   (setf (gethash label node-id-nodes)
                         (if (and (not reuse-bnode-labels) (graph-has-term-p g label))
                             (rdf-xml-fresh-bnode)
                             label)))))))
    (with-graph-import-lock (g)
      (stp:do-children (desc root)
        (when (typep desc 'stp:element)
          (import-rdf-xml-description g desc rdf-type base-uri))))))

(defun rdf-xml-node-element-subject (desc base-uri)
  "The node the node element DESC describes: its rdf:about, the blank node
of its rdf:nodeID, or a new blank node."
  (let ((about (rdf-attr desc "about"))
        (node-id (rdf-attr desc "nodeID")))
    (or (and about (if (and base-uri (zerop (length about))) base-uri about))
        (when node-id (rdf-xml-node-id-node node-id))
        (rdf-xml-fresh-bnode))))

(defun import-rdf-xml-description (g desc rdf-type &optional base-uri subject)
  "Import one rdf:Description (or typed node) element, about SUBJECT when
given (the node a property element already links to), else about
RDF-XML-NODE-ELEMENT-SUBJECT."
  (let* ((subject (or subject (rdf-xml-node-element-subject desc base-uri))))
    ;; Typed node
    (unless (string= (stp:local-name desc) "Description")
      (add-triple g subject rdf-type (elem-uri desc)))
    (import-rdf-xml-properties g subject desc rdf-type base-uri)))

(defun import-rdf-xml-properties (g subject desc rdf-type &optional base-uri)
  "Import the property elements of DESC as triples about SUBJECT. A
property with rdf:parseType=\"Resource\" has a new blank node as its
object, whose properties are the property's children (recursively)."
  (stp:do-children (prop desc)
    (when (typep prop 'stp:element)
      (let ((pred (elem-uri prop))
            (resource (rdf-attr prop "resource"))
            (datatype (rdf-attr prop "datatype"))
            (lang (rdf-attr prop "lang"))
            (prop-nid (rdf-attr prop "nodeID"))
            (parse-type (rdf-attr prop "parseType")))
        (cond
          (resource (add-triple g subject pred
                                (if (and base-uri (zerop (length resource))) base-uri resource)))
          (prop-nid (add-triple g subject pred (rdf-xml-node-id-node prop-nid)))
          ((and parse-type (string= parse-type "Resource"))
           (let ((bnode (rdf-xml-fresh-bnode)))
             (add-triple g subject pred bnode)
             (import-rdf-xml-properties g bnode prop rdf-type base-uri)))
          ;; Nested node element: the object is the node it describes,
          ;; and the element's own properties are about that same node
          ((some (lambda (c) (typep c 'stp:element)) (stp:list-children prop))
           (stp:do-children (child prop)
             (when (typep child 'stp:element)
               (let ((obj (rdf-xml-node-element-subject child base-uri)))
                 (add-triple g subject pred obj)
                 (import-rdf-xml-description g child rdf-type base-uri obj)))))
          ;; Literal
          (t (let ((text (child-text prop)))
               (when text
                 (add-triple g subject pred
                             (cond
                               (datatype (convert-typed-literal text datatype))
                               (lang (intern-literal text +rdf-langstring+ lang))
                               (*rdf-xml-string-literals* (intern-literal text +xsd-string+))
                               (t text)))))))))))
