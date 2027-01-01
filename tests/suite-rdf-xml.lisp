;;;; tests/suite-rdf-xml.lisp
;;;; RDF/XML import

(in-package #:ariadne/tests)
(in-suite :rdf-xml)

(test rdf-xml-basic
  "Import basic RDF/XML"
  (let ((g (make-graph)))
    (import-rdf-xml g
      "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
                xmlns:ex=\"http://example.org/\">
         <rdf:Description rdf:about=\"http://example.org/alice\">
           <ex:knows rdf:resource=\"http://example.org/bob\"/>
         </rdf:Description>
       </rdf:RDF>")
    (is (= 1 (triple-count g)))
    (is-true (has-triple-p g "http://example.org/alice"
                             "http://example.org/knows"
                             "http://example.org/bob"))))

(test rdf-xml-literal
  "Import RDF/XML with literal values"
  (let ((g (make-graph)))
    (import-rdf-xml g
      "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
                xmlns:ex=\"http://example.org/\">
         <rdf:Description rdf:about=\"http://example.org/alice\">
           <ex:name>Alice</ex:name>
         </rdf:Description>
       </rdf:RDF>")
    (is (= 1 (triple-count g)))
    (is-true (has-triple-p g "http://example.org/alice"
                             "http://example.org/name"
                             "Alice"))))

(test rdf-xml-type
  "Import RDF/XML with rdf:type"
  (let ((g (make-graph)))
    (import-rdf-xml g
      "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
                xmlns:ex=\"http://example.org/\">
         <ex:Person rdf:about=\"http://example.org/alice\">
           <ex:name>Alice</ex:name>
         </ex:Person>
       </rdf:RDF>")
    (is (= 2 (triple-count g)))
    (is-true (has-triple-p g "http://example.org/alice"
                             "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
                             "http://example.org/Person"))))

(test rdf-xml-multiple
  "Import RDF/XML with multiple subjects"
  (let ((g (make-graph)))
    (import-rdf-xml g
      "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
                xmlns:ex=\"http://example.org/\">
         <rdf:Description rdf:about=\"http://example.org/alice\">
           <ex:knows rdf:resource=\"http://example.org/bob\"/>
           <ex:name>Alice</ex:name>
         </rdf:Description>
         <rdf:Description rdf:about=\"http://example.org/bob\">
           <ex:name>Bob</ex:name>
         </rdf:Description>
       </rdf:RDF>")
    (is (= 3 (triple-count g)))))

(test rdf-xml-typed-literal-lexical-forms
  "RDF/XML typed literals are converted as Turtle's: a non-canonical form
is kept, a form outside the lexical space is ill-typed"
  (let ((g (make-graph)))
    (import-rdf-xml g
      "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
                xmlns:ex=\"http://example.org/\">
         <rdf:Description rdf:about=\"http://example.org/a\">
           <ex:i rdf:datatype=\"http://www.w3.org/2001/XMLSchema#integer\">01</ex:i>
           <ex:j rdf:datatype=\"http://www.w3.org/2001/XMLSchema#integer\">12abc</ex:j>
           <ex:b rdf:datatype=\"http://www.w3.org/2001/XMLSchema#boolean\">1</ex:b>
           <ex:c rdf:datatype=\"http://www.w3.org/2001/XMLSchema#boolean\">TRUE</ex:c>
         </rdf:Description>
       </rdf:RDF>")
    (flet ((obj (p) (triple-object (first (get-triples g :predicate (concatenate 'string "http://example.org/" p))))))
      (is (eql 1 (rdf-literal-value (obj "i"))))
      (is (equal "01" (rdf-literal-lexical (obj "i"))))
      (is (equal "12abc" (rdf-literal-value (obj "j"))))
      (is (eq t (rdf-literal-value (obj "b"))))
      (is (equal "1" (rdf-literal-lexical (obj "b"))))
      (is (equal "TRUE" (rdf-literal-value (obj "c")))))))

(defun rdf-xml-blank-nodes (g)
  (sort (remove-duplicates
         (loop for tr in (get-triples g)
               append (remove-if-not #'ariadne::blank-node-p
                                     (list (triple-subject tr) (triple-object tr))))
         :test #'equal)
        #'string<))

(test rdf-xml-nested-node-element
  "A node element without rdf:about inside a property element is one blank
node: the property's object and the subject of its own properties and type"
  (let ((g (make-graph)))
    (import-rdf-xml g
      "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
                xmlns:ex=\"http://example.org/\">
         <rdf:Description rdf:about=\"http://example.org/a\">
           <ex:p><rdf:Description><ex:q>1</ex:q></rdf:Description></ex:p>
           <ex:r><ex:Thing><ex:s><rdf:Description><ex:t>2</ex:t></rdf:Description></ex:s></ex:Thing></ex:r>
         </rdf:Description>
       </rdf:RDF>")
    (is (= 6 (triple-count g)))
    (is (= 3 (length (rdf-xml-blank-nodes g))))
    (flet ((obj (s p) (triple-object (first (get-triples g :subject s :predicate (concatenate 'string "http://example.org/" p))))))
      (let ((b1 (obj "http://example.org/a" "p"))
            (b2 (obj "http://example.org/a" "r")))
        (is (equal "1" (obj b1 "q")))
        (is-true (has-triple-p g b2 "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" "http://example.org/Thing"))
        (is (equal "2" (obj (obj b2 "s") "t")))))))

(test rdf-xml-generated-labels-never-clash
  "A blank node without rdf:about or rdf:nodeID gets a label that no
rdf:nodeID of the document and no node of the graph has"
  (let ((g (make-graph)))
    (loop for i from 1 to 2000
          do (add-triple g (format nil "_:rdfxml~D" i) "http://example.org/n" i))
    (import-rdf-xml g
      "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
                xmlns:ex=\"http://example.org/\">
         <rdf:Description><ex:q>1</ex:q></rdf:Description>
         <rdf:Description rdf:nodeID=\"rdfxml2001\"><ex:q>2</ex:q></rdf:Description>
         <rdf:Description rdf:nodeID=\"rdfxml2002\"><ex:q>3</ex:q></rdf:Description>
       </rdf:RDF>")
    (is (= 2003 (length (rdf-xml-blank-nodes g))))
    (is (= 3 (length (get-triples g :predicate "http://example.org/q"))))
    (is (every (lambda (tr) (= 1 (length (get-triples g :subject (triple-subject tr)))))
               (get-triples g :predicate "http://example.org/q")))))

(test rdf-xml-node-id-per-document
  "rdf:nodeID names one node in the document; a second import that uses the
same rdf:nodeID gets another node, unless :reuse-bnode-labels is true;
two imports with anonymous nodes give distinct nodes"
  (let ((doc "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
                xmlns:ex=\"http://example.org/\">
         <rdf:Description rdf:about=\"http://example.org/a\"><ex:p rdf:nodeID=\"x\"/></rdf:Description>
         <rdf:Description rdf:nodeID=\"x\"><ex:q>1</ex:q></rdf:Description>
         <rdf:Description><ex:q>2</ex:q></rdf:Description>
       </rdf:RDF>"))
    (let ((g (make-graph)))
      (import-rdf-xml g doc)
      (is (member "_:x" (rdf-xml-blank-nodes g) :test #'equal) "a new rdf:nodeID keeps its label")
      (is (= 2 (length (rdf-xml-blank-nodes g))))
      (import-rdf-xml g doc)
      (is (= 6 (triple-count g)))
      (is (= 4 (length (rdf-xml-blank-nodes g))))
      (dolist (tr (get-triples g :predicate "http://example.org/p"))
        (is (= 1 (length (get-triples g :subject (triple-object tr))))
            "each import's rdf:nodeID=\"x\" names one node of its own")))
    (let ((g (make-graph)))
      (import-rdf-xml g doc)
      (import-rdf-xml g doc :reuse-bnode-labels t)
      (is (= 4 (triple-count g)))
      (is (= 3 (length (rdf-xml-blank-nodes g)))))))

(test rdf-xml-base-string-document
  "A document given as a BASE-STRING (or another string that is not a
character string) imports like the same document as a character string,
with and without :base-uri"
  (let ((doc (coerce "<?xml version=\"1.0\"?>
<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"
         xmlns:ex=\"http://example.org/\">
  <rdf:Description rdf:about=\"\"><ex:p>v</ex:p></rdf:Description>
  <rdf:Description rdf:about=\"http://example.org/a\"><ex:q rdf:resource=\"http://example.org/b\"/></rdf:Description>
</rdf:RDF>" 'simple-base-string)))
    (is (typep doc 'base-string))
    (let ((g (make-graph)))
      (import-rdf-xml g doc)
      (is (= 2 (triple-count g)))
      (is-true (has-triple-p g "http://example.org/a" "http://example.org/q" "http://example.org/b")))
    (let ((g (make-graph)))
      (import-rdf-xml g doc :base-uri "http://example.org/doc")
      (is (= 2 (triple-count g)))
      (is-true (has-triple-p g "http://example.org/doc" "http://example.org/p" "v")
               "rdf:about=\"\" is the base IRI"))
    (let ((g (make-graph)) (h (make-graph)))
      (import-rdf-xml g doc :base-uri "http://example.org/doc")
      (import-rdf-xml h (coerce doc '(simple-array character (*))) :base-uri "http://example.org/doc")
      (is (equal (sort (mapcar #'prin1-to-string (get-triples h)) #'string<)
                 (sort (mapcar #'prin1-to-string (get-triples g)) #'string<))))))
