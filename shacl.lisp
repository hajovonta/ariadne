;;;; shacl.lisp
;;;; SHACL (Shapes Constraint Language) validation — W3C Recommendation

(in-package #:ariadne)

(defparameter *sh* "http://www.w3.org/ns/shacl#")
(defparameter *rdf-type* "http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
(defparameter *xsd* "http://www.w3.org/2001/XMLSchema#")

(defun sh-uri (name) (concatenate 'string *sh* name))

(defun lit-val (x)
  "Unwrap rdf-literal to its value, or return x as-is."
  (if (rdf-literal-p x) (rdf-literal-value x) x))

(defun shacl-true-p (x)
  "Is the value X of a boolean shape parameter (sh:uniqueLang,
sh:deactivated, sh:closed, sh:optional, sh:qualifiedValueShapesDisjoint)
the literal true? \"1\"^^xsd:boolean has the value true but is a
different RDF term, and SHACL requires true itself (test uniqueLang-002).
A bare T, or a string value \"true\", counts, as before."
  (let ((v (lit-val x)))
    (or (and (eq v t) (not (and (rdf-literal-p x) (rdf-literal-lexical x))))
        (equal v "true"))))

(defun shacl-compare (op a b)
  "SPARQL's comparison OP (one of < <= > >=) on the RDF terms A and B,
as SHACL 4.3 and 4.5.3 define sh:minInclusive ... sh:lessThan; NIL when
the comparison is false or the terms can't be compared (an IRI or blank
node, terms of different kinds, a dateTime with a timezone against one
without within 14 hours). Lisp timestamps compare as timestamps."
  (let ((va (lit-val a)) (vb (lit-val b)))
    (if (and (typep va 'local-time:timestamp) (typep vb 'local-time:timestamp))
        (funcall (ecase op
                   (< #'local-time:timestamp<) (<= #'local-time:timestamp<=)
                   (> #'local-time:timestamp>) (>= #'local-time:timestamp>=))
                 va vb)
        (handler-case (sparql-compare op a b)
          (error () nil)))))

(defun shacl-value< (a b) (shacl-compare '< a b))
(defun shacl-value<= (a b) (shacl-compare '<= a b))
(defun shacl-value>= (a b) (shacl-compare '>= a b))
(defun shacl-value> (a b) (shacl-compare '> a b))

(defun all-subclasses (g class)
  "Return all classes that are rdfs:subClassOf CLASS (transitive)."
  (let ((result nil)
        (rdfs-subclass "http://www.w3.org/2000/01/rdf-schema#subClassOf"))
    (labels ((walk (c)
               (dolist (tr (get-triples g :predicate rdfs-subclass :object c))
                 (let ((sub (triple-subject tr)))
                   (unless (member sub result :test #'equal)
                     (push sub result)
                     (walk sub))))))
      (walk class))
    result))

;;; ==========================================================================
;;; Shape extraction
;;; ==========================================================================

(defun find-shapes (g)
  "Find all shape definitions in the graph (explicit and implicit)."
  (let ((shapes nil))
    ;; Explicit types
    (dolist (tr (get-triples g :predicate *rdf-type* :object (sh-uri "NodeShape")))
      (pushnew (triple-subject tr) shapes :test #'equal))
    (dolist (tr (get-triples g :predicate *rdf-type* :object (sh-uri "PropertyShape")))
      (pushnew (triple-subject tr) shapes :test #'equal))
    ;; Implicit: anything with sh:targetClass, sh:targetNode, sh:targetSubjectsOf, sh:targetObjectsOf
    (dolist (pred '("targetClass" "targetNode" "targetSubjectsOf" "targetObjectsOf"))
      (dolist (tr (get-triples g :predicate (sh-uri pred)))
        (pushnew (triple-subject tr) shapes :test #'equal)))
    shapes))

(defun shape-targets (g shape)
  "Return list of focus nodes for SHAPE."
  (let ((nodes nil))
    ;; sh:targetClass (including subclasses)
    (dolist (tr (get-triples g :subject shape :predicate (sh-uri "targetClass")))
      (let ((cls (triple-object tr)))
        (dolist (inst (get-triples g :predicate *rdf-type* :object cls))
          (pushnew (triple-subject inst) nodes :test #'equal))
        (dolist (sc (all-subclasses g cls))
          (dolist (inst (get-triples g :predicate *rdf-type* :object sc))
            (pushnew (triple-subject inst) nodes :test #'equal)))))
    ;; Implicit target class: shape is also an rdfs:Class or owl:Class
    (when (or (has-triple-p g shape *rdf-type* "http://www.w3.org/2000/01/rdf-schema#Class")
              (has-triple-p g shape *rdf-type* "http://www.w3.org/2002/07/owl#Class"))
      ;; Direct instances
      (dolist (inst (get-triples g :predicate *rdf-type* :object shape))
        (pushnew (triple-subject inst) nodes :test #'equal))
      ;; Instances of subclasses
      (let ((subclasses (all-subclasses g shape)))
        (dolist (sc subclasses)
          (dolist (inst (get-triples g :predicate *rdf-type* :object sc))
            (pushnew (triple-subject inst) nodes :test #'equal)))))
    ;; sh:targetNode
    (dolist (tr (get-triples g :subject shape :predicate (sh-uri "targetNode")))
      (pushnew (triple-object tr) nodes :test #'equal))
    ;; sh:targetSubjectsOf
    (dolist (tr (get-triples g :subject shape :predicate (sh-uri "targetSubjectsOf")))
      (dolist (data-tr (get-triples g :predicate (triple-object tr)))
        (pushnew (triple-subject data-tr) nodes :test #'equal)))
    ;; sh:targetObjectsOf
    (dolist (tr (get-triples g :subject shape :predicate (sh-uri "targetObjectsOf")))
      (dolist (data-tr (get-triples g :predicate (triple-object tr)))
        (pushnew (triple-object data-tr) nodes :test #'equal)))
    nodes))

(defun shape-property-shapes (g shape)
  "Return list of property shape URIs for SHAPE."
  (mapcar #'triple-object
          (get-triples g :subject shape :predicate (sh-uri "property"))))

(defun prop-shape-path (g ps)
  (let ((tr (first (get-triples g :subject ps :predicate (sh-uri "path")))))
    (when tr (triple-object tr))))

(defun resolve-path-values (g focus-node path &optional inverse)
  "Resolve values for a SHACL property path from focus-node.
PATH can be a simple URI or a blank node with path operators, nested to
any depth (SHACL 2.3.1). With INVERSE, PATH is followed backwards: the
result is the nodes from which PATH reaches FOCUS-NODE, which is how
sh:inversePath of any path is evaluated."
  (flet ((predicate-values (node pred)
           (if inverse
               (mapcar #'triple-subject (get-triples g :predicate pred :object node))
               (mapcar #'triple-object (get-triples g :subject node :predicate pred)))))
    (cond
      ;; Simple predicate path
      ((and (stringp path) (not (eql 0 (search "_:" path))))
       (predicate-values focus-node path))
      ;; Complex path (blank node)
      ((stringp path)
       (let ((has-first (first (get-triples g :subject path :predicate "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")))
             (inverse-of (first (get-triples g :subject path :predicate (sh-uri "inversePath"))))
             (alt-list (first (get-triples g :subject path :predicate (sh-uri "alternativePath"))))
             (zero-more (first (get-triples g :subject path :predicate (sh-uri "zeroOrMorePath"))))
             (one-more (first (get-triples g :subject path :predicate (sh-uri "oneOrMorePath"))))
             (zero-one (first (get-triples g :subject path :predicate (sh-uri "zeroOrOnePath")))))
         (cond
           ;; Sequence path (RDF list), checked first; backwards, the
           ;; steps are followed in reverse order
           (has-first
            (let ((steps (rdf-list-to-list g path)))
              (sequence-path-values g (list focus-node) (if inverse (reverse steps) steps)
                                    inverse)))
           ;; sh:inversePath
           (inverse-of
            (resolve-path-values g focus-node (triple-object inverse-of) (not inverse)))
           ;; sh:alternativePath (RDF list of paths)
           (alt-list
            (let ((paths (rdf-list-to-list g (triple-object alt-list)))
                  (results nil))
              (dolist (p paths)
                (setf results (nconc results (resolve-path-values g focus-node p inverse))))
              results))
           ;; sh:zeroOrMorePath
           (zero-more
            (transitive-path-values g focus-node (triple-object zero-more) t inverse))
           ;; sh:oneOrMorePath
           (one-more
            (transitive-path-values g focus-node (triple-object one-more) nil inverse))
           ;; sh:zeroOrOnePath
           (zero-one
            (cons focus-node (resolve-path-values g focus-node (triple-object zero-one) inverse)))
           ;; Unknown: treat as simple
           (t (predicate-values focus-node path)))))
      (t nil))))

(defun transitive-path-values (g start path include-self &optional inverse)
  "Follow PATH (a SHACL path) transitively from START, backwards with
INVERSE. If INCLUDE-SELF, include the start node."
  (let ((visited (make-hash-table :test 'equal))
        (result nil))
    (when include-self (push start result) (setf (gethash start visited) t))
    (labels ((walk (node)
               (dolist (obj (resolve-path-values g node path inverse))
                 (unless (gethash obj visited)
                   (setf (gethash obj visited) t)
                   (push obj result)
                   (walk obj)))))
      (walk start))
    result))

(defun sequence-path-values (g nodes steps &optional inverse)
  "Follow a sequence of path steps, each one backwards with INVERSE."
  (dolist (step steps)
    (let ((next nil))
      (dolist (node nodes)
        (setf next (nconc next (resolve-path-values g node step inverse))))
      (setf nodes next)))
  nodes)

(defun shacl-path-sparql (g path)
  "The SPARQL property path (SPARQL 1.1 section 9) for the SHACL path PATH
in G (SHACL 2.3.1), as query text: an IRI as <iri>, a sequence as
(p1/p2/...), sh:alternativePath as (p1|p2|...), sh:inversePath as (^p),
sh:zeroOrMorePath as (p*), sh:oneOrMorePath as (p+) and sh:zeroOrOnePath
as (p?), nested to any depth. The path node is read the way
RESOLVE-PATH-VALUES reads it. Signals an error for a node that is no
SHACL path (a literal, or a blank node with none of the path
properties)."
  (let ((rdf-first "http://www.w3.org/1999/02/22-rdf-syntax-ns#first"))
    (labels ((render (p)
               (cond ((and (stringp p) (not (blank-node-p p)))
                      (format nil "<~A>" p))
                     ((and (stringp p) (get-triples g :subject p :predicate rdf-first))
                      (format nil "(~{~A~^/~})" (mapcar #'render (rdf-list-to-list g p))))
                     ((stringp p)
                      (let ((op (find-if (lambda (name) (prop-shape-value g p name))
                                         '("inversePath" "alternativePath" "zeroOrMorePath"
                                           "oneOrMorePath" "zeroOrOnePath"))))
                        (unless op
                          (error "SHACL: ~A is not a well-formed property path" p))
                        (let ((inner (prop-shape-value g p op)))
                          (if (equal op "alternativePath")
                              (format nil "(~{~A~^|~})" (mapcar #'render (rdf-list-to-list g inner)))
                              (format nil (cond ((equal op "inversePath") "(^~A)")
                                                ((equal op "zeroOrMorePath") "(~A*)")
                                                ((equal op "oneOrMorePath") "(~A+)")
                                                (t "(~A?)"))
                                      (render inner))))))
                     (t (error "SHACL: ~S is not a well-formed property path" p)))))
      (render path))))

(defun prop-shape-value (g ps pred)
  (let ((tr (first (get-triples g :subject ps :predicate (sh-uri pred)))))
    (when tr (triple-object tr))))

(defun prop-shape-values (g ps pred)
  (mapcar #'triple-object (get-triples g :subject ps :predicate (sh-uri pred))))

(defun rdf-list-to-list (g head)
  "Follow an RDF list (rdf:first/rdf:rest) and return CL list of values."
  (let ((result nil)
        (node head)
        (rdf-first "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")
        (rdf-rest "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest")
        (rdf-nil "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil"))
    (loop while (and node (not (equal node rdf-nil))) do
      (let ((first-tr (first (get-triples g :subject node :predicate rdf-first)))
            (rest-tr (first (get-triples g :subject node :predicate rdf-rest))))
        (when first-tr (push (triple-object first-tr) result))
        (setf node (when rest-tr (triple-object rest-tr)))))
    (nreverse result)))

(defun prop-shape-list-value (g ps pred)
  "Get the value of PRED on PS. If it points to an RDF list, expand it."
  (let ((tr (first (get-triples g :subject ps :predicate (sh-uri pred)))))
    (when tr
      (let ((obj (triple-object tr)))
        ;; Check if it's an RDF list head (has rdf:first)
        (if (get-triples g :subject obj :predicate "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")
            (rdf-list-to-list g obj)
            ;; Multiple direct values
            (mapcar #'triple-object (get-triples g :subject ps :predicate (sh-uri pred))))))))

(defun prop-shape-list-values (g ps pred)
  "The values of PRED on PS (parameters such as sh:in, sh:or or
sh:languageIn that take an RDF list) as a list of lists: the members of
each value that is an RDF list (NIL for the empty list rdf:nil, so
sh:or () is one empty list), and the values that are no RDF list taken
together as one more list, as PROP-SHAPE-LIST-VALUE takes them. With one
non-empty value, the only list is what PROP-SHAPE-LIST-VALUE gives."
  (let ((lists nil) (others nil))
    (dolist (obj (prop-shape-values g ps pred))
      (cond ((equal obj "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil")
             (push nil lists))
            ((get-triples g :subject obj :predicate "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")
             (push (rdf-list-to-list g obj) lists))
            (t (push obj others))))
    (nreverse (if others (cons (nreverse others) lists) lists))))

(defun shacl-parameter-integer (x)
  "The count or length given by the shape parameter X (sh:minCount,
sh:minLength ...): its number, or the integer its text starts with, or
NIL."
  (let ((v (lit-val x)))
    (if (numberp v) v (parse-integer (princ-to-string v) :junk-allowed t))))

(defun shacl-pattern-scanners (g shape)
  "A (pattern . scanner) pair for each sh:pattern value of SHAPE, the
scanner compiled with the first sh:flags value of SHAPE as SPARQL REGEX
compiles its flags (XPATH-REGEX-SCANNER, SHACL 4.4.3): s (dot matches a
newline), m (^ and $ match at line ends), i (case insensitive), x
(whitespace in the pattern ignored), q (the pattern is matched as plain
text). A flag character other than these signals an error, as it does in
SPARQL REGEX."
  (let* ((flags (lit-val (prop-shape-value g shape "flags")))
         (flags (if (stringp flags) flags "")))
    (mapcar (lambda (p)
              (let ((pat (lit-val p)))
                (cons pat (xpath-regex-scanner pat flags))))
            (prop-shape-values g shape "pattern"))))

(defun shacl-result-value (val)
  "VAL, a value node, as the :value of a validation result: VAL itself,
except that the boolean false stored as a bare NIL (the Turtle keyword
false) becomes the interned xsd:boolean literal false. A :value of NIL
means that the result has no value; LIT-VAL of the literal is NIL."
  (if (null val) (intern-literal nil +xsd-boolean+) val))

;;; ==========================================================================
;;; Constraint checking
;;; ==========================================================================

(defun check-property-shape (g focus-node prop-shape shape)
  "Check the built-in constraints of the property shape PROP-SHAPE against
FOCUS-NODE, and validate its value nodes against its sh:property shapes
(VALIDATE-AGAINST-SHAPE). Returns list of violations; their
sh:sourceShape is PROP-SHAPE (SHACL 3.6.2), or the nested shape that
produced them. The sh:sparql constraints and custom components of
PROP-SHAPE itself are run by VALIDATE-AGAINST-SHAPE. SHAPE is
the shape that has PROP-SHAPE as an sh:property value (PROP-SHAPE itself
when it is validated on its own). It is not used for the sibling shapes
of sh:qualifiedValueShapesDisjoint: SHACL 4.7.3 takes them from every
shape in G that has PROP-SHAPE as an sh:property value, so the result
does not depend on which parent led to PROP-SHAPE.
A component with one parameter (sh:datatype, sh:minCount, sh:pattern,
sh:in, sh:not ...) is checked once for each value of its parameter:
SHACL calls a shape with two sh:datatype or sh:minCount values
ill-formed, and checking each value on its own hides no violation.
sh:pattern uses the (first) sh:flags of the shape with each pattern.
sh:qualifiedValueShape, which has several parameters, uses one value of
each."
  (declare (ignorable shape))
  (flet ((params (name) (prop-shape-values g prop-shape name))
         (int-params (name)
           (remove nil (mapcar #'shacl-parameter-integer (prop-shape-values g prop-shape name))))
         (list-params (name) (prop-shape-list-values g prop-shape name)))
  (let* ((path (prop-shape-path g prop-shape))
         ;; Value nodes are a set (SHACL 3.7): a path can reach a node twice
         (values (remove-duplicates (resolve-path-values g focus-node path)
                                    :test #'equal :from-end t))
         (count (length values))
         (severity (shape-severity g prop-shape))
         (messages (shape-messages g prop-shape))
         ;; The parameter values, read once for all value nodes
         (datatypes (params "datatype"))
         (patterns (when values (shacl-pattern-scanners g prop-shape)))
         (node-kinds (params "nodeKind"))
         (in-lists (list-params "in"))
         (min-inclusives (params "minInclusive"))
         (max-inclusives (params "maxInclusive"))
         (min-exclusives (params "minExclusive"))
         (max-exclusives (params "maxExclusive"))
         (min-lengths (int-params "minLength"))
         (max-lengths (int-params "maxLength"))
         (classes (params "class"))
         (not-shapes (params "not"))
         (and-lists (list-params "and"))
         (or-lists (list-params "or"))
         (xone-lists (list-params "xone"))
         (violations nil))
   (flet ((viol (component message &key (value nil value-p))
            ;; A result of PROP-SHAPE for COMPONENT, e.g. "MinCount" for
            ;; sh:MinCountConstraintComponent
            (apply #'make-violation focus-node path prop-shape message
                   :component (sh-uri (concatenate 'string component "ConstraintComponent"))
                   :severity severity :messages messages
                   (when value-p (list :value (shacl-result-value value))))))
    ;; sh:minCount
    (dolist (n (int-params "minCount"))
      (when (< count n)
        (push (viol "MinCount" (format nil "minCount ~A but found ~A" n count))
              violations)))
    ;; sh:maxCount
    (dolist (n (int-params "maxCount"))
      (when (> count n)
        (push (viol "MaxCount" (format nil "maxCount ~A but found ~A" n count))
              violations)))
    ;; sh:hasValue — a check on the whole value set (SHACL 4.8.2): at least
    ;; one value node must equal the required value. Must run even when
    ;; VALUES is empty, and must push at most one violation, not one per value.
    (dolist (required (params "hasValue"))
      (unless (member required values :test #'equal)
        (push (viol "HasValue" (format nil "missing required value ~A" required))
              violations)))
    ;; Per-value constraints
    (dolist (val values)
      (let ((str (shacl-node-string val)))
      ;; sh:datatype
      (dolist (dt datatypes)
        (unless (value-matches-datatype-p val dt)
          (push (viol "Datatype" (format nil "expected datatype ~A" dt) :value val)
                violations)))
      ;; sh:pattern (SHACL 4.4.3: a blank node never matches)
      (loop for (pat . scanner) in patterns
            unless (and str (cl-ppcre:scan scanner str))
              do (push (viol "Pattern" (format nil "does not match pattern ~A" pat) :value val)
                       violations))
      ;; sh:nodeKind
      (dolist (nk node-kinds)
        (unless (value-matches-node-kind-p val nk)
          (push (viol "NodeKind" (format nil "expected nodeKind ~A" nk) :value val)
                violations)))
      ;; sh:in
      (dolist (allowed in-lists)
        (unless (member val allowed :test #'equal)
          (push (viol "In" (format nil "value not in allowed set") :value val)
                violations)))
      ;; sh:minInclusive
      (dolist (limit min-inclusives)
        (unless (shacl-value>= val limit)
          (push (viol "MinInclusive" (format nil "value ~A < minInclusive ~A" val limit)
                      :value val)
                violations)))
      ;; sh:maxInclusive
      (dolist (limit max-inclusives)
        (unless (shacl-value<= val limit)
          (push (viol "MaxInclusive" (format nil "value ~A > maxInclusive ~A" val limit)
                      :value val)
                violations)))
      ;; sh:minExclusive
      (dolist (limit min-exclusives)
        (unless (shacl-value> val limit)
          (push (viol "MinExclusive" (format nil "value ~A <= minExclusive ~A" val limit)
                      :value val)
                violations)))
      ;; sh:maxExclusive
      (dolist (limit max-exclusives)
        (unless (shacl-value< val limit)
          (push (viol "MaxExclusive" (format nil "value ~A >= maxExclusive ~A" val limit)
                      :value val)
                violations)))
      ;; sh:minLength (SHACL 4.4.1: a blank node always violates)
      (dolist (n min-lengths)
        (when (or (null str) (< (length str) n))
          (push (viol "MinLength" (format nil "length ~A < minLength ~A"
                                          (if str (length str) "of a blank node") n)
                      :value val)
                violations)))
      ;; sh:maxLength (SHACL 4.4.2: a blank node always violates)
      (dolist (n max-lengths)
        (when (or (null str) (> (length str) n))
          (push (viol "MaxLength" (format nil "length ~A > maxLength ~A"
                                          (if str (length str) "of a blank node") n)
                      :value val)
                violations)))
      ;; sh:class (SHACL 4.1.1: a SHACL instance, so subclasses count)
      (dolist (cls classes)
        (unless (shacl-instance-p g val cls)
          (push (viol "Class" (format nil "~A is not an instance of ~A" val cls) :value val)
                violations)))
      ;; sh:not — value must NOT satisfy the sub-shape
      (dolist (not-shape not-shapes)
        (when (check-value-against-subshape g val not-shape)
          (push (viol "Not" "value satisfies sh:not constraint (should not)" :value val)
                violations)))
      ;; sh:and — value must satisfy ALL sub-shapes
      (dolist (and-shapes and-lists)
        (when and-shapes
          (unless (every (lambda (ss) (check-value-against-subshape g val ss)) and-shapes)
            (push (viol "And" "value does not satisfy all sh:and constraints" :value val)
                  violations))))
      ;; sh:or: value must satisfy AT LEAST ONE sub-shape (none of an
      ;; empty list, SHACL 4.6.3)
      (dolist (or-shapes or-lists)
        (unless (some (lambda (ss) (check-value-against-subshape g val ss)) or-shapes)
          (push (viol "Or" "value does not satisfy any sh:or constraint" :value val)
                violations)))
      ;; sh:xone — value must satisfy EXACTLY ONE sub-shape
      (dolist (xone-shapes xone-lists)
        (let ((pass-count (count-if (lambda (ss) (check-value-against-subshape g val ss))
                                    xone-shapes)))
          (unless (= 1 pass-count)
            (push (viol "Xone" (format nil "sh:xone expects exactly 1 match, got ~A" pass-count)
                        :value val)
                  violations))))))
    ;; sh:equals (SHACL 4.5.1): a result for each value node that is not a
    ;; value of $equals, and for each value of $equals that is not a value node
    (dolist (eq-path (params "equals"))
      (let ((other-vals (mapcar #'triple-object (get-triples g :subject focus-node :predicate eq-path))))
        (dolist (val (remove-duplicates (set-difference values other-vals :test #'equal)
                                        :test #'equal))
          (push (viol "Equals" (format nil "value ~A not among the values of ~A" val eq-path)
                      :value val)
                violations))
        (dolist (val (remove-duplicates (set-difference other-vals values :test #'equal)
                                        :test #'equal))
          (push (viol "Equals" (format nil "value ~A of ~A not among the values" val eq-path)
                      :value val)
                violations))))
    ;; sh:disjoint
    (dolist (disj-path (params "disjoint"))
      (let ((other-vals (mapcar #'triple-object (get-triples g :subject focus-node :predicate disj-path))))
        (dolist (val values)
          (when (member val other-vals :test #'equal)
            (push (viol "Disjoint" (format nil "value ~A also in ~A" val disj-path) :value val)
                  violations)))))
    ;; sh:lessThan (SHACL 4.5.3): a result for each pair of a value node
    ;; and a value of $lessThan that are not in the relation
    (dolist (lt-path (params "lessThan"))
      (let ((other-vals (mapcar #'triple-object (get-triples g :subject focus-node :predicate lt-path))))
        (dolist (val values)
          (dolist (ov other-vals)
            (unless (shacl-value< val ov)
              (push (viol "LessThan" (format nil "~A not < ~A" val ov) :value val)
                    violations))))))
    ;; sh:lessThanOrEquals (SHACL 4.5.4): one result per failing pair
    (dolist (lte-path (params "lessThanOrEquals"))
      (let ((other-vals (mapcar #'triple-object (get-triples g :subject focus-node :predicate lte-path))))
        (dolist (val values)
          (dolist (ov other-vals)
            (unless (shacl-value<= val ov)
              (push (viol "LessThanOrEquals" (format nil "~A not <= ~A" val ov) :value val)
                    violations))))))
    ;; sh:uniqueLang (SHACL 4.4.5): one result, without sh:value, for each
    ;; language tag that two or more value nodes use
    (when (some #'shacl-true-p (params "uniqueLang"))
      (let ((seen nil) (reported nil))
        (dolist (val values)
          (let ((lang (when (rdf-literal-p val) (rdf-literal-language val))))
            (when (and lang (plusp (length lang)))
              (cond ((not (member lang seen :test #'string-equal))
                     (push lang seen))
                    ((not (member lang reported :test #'string-equal))
                     (push lang reported)
                     (push (viol "UniqueLang" (format nil "duplicate language: ~A" lang))
                           violations))))))))
    ;; sh:qualifiedValueShape
    (let ((qvs (prop-shape-value g prop-shape "qualifiedValueShape")))
      (when qvs
        (let* ((qmin (lit-val (prop-shape-value g prop-shape "qualifiedMinCount")))
               (qmax (lit-val (prop-shape-value g prop-shape "qualifiedMaxCount")))
               (disjoint-p (shacl-true-p (prop-shape-value g prop-shape "qualifiedValueShapesDisjoint")))
               ;; Sibling shapes (SHACL 4.7.3): the values of
               ;; sh:property/sh:qualifiedValueShape of every shape that
               ;; has PROP-SHAPE as an sh:property value, whatever their
               ;; sh:path, minus QVS itself
               (sibling-qvs (when disjoint-p
                              (let ((siblings nil))
                                (dolist (tr (get-triples g :predicate (sh-uri "property")
                                                           :object prop-shape))
                                  (dolist (ps (shape-property-shapes g (triple-subject tr)))
                                    (dolist (s-qvs (prop-shape-values g ps "qualifiedValueShape"))
                                      (unless (equal s-qvs qvs)
                                        (pushnew s-qvs siblings :test #'equal)))))
                                siblings)))
               (conforming (count-if (lambda (val)
                                       (and (check-value-against-subshape g val qvs)
                                            ;; If disjoint, exclude values matching siblings
                                            (or (not disjoint-p)
                                                (not (some (lambda (sib)
                                                             (check-value-against-subshape g val sib))
                                                           sibling-qvs)))))
                                     values)))
          (when qmin
            (let ((n (if (numberp qmin) qmin (parse-integer (princ-to-string qmin) :junk-allowed t))))
              (when (and n (< conforming n))
                (push (viol "QualifiedMinCount"
                            (format nil "qualifiedMinCount ~A but ~A conform" n conforming))
                      violations))))
          (when qmax
            (let ((n (if (numberp qmax) qmax (parse-integer (princ-to-string qmax) :junk-allowed t))))
              (when (and n (> conforming n))
                (push (viol "QualifiedMaxCount"
                            (format nil "qualifiedMaxCount ~A but ~A conform" n conforming))
                      violations)))))))
    ;; sh:languageIn (SHACL 4.4.4): a value node that is not a literal or has
    ;; no matching language tag violates
    (dolist (lang-list (list-params "languageIn"))
      (dolist (val values)
        (let ((lang (when (rdf-literal-p val) (rdf-literal-language val))))
          (unless (and lang (shacl-language-matches-p lang lang-list))
            (push (viol "LanguageIn"
                        (if lang
                            (format nil "language ~A not in ~S" lang (mapcar #'lit-val lang-list))
                            "value has no language tag")
                        :value val)
                  violations)))))
    ;; sh:node
    (dolist (node-shape (params "node"))
      (dolist (val values)
        (unless (check-value-against-subshape g val node-shape)
          (push (viol "Node" (format nil "does not conform to ~A" node-shape) :value val)
                violations))))
    ;; Nested sh:property (SHACL 4.7.2): each value node is a focus node of
    ;; the nested property shape, which reports its own results, those of
    ;; its sh:sparql constraints and custom components included
    (let ((nested-props (shape-property-shapes g prop-shape)))
      (when nested-props
        (dolist (val values)
          (dolist (nps nested-props)
            (setf violations (nconc violations
                                    (validate-against-shape g val nps prop-shape)))))))
    violations))))

(defun shape-deactivated-p (g shape)
  "Is SHAPE deactivated (sh:deactivated true)?"
  (shacl-true-p (prop-shape-value g shape "deactivated")))

(defun make-violation (focus-node path shape message
                       &key value component source-constraint severity messages)
  "A validation result plist (SHACL 3.6.2). SHAPE is the sh:sourceShape,
COMPONENT the sh:sourceConstraintComponent IRI, SOURCE-CONSTRAINT the
sh:sourceConstraint (SPARQL-based constraints). SEVERITY defaults to
sh:Violation. MESSAGES are the sh:message values (RDF literals) that
apply; when there are any, :result-message is the text of the first one
and :result-messages lists them all, otherwise :result-message is
MESSAGE, a text Ariadne generates."
  (list* :focus-node focus-node
         :result-path path
         :source-shape shape
         :result-message (if messages (princ-to-string (lit-val (first messages))) message)
         :value value
         :result-severity (or severity (sh-uri "Violation"))
         :source-constraint-component component
         (append (when source-constraint (list :source-constraint source-constraint))
                 (when messages (list :result-messages messages)))))

(defun shape-severity (g shape)
  "The sh:severity of SHAPE, sh:Violation when it has none (SHACL 2.1.4)."
  (or (prop-shape-value g shape "severity") (sh-uri "Violation")))

(defun shape-messages (g shape)
  "The sh:message values of SHAPE (SHACL 2.1.5), as stored in G."
  (prop-shape-values g shape "message"))

(defun shacl-instance-p (g node class)
  "Is NODE a SHACL instance of CLASS: does it have an rdf:type that is
CLASS or a (transitive) rdfs:subClassOf CLASS (SHACL 1.1)?"
  (and (stringp node)
       (or (has-triple-p g node *rdf-type* class)
           (some (lambda (sub) (has-triple-p g node *rdf-type* sub))
                 (all-subclasses g class)))))

(defun shacl-node-string (val)
  "The string SHACL's str() gives for VAL, as used by sh:pattern,
sh:minLength and sh:maxLength, or NIL for a blank node, which these
constraints reject. It is the string SPARQL STR gives
(SPARQL-LEXICAL-FORM): an IRI as it is, a literal in its lexical form
(the one it was written with when Ariadne kept it), and a bare Lisp
value in the lexical form the exporters write for it
(EXPORT-LITERAL-PARTS), e.g. 100000000000000000000.0 for the single
float 1.0e20 and 3.5 for the ratio 7/2."
  (if (and (stringp val) (blank-node-p val))
      nil
      (sparql-lexical-form val)))

(defun shacl-language-matches-p (lang ranges)
  "Does the language tag LANG match one of the basic language ranges
RANGES (SPARQL langMatches)?"
  (some (lambda (range)
          (let ((range (princ-to-string (lit-val range))))
            (or (string= range "*")
                (string-equal lang range)
                (and (> (length lang) (length range))
                     (char= #\- (char lang (length range)))
                     (string-equal (subseq lang 0 (length range)) range)))))
        ranges))

(defparameter +shacl-xsd-integer-ranges+
  '(("integer") ("long" . (-9223372036854775808 . 9223372036854775807))
    ("int" . (-2147483648 . 2147483647)) ("short" . (-32768 . 32767)) ("byte" . (-128 . 127))
    ("unsignedLong" . (0 . 18446744073709551615)) ("unsignedInt" . (0 . 4294967295))
    ("unsignedShort" . (0 . 65535)) ("unsignedByte" . (0 . 255))
    ("nonNegativeInteger" . (0 . nil)) ("positiveInteger" . (1 . nil))
    ("nonPositiveInteger" . (nil . 0)) ("negativeInteger" . (nil . -1)))
  "Local names of xsd:integer and its derived datatypes with their value
ranges (min . max), NIL meaning unbounded.")

(defun xsd-literal-well-formed-p (lit)
  "Is the literal LIT, whose datatype is an XSD datatype, well-formed: is
its lexical form (or the value the importer stored for it) in the
datatype's lexical space and range (SHACL 4.1.2 rejects ill-formed
literals)? Importers keep the lexical string when they can't parse a
literal, e.g. \"aldi\"^^xsd:integer or \"300\"^^xsd:byte, so such a string
is checked here. Datatypes not listed below are taken as well-formed. The
importers store an ill-formed xsd:boolean such as \"none\" as its string
too, so it is rejected."
  (let* ((dt (rdf-literal-datatype lit))
         (local (subseq dt (length *xsd*)))
         (v (rdf-literal-value lit))
         (range (assoc local +shacl-xsd-integer-ranges+ :test #'string=)))
    (cond
      (range
       (let ((n (sparql-number-value lit))
             (lo (cadr range)) (hi (cddr range)))
         (and (integerp n) (or (null lo) (>= n lo)) (or (null hi) (<= n hi)))))
      ((string= local "decimal")
       (or (realp v) (and (stringp v) (cl-ppcre:scan "^\\s*[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)\\s*$" v))))
      ((member local '("float" "double") :test #'string=)
       (or (realp v)
           (and (stringp v)
                (cl-ppcre:scan "^\\s*([+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?|[+-]?INF|NaN)\\s*$" v))))
      ((string= local "boolean")
       (or (member v '(t nil)) (and (stringp v) (member v '("true" "false" "1" "0") :test #'string=))))
      ((member local '("dateTime" "date") :test #'string=)
       (or (typep v 'local-time:timestamp)
           (and (stringp v) (xsd-datetime-instant lit)
                (eq (null (search "T" v)) (string= local "date")))))
      (t t))))

(defun value-matches-datatype-p (val datatype)
  "Check if VAL matches the expected datatype (SHACL 4.1.2): VAL is a
literal of DATATYPE and, for XSD datatypes, well-formed. An IRI or blank
node never matches; a Lisp string without an IRI scheme is a plain
literal (xsd:string). A bare Lisp value has the datatype SPARQL DATATYPE
and the exporters give it (EXPORT-LITERAL-PARTS), compared exactly: an
integer is an xsd:integer, a double float an xsd:double, a finite single
float or a ratio an xsd:decimal, an infinite or NaN float an xsd:double,
T and NIL xsd:boolean, and a local-time timestamp an xsd:dateTime."
  (cond
    ((rdf-literal-p val)
     (and (equal (rdf-literal-datatype val) datatype)
          (or (not (eql 0 (search *xsd* datatype)))
              (xsd-literal-well-formed-p val))))
    ((stringp val)
     (and (sparql-raw-string-literal-p val)
          (equal datatype (concatenate 'string *xsd* "string"))))
    ((or (realp val) (member val '(t nil)))
     (equal datatype (nth-value 1 (export-literal-parts val))))
    ((typep val 'local-time:timestamp)
     (equal datatype +xsd-datetime+))
    (t nil)))

(defun value-matches-node-kind-p (val node-kind)
  "Check if VAL matches the expected sh:nodeKind.
Kind is decided by type, as elsewhere in Ariadne: a string is a blank node
if it starts with _: and an IRI otherwise; anything else (rdf-literal,
number, boolean, timestamp) is a literal."
  (let ((kind (cond ((not (stringp val)) :literal)
                    ((blank-node-p val) :blank-node)
                    (t :iri))))
    (flet ((kind-in (&rest kinds) (member kind kinds)))
      (cond
        ((equal node-kind (sh-uri "IRI")) (kind-in :iri))
        ((equal node-kind (sh-uri "Literal")) (kind-in :literal))
        ((equal node-kind (sh-uri "BlankNode")) (kind-in :blank-node))
        ((equal node-kind (sh-uri "BlankNodeOrIRI")) (kind-in :blank-node :iri))
        ((equal node-kind (sh-uri "IRIOrLiteral")) (kind-in :iri :literal))
        ((equal node-kind (sh-uri "BlankNodeOrLiteral")) (kind-in :blank-node :literal))
        (t t)))))

;;; ==========================================================================
;;; Sub-shape checking (for logical operators)
;;; ==========================================================================

(defvar *shacl-components* :unset
  "The custom constraint components (FIND-CONSTRAINT-COMPONENTS) of the
graph SHACL-VALIDATE is validating, or :UNSET outside SHACL-VALIDATE.")

(defvar *shacl-shape-stack* nil
  "The (shape . focus-node) pairs VALIDATE-AGAINST-SHAPE is validating on
the current path, innermost first, to stop recursive shapes.")

(defvar *shacl-warned-constraints* nil
  "Within SHACL-VALIDATE, a hash table of the constraint nodes already
warned about, so each ill-formed constraint warns once per call.")

(defun shacl-graph-components (g)
  "The custom constraint components of G, computed once per SHACL-VALIDATE."
  (if (eq *shacl-components* :unset)
      (find-constraint-components g)
      *shacl-components*))

(defun validate-against-shape (g focus-node shape &optional (parent shape))
  "All validation results of validating FOCUS-NODE against SHAPE: the
built-in constraints of SHAPE (CHECK-NODE-CONSTRAINTS for a node shape,
CHECK-PROPERTY-SHAPE for a property shape), its sh:sparql constraints,
the custom constraint components whose mandatory parameters SHAPE has,
and its sh:property shapes, validated with FOCUS-NODE for a node shape
and with each value node for a property shape (SHACL 4.7.2). PARENT is
the shape that has SHAPE as an sh:property value, passed on to
CHECK-PROPERTY-SHAPE. A deactivated SHAPE gives no results (SHACL 2.1.6).
SHACL leaves validation with recursive shapes undefined; when SHAPE is
reached again for the same FOCUS-NODE while it is being validated (e.g.
a sh:node cycle, or sh:property through cyclic data), the inner
validation gives no results, so FOCUS-NODE conforms to it there."
  (let ((key (cons shape focus-node)))
    (when (or (shape-deactivated-p g shape)
              (member key *shacl-shape-stack* :test #'equal))
      (return-from validate-against-shape nil))
    (let* ((*shacl-shape-stack* (cons key *shacl-shape-stack*))
           (path (prop-shape-path g shape))
           (results (if path
                        (check-property-shape g focus-node shape parent)
                        (let ((node-results (check-node-constraints g focus-node shape)))
                          (dolist (ps (shape-property-shapes g shape) node-results)
                            (setf node-results
                                  (nconc node-results
                                         (validate-against-shape g focus-node ps shape))))))))
      (dolist (sc (prop-shape-values g shape "sparql"))
        (setf results (nconc results (check-sparql-constraint g focus-node sc shape :path path))))
      (dolist (comp (shacl-graph-components g))
        (multiple-value-bind (bindings present-p) (component-parameter-bindings g comp shape)
          (when present-p
            (setf results (nconc results
                                 (check-component-constraint g focus-node comp shape
                                                             :path path
                                                             :param-bindings bindings))))))
      results)))

(defun check-value-against-subshape (g val sub-shape)
  "Check a single value against a sub-shape. Returns T if valid.
Per SHACL 4.6 and 4.7.1, a member of sh:and/sh:or/sh:not/sh:xone/sh:node
(and a sh:qualifiedValueShape) is itself a shape; VAL conforms to it as a
focus node when validating VAL against it (VALIDATE-AGAINST-SHAPE) gives
no result. So a SUB-SHAPE with sh:path is checked on the values of its
path from VAL, one without on VAL itself, and its sh:property shapes,
sh:sparql constraints and custom components count at every depth. Every
value conforms to a deactivated SUB-SHAPE (SHACL 2.1.6)."
  (null (validate-against-shape g val sub-shape)))

;;; ==========================================================================
;;; Node-level constraint checking
;;; ==========================================================================

(defun check-node-constraints (g focus-node shape)
  "Check constraints placed directly on a NodeShape against the focus node.
The focus node is the only value node (SHACL 3.7), so results of value
constraints have it as sh:value. As in CHECK-PROPERTY-SHAPE, a component
with one parameter is checked once for each value of its parameter."
  (let ((violations nil)
        (val focus-node)
        (str (shacl-node-string focus-node))
        (severity (shape-severity g shape))
        (messages (shape-messages g shape)))
   (flet ((viol (component message &key (value focus-node) no-value path)
            ;; A result of SHAPE for COMPONENT, e.g. "Class" for
            ;; sh:ClassConstraintComponent; NO-VALUE: without sh:value
            (make-violation focus-node path shape message
                            :value (unless no-value (shacl-result-value value))
                            :component (sh-uri (concatenate 'string component "ConstraintComponent"))
                            :severity severity :messages messages))
          (params (name) (prop-shape-values g shape name)))
    ;; sh:class: the focus node must be a SHACL instance of each class
    (dolist (cls (params "class"))
      (unless (shacl-instance-p g focus-node cls)
        (push (viol "Class" (format nil "not an instance of ~A" cls))
              violations)))
    ;; sh:datatype
    (dolist (dt (params "datatype"))
      (unless (value-matches-datatype-p val dt)
        (push (viol "Datatype" (format nil "expected datatype ~A" dt))
              violations)))
    ;; sh:nodeKind
    (dolist (nk (params "nodeKind"))
      (unless (value-matches-node-kind-p val nk)
        (push (viol "NodeKind" (format nil "expected nodeKind ~A" nk))
              violations)))
    ;; sh:in
    (dolist (allowed (prop-shape-list-values g shape "in"))
      (unless (member val allowed :test #'equal)
        (push (viol "In" "value not in allowed set")
              violations)))
    ;; sh:hasValue (SHACL 4.8.2): the focus node must be the value; the
    ;; result has no sh:value
    (dolist (required (params "hasValue"))
      (unless (equal val required)
        (push (viol "HasValue" (format nil "expected hasValue ~A" required) :no-value t)
              violations)))
    ;; sh:pattern (a blank node never matches)
    (loop for (pat . scanner) in (shacl-pattern-scanners g shape)
          unless (and str (cl-ppcre:scan scanner str))
            do (push (viol "Pattern" (format nil "does not match pattern ~A" pat))
                     violations))
    ;; sh:minInclusive/maxInclusive/minExclusive/maxExclusive
    (dolist (mini (params "minInclusive"))
      (unless (shacl-value>= val mini)
        (push (viol "MinInclusive" (format nil "value < minInclusive ~A" mini))
              violations)))
    (dolist (maxi (params "maxInclusive"))
      (unless (shacl-value<= val maxi)
        (push (viol "MaxInclusive" (format nil "value > maxInclusive ~A" maxi))
              violations)))
    (dolist (mine (params "minExclusive"))
      (unless (shacl-value> val mine)
        (push (viol "MinExclusive" (format nil "value <= minExclusive ~A" mine))
              violations)))
    (dolist (maxe (params "maxExclusive"))
      (unless (shacl-value< val maxe)
        (push (viol "MaxExclusive" (format nil "value >= maxExclusive ~A" maxe))
              violations)))
    ;; sh:minLength/maxLength (a blank node always violates)
    (dolist (x (params "minLength"))
      (let ((n (shacl-parameter-integer x)))
        (when (and n (or (null str) (< (length str) n)))
          (push (viol "MinLength" (format nil "length < minLength ~A" n))
                violations))))
    (dolist (x (params "maxLength"))
      (let ((n (shacl-parameter-integer x)))
        (when (and n (or (null str) (> (length str) n)))
          (push (viol "MaxLength" (format nil "length > maxLength ~A" n))
                violations))))
    ;; sh:not
    (dolist (not-shape (params "not"))
      (when (check-value-against-subshape g val not-shape)
        (push (viol "Not" "satisfies sh:not (should not)")
              violations)))
    ;; sh:and
    (dolist (and-shapes (prop-shape-list-values g shape "and"))
      (when and-shapes
        (unless (every (lambda (ss) (check-value-against-subshape g val ss)) and-shapes)
          (push (viol "And" "does not satisfy all sh:and")
                violations))))
    ;; sh:or
    (dolist (or-shapes (prop-shape-list-values g shape "or"))
      (unless (some (lambda (ss) (check-value-against-subshape g val ss)) or-shapes)
        (push (viol "Or" "does not satisfy any sh:or")
              violations)))
    ;; sh:xone
    (dolist (xone-shapes (prop-shape-list-values g shape "xone"))
      (let ((pass-count (count-if (lambda (ss) (check-value-against-subshape g val ss))
                                  xone-shapes)))
        (unless (= 1 pass-count)
          (push (viol "Xone" (format nil "sh:xone expects 1 match, got ~A" pass-count))
                violations))))
    ;; sh:languageIn (node level): the focus node must be a literal with a
    ;; matching language tag
    (dolist (lang-list (prop-shape-list-values g shape "languageIn"))
      (let ((lang (when (rdf-literal-p val) (rdf-literal-language val))))
        (unless (and lang (shacl-language-matches-p lang lang-list))
          (push (viol "LanguageIn"
                      (if lang
                          (format nil "language ~A not in ~S" lang (mapcar #'lit-val lang-list))
                          "no language tag"))
                violations))))
    ;; sh:closed (SHACL 4.8.1): a result for each triple of the focus node
    ;; whose predicate is not a sh:path of a property shape of SHAPE or in
    ;; sh:ignoredProperties; sh:resultPath is the predicate, sh:value the
    ;; object
    (let ((closed (prop-shape-value g shape "closed")))
      (when (shacl-true-p closed)
        (let ((allowed-preds (mapcar (lambda (ps) (prop-shape-path g ps))
                                     (shape-property-shapes g shape)))
              (ignored (prop-shape-list-value g shape "ignoredProperties")))
          (dolist (ig ignored) (push ig allowed-preds))
          (when (stringp focus-node)
            (dolist (tr (get-triples g :subject focus-node))
              (unless (member (triple-predicate tr) allowed-preds :test #'equal)
                (push (viol "Closed" (format nil "predicate not allowed by sh:closed")
                            :path (triple-predicate tr) :value (triple-object tr))
                      violations)))))))
    ;; sh:equals (node level, SHACL 4.5.1): the focus node must be the only
    ;; value of $equals
    (dolist (eq-path (params "equals"))
      (let ((vals (remove-duplicates
                   (mapcar #'triple-object (get-triples g :subject focus-node :predicate eq-path))
                   :test #'equal)))
        (unless (member focus-node vals :test #'equal)
          (push (viol "Equals" (format nil "focus node not in values of ~A" eq-path))
                violations))
        (dolist (v (remove focus-node vals :test #'equal))
          (push (viol "Equals" (format nil "value ~A of ~A is not the focus node" v eq-path)
                      :value v)
                violations))))
    ;; sh:disjoint (node level): the focus node must not be a value of $disjoint
    (dolist (disj-path (params "disjoint"))
      (when (and (stringp focus-node)
                 (has-triple-p g focus-node disj-path focus-node))
        (push (viol "Disjoint" (format nil "focus node is a value of ~A" disj-path))
              violations)))
    ;; sh:node (node level): the focus node must conform to each referenced shape
    (dolist (ref-shape (params "node"))
      (unless (check-value-against-subshape g focus-node ref-shape)
        (push (viol "Node" (format nil "does not conform to ~A" ref-shape))
              violations)))
    violations)))

;;; ==========================================================================
;;; Main validation entry point
;;; ==========================================================================

(defun shacl-validate (g)
  "Validate graph G against all SHACL shapes defined within it.
Returns a plist with :conforms (boolean) and :results (list of violations).
Each focus node of each shape with targets is validated against the shape
with VALIDATE-AGAINST-SHAPE, so sh:sparql constraints and custom
constraint components apply at every depth: in sh:property shapes, and in
shapes reached through sh:node, sh:not, sh:and, sh:or, sh:xone and
sh:qualifiedValueShape (conformance checking). An sh:sparql constraint
without sh:select signals a SHACL-ILL-FORMED-SHAPE-WARNING once per call."
  (let ((*shacl-components* (find-constraint-components g))
        (*shacl-warned-constraints* (make-hash-table :test 'equal))
        (*shacl-shape-stack* nil)
        (all-violations nil))
    (dolist (shape (find-shapes g))
      (unless (shape-deactivated-p g shape)
        (dolist (focus (shape-targets g shape))
          (setf all-violations (nconc all-violations (validate-against-shape g focus shape))))))
    (list :conforms (null all-violations)
          :results all-violations)))

;;; ==========================================================================
;;; Validation report graph
;;; ==========================================================================

(defvar *shacl-report-bnode-counter* 0)

(defun shacl-report-new-bnode (g)
  "A fresh blank node for a report node, not used as a subject or object in G."
  (loop for label = (format nil "_:shacl-report-~D" (incf *shacl-report-bnode-counter*))
        unless (or (get-triples g :subject label) (get-triples g :object label))
          return label))

(defun shacl-report-copy-path (g report path)
  "Add a copy of the blank-node structure of PATH (a SHACL property path in
G) to REPORT and return the copy's root. IRIs are returned as they are.
Only the triples that make up the path are copied, read the way
RESOLVE-PATH-VALUES reads them: a node with rdf:first is a sequence path
(an RDF list of paths), otherwise the first of sh:inversePath,
sh:alternativePath (an RDF list of paths), sh:zeroOrMorePath,
sh:oneOrMorePath and sh:zeroOrOnePath that the node has. A node with none
of them is copied with all its triples. Every occurrence of a blank node
gets its own copy, so the copy shares no blank nodes with G or with other
copies; a blank node that refers back to one of its ancestors (a cycle)
reuses the ancestor's copy."
  (let ((rdf-first "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")
        (rdf-rest "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest"))
    (labels ((existing (node ancestors)
               (cdr (assoc node ancestors :test #'equal)))
             (copy-path (node ancestors)
               (cond ((not (blank-node-p node)) node)
                     ((existing node ancestors))
                     (t (let* ((new (shacl-report-new-bnode g))
                               (ancestors (acons node new ancestors))
                               (op (find-if (lambda (name)
                                              (get-triples g :subject node :predicate (sh-uri name)))
                                            '("inversePath" "alternativePath" "zeroOrMorePath"
                                              "oneOrMorePath" "zeroOrOnePath"))))
                          (cond ((get-triples g :subject node :predicate rdf-first)
                                 (fill-list node new ancestors))
                                (op
                                 (let ((obj (triple-object
                                             (first (get-triples g :subject node
                                                                   :predicate (sh-uri op))))))
                                   (add-triple report new (sh-uri op)
                                               (if (equal op "alternativePath")
                                                   (copy-list-node obj ancestors)
                                                   (copy-path obj ancestors)))))
                                (t
                                 (dolist (tr (get-triples g :subject node))
                                   (add-triple report new (triple-predicate tr)
                                               (copy-path (triple-object tr) ancestors)))))
                          new))))
             (copy-list-node (node ancestors)
               ;; An RDF list whose members are paths; rdf:nil stays as it is
               (cond ((not (blank-node-p node)) node)
                     ((existing node ancestors))
                     (t (let ((new (shacl-report-new-bnode g)))
                          (fill-list node new (acons node new ancestors))
                          new))))
             (fill-list (node new ancestors)
               (let ((first-tr (first (get-triples g :subject node :predicate rdf-first)))
                     (rest-tr (first (get-triples g :subject node :predicate rdf-rest))))
                 (when first-tr
                   (add-triple report new rdf-first (copy-path (triple-object first-tr) ancestors)))
                 (when rest-tr
                   (add-triple report new rdf-rest
                               (copy-list-node (triple-object rest-tr) ancestors))))))
      (copy-path path nil))))

(defun shacl-report-graph (g report)
  "Return a new graph holding REPORT, as returned by SHACL-VALIDATE for G,
as a SHACL validation report (SHACL 3.6): a blank node of type
sh:ValidationReport with sh:conforms (T or NIL, the values Ariadne uses
for the booleans true and false) and one sh:result per result plist. Each
result is a blank node of type sh:ValidationResult with sh:focusNode,
sh:resultSeverity, sh:sourceShape, and, when the plist has them,
sh:resultPath, sh:value, sh:resultMessage (each of :result-messages, the
sh:message literals, or else :result-message), sh:sourceConstraintComponent
(key :source-constraint-component) and sh:sourceConstraint (key
:source-constraint). A :value of NIL means no sh:value; a value node
that is the boolean false is the xsd:boolean literal false in the
results (SHACL-RESULT-VALUE), which is written as sh:value false. A result path that is a blank
node is copied from G with the triples that form the path, once per
result. String messages become xsd:string literals. Report blank nodes are
fresh and do not occur in G."
  (let* ((out (make-graph :name "urn:ariadne:shacl-report"))
         (report-node (shacl-report-new-bnode g)))
    (add-triple out report-node *rdf-type* (sh-uri "ValidationReport"))
    (add-triple out report-node (sh-uri "conforms") (if (getf report :conforms) t nil))
    (dolist (r (getf report :results))
      (let ((node (shacl-report-new-bnode g)))
        (flet ((add (pred obj) (add-triple out node (sh-uri pred) obj)))
          (add-triple out report-node (sh-uri "result") node)
          (add-triple out node *rdf-type* (sh-uri "ValidationResult"))
          (add "focusNode" (getf r :focus-node))
          (when (getf r :result-path)
            (add "resultPath" (shacl-report-copy-path g out (getf r :result-path))))
          (when (getf r :value)
            (add "value" (getf r :value)))
          (when (getf r :source-shape)
            (add "sourceShape" (getf r :source-shape)))
          (add "resultSeverity" (or (getf r :result-severity) (sh-uri "Violation")))
          (let ((msgs (getf r :result-messages))
                (msg (getf r :result-message)))
            (dolist (m (or msgs (when msg (list msg))))
              (add "resultMessage" (if (stringp m) (intern-literal m +xsd-string+) m))))
          (when (getf r :source-constraint-component)
            (add "sourceConstraintComponent" (getf r :source-constraint-component)))
          (when (getf r :source-constraint)
            (add "sourceConstraint" (getf r :source-constraint))))))
    out))

;;; ==========================================================================
;;; Custom constraint components
;;; ==========================================================================

(defun find-constraint-components (g)
  "Find all SHACL constraint components (resources with sh:parameter)."
  (remove-duplicates
   (mapcar #'triple-subject (get-triples g :predicate (sh-uri "parameter")))
   :test #'equal))

(defun component-parameters (g component)
  "Return list of (param-node path-uri optional-p) for a component."
  (mapcar (lambda (tr)
            (let* ((param (triple-object tr))
                   (path (prop-shape-path g param))
                   (opt (prop-shape-value g param "optional")))
              (list param path (shacl-true-p opt))))
          (get-triples g :subject component :predicate (sh-uri "parameter"))))

(defun shacl-parameter-name (path-uri)
  "The parameter name of a parameter whose sh:path is PATH-URI (SHACL
6.2.1): the part after the last # or, without #, after the last /."
  (let ((h (position #\# path-uri)))
    (if h
        (subseq path-uri (1+ h))
        (let ((s (position #\/ path-uri :from-end t)))
          (if s (subseq path-uri (1+ s)) path-uri)))))

(defun component-parameter-bindings (g component shape)
  "The parameter values of COMPONENT in SHAPE, as a list of
(parameter-name . value), and as second value whether SHAPE has a value
for every mandatory parameter, so that the values declare a constraint
of COMPONENT (SHACL 6.2)."
  (let ((bindings nil)
        (all-present t))
    (dolist (p (component-parameters g component))
      (destructuring-bind (param path-uri optional-p) p
        (declare (ignore param))
        (let ((val (when path-uri (prop-shape-value-any g shape path-uri))))
          (cond (val (push (cons (shacl-parameter-name path-uri) val) bindings))
                ((not optional-p) (setf all-present nil))))))
    (values bindings all-present)))

(define-condition shacl-failure (error)
  ((shape :initarg :shape :initform nil :reader shacl-failure-shape)
   (constraint :initarg :constraint :initform nil :reader shacl-failure-constraint)
   (focus-node :initarg :focus-node :initform nil :reader shacl-failure-focus-node)
   (reason :initarg :reason :initform "validation failed" :reader shacl-failure-reason)
   (cause :initarg :cause :initform nil :reader shacl-failure-cause))
  (:report (lambda (c stream)
             (format stream "~A (shape ~A, constraint ~A, focus node ~A)"
                     (shacl-failure-reason c) (shacl-failure-shape c)
                     (shacl-failure-constraint c) (shacl-failure-focus-node c))))
  (:documentation "Signalled by SHACL-VALIDATE when validation fails
(SHACL 3.6.1: a failure is reported instead of a validation result): an
sh:sparql constraint whose query has a solution with ?failure true, or
uses a feature SHACL forbids, or signals an error, and a SPARQL-based
validator of a custom constraint component whose query signals an error
or reassigns a pre-bound variable, and a query of either kind that uses
$PATH on a property shape whose sh:path is not a well-formed path.
SHAPE is the shape being validated,
CONSTRAINT the sh:sparql node or the constraint component, FOCUS-NODE
the focus node, REASON a text saying what went wrong, CAUSE the error
the query signalled, or NIL."))

(defun call-with-shacl-failure (thunk shape constraint focus-node what)
  "Call THUNK. An error it signals, other than a SHACL-FAILURE, is
signalled as a SHACL-FAILURE for SHAPE, CONSTRAINT and FOCUS-NODE with
the error as cause; its reason says that WHAT (a text such as \"the ASK
query of validator ...\") signalled the error, or is the error's text
when WHAT is NIL. The SHACL-FAILURE is signalled inside the handler, so
a backtrace still shows where the error happened."
  (handler-bind ((error (lambda (e)
                          (unless (typep e 'shacl-failure)
                            (error 'shacl-failure
                                   :shape shape :constraint constraint :focus-node focus-node
                                   :cause e
                                   :reason (if what
                                               (format nil "SHACL-SPARQL: ~A signalled an error: ~A"
                                                       what e)
                                               (princ-to-string e)))))))
    (funcall thunk)))

(defun shacl-query-path-text (g path query shape constraint focus-node)
  "The SPARQL property path that $PATH in QUERY stands for (SHACL-PATH-SPARQL
of PATH), or NIL when there is no PATH or QUERY doesn't use $PATH. The
path is rendered only for a query that uses it, so a constraint whose
query never mentions $PATH validates on a shape with an ill-formed
sh:path, as the built-in constraints do; for a query that uses $PATH an
ill-formed path signals a SHACL-FAILURE for SHAPE, CONSTRAINT and
FOCUS-NODE."
  (when (and path (cl-ppcre:scan "\\$PATH\\b" query))
    (handler-case (shacl-path-sparql g path)
      (error (e)
        (error 'shacl-failure
               :shape shape :constraint constraint :focus-node focus-node :cause e
               :reason (format nil "SHACL-SPARQL: the query uses $PATH, but the sh:path ~A ~
                                    of the shape is no SHACL path (~A)" path e))))))

(defun prop-shape-value-any (g shape predicate)
  "The first value of the full predicate IRI PREDICATE on SHAPE, or NIL."
  (let ((tr (first (get-triples g :subject shape :predicate predicate))))
    (when tr (triple-object tr))))

(defun component-validator (g component kind)
  "Get validator node for component. KIND is :node, :property, or :any."
  (let ((predicates (case kind
                      (:node (list "nodeValidator" "validator"))
                      (:property (list "propertyValidator" "validator"))
                      (t (list "validator" "nodeValidator" "propertyValidator")))))
    (dolist (pred predicates)
      (let ((tr (first (get-triples g :subject component :predicate (sh-uri pred)))))
        (when tr (return-from component-validator (triple-object tr)))))))

(defun check-component-constraint (g focus-node component shape &key path param-bindings)
  "Check a custom constraint component against a focus node. PATH is the
sh:path of SHAPE when it is a property shape; $PATH becomes its SPARQL
property path. An ASK validator of a property shape checks each value
node of PATH. Result messages (SHACL 5.3.2, 6.3): ?message, else the
sh:message values of SHAPE (SHACL 2.1.5, as written), else those of the
validator, else those of COMPONENT, with {?name} and {$name} filled in
from $this, the ASK validator's $value, the parameter values
PARAM-BINDINGS and the SELECT solution. A query that signals an error,
or reassigns a pre-bound variable with BIND, signals a SHACL-FAILURE
(SHACL 3.6.1)."
  (let* ((kind (if path :property :node))
         (validator (component-validator g component kind))
         (violations nil))
    (when validator
      (let* ((select-q (lit-val (prop-shape-value g validator "select")))
             (ask-q (lit-val (prop-shape-value g validator "ask")))
             (message "Custom constraint violation")
             (shape-msgs (shape-messages g shape))
             ;; Messages with templates: of the validator, else of the
             ;; component (SHACL 5.3.2)
             (template-msgs (unless shape-msgs
                              (or (shape-messages g validator)
                                  (shape-messages g component)))))
        (flet ((messages-for (lookup)
                 (or shape-msgs
                     (mapcar (lambda (m) (shacl-fill-message-template m lookup))
                             template-msgs)))
               (prebound (name value-node)
                 ;; The value of a pre-bound variable NAME, and whether
                 ;; it is one
                 (cond ((string= name "this") (values focus-node t))
                       ((and value-node (string= name "value")) (values value-node t))
                       (t (let ((pb (assoc name param-bindings :test #'string=)))
                            (if pb (values (cdr pb) t) (values nil nil)))))))
        ;; Check for BIND reassigning pre-bound variables (spec 6.3.3)
        (let ((raw-q (or select-q ask-q "")))
          (when (cl-ppcre:scan "(?i)\\bBIND\\b[^)]*\\bAS\\b\\s*[?$](value|this|PATH)\\b" raw-q)
            (error 'shacl-failure
                   :shape shape :constraint component :focus-node focus-node
                   :reason "SHACL-SPARQL: BIND reassigns pre-bound variable in validator")))
        (let ((prefix-str (collect-shacl-prefixes g validator))
              (path-text (shacl-query-path-text g path (or select-q ask-q "")
                                                shape component focus-node)))
          (flet ((substitute-params (q)
                   (let ((result (remove #\Return q)))
                     ;; Replace $this with value (SHACL B.3.4.2)
                     (setf result (shacl-replace-var
                                   "\\$this\\b" result (shacl-sparql-term focus-node)))
                     ;; Substituted terms can't be projected or grouped by
                     (setf result (shacl-project-focus-term
                                   result (shacl-sparql-term focus-node)))
                     ;; Replace $PATH with the SPARQL property path (SHACL 6.3)
                     (when path-text
                       (setf result (shacl-replace-var "\\$PATH\\b" result path-text)))
                     ;; Replace parameter variables ($name and ?name)
                     (dolist (pb param-bindings)
                       (let ((name (car pb))
                             (replacement (shacl-sparql-term (cdr pb))))
                         (setf result (shacl-replace-var
                                       (format nil "\\$~A\\b" name) result replacement))
                         (setf result (shacl-replace-var
                                       (format nil "\\?~A\\b" name) result replacement))))
                     (concatenate 'string prefix-str result))))
            (when select-q
              (let* ((q (substitute-params select-q)))
                (multiple-value-bind (solutions form vars)
                    ;; An error is a failure (SHACL 3.6.1), not a pass
                    (call-with-shacl-failure
                     (lambda () (let ((*package* (find-package :ariadne)))
                                  (sparql-solutions g q)))
                     shape component focus-node
                     (format nil "the SELECT query of validator ~A of component ~A"
                             validator component))
                  (when (eq form :select)
                    ;; One result per solution, mapped as for SPARQL-based
                    ;; constraints (SHACL 5.3.2, 6.3): ?value, else the
                    ;; value node (the focus node of a node validator)
                    (dolist (mu solutions)
                      (let ((path-binding (shacl-solution-binding mu vars "path"))
                            (message-binding (shacl-solution-binding mu vars "message")))
                        (flet ((lookup (name)
                                 (multiple-value-bind (v found) (prebound name nil)
                                   (if found
                                       (values v t)
                                       (shacl-solution-binding mu vars name)))))
                          (let ((messages (if message-binding
                                              (list message-binding)
                                              (messages-for #'lookup))))
                            (push (make-violation focus-node
                                                  (if (and (stringp path-binding)
                                                           (not (blank-node-p path-binding)))
                                                      path-binding
                                                      path)
                                                  shape
                                                  (if message-binding
                                                      (princ-to-string (lit-val message-binding))
                                                      message)
                                                  :value (shacl-solution-value mu vars path focus-node)
                                                  :component component
                                                  :severity (shape-severity g shape)
                                                  :messages messages)
                                  violations)))))))))
            (when ask-q
              (let* ((values-to-check
                       ;; The value nodes (SHACL 3.7), reached through any path
                       (if path
                           (remove-duplicates (resolve-path-values g focus-node path)
                                              :test #'equal :from-end t)
                           (list focus-node)))
                     (q-template (substitute-params ask-q)))
                (dolist (val values-to-check)
                  (let* ((q (shacl-replace-var
                             "[?$]value\\b" q-template (shacl-sparql-term val)))
                         (result (call-with-shacl-failure
                                  (lambda () (sparql-via-algebra g q))
                                  shape component focus-node
                                  (format nil "the ASK query of validator ~A of component ~A"
                                          validator component))))
                    (unless result
                      (flet ((lookup (name) (prebound name val)))
                        (push (make-violation focus-node
                                              (when path path)
                                              shape message
                                              :value (shacl-result-value val)
                                              :component component
                                              :severity (shape-severity g shape)
                                              :messages (messages-for #'lookup))
                              violations))))))))))))
    violations))

;;; ==========================================================================
;;; SPARQL-based constraints
;;; ==========================================================================

(defvar *shacl-sparql-forbidden*
  '("MINUS" "VALUES" "SERVICE" "INSERT" "DELETE" "LOAD" "CLEAR" "CREATE" "DROP"
    "COPY" "MOVE" "ADD")
  "SPARQL keywords forbidden in SHACL constraint queries.")

(defun strip-sparql-noise (str)
  "Remove string literals, IRIs (<...>), and #-comments from a SPARQL query
string, replacing each with a space. Used before naive keyword scans so that
words inside string literals, IRIs or comments are not mistaken for query
syntax."
  (let ((out (make-string-output-stream))
        (len (length str))
        (i 0))
    (loop while (< i len) do
      (let ((c (char str i)))
        (cond
          ;; # comment to end of line
          ((char= c #\#)
           (loop while (and (< i len) (char/= (char str i) #\Newline))
                 do (incf i))
           (write-char #\Space out))
          ;; IRI <...>
          ((char= c #\<)
           (let ((end (position #\> str :start i)))
             (if end
                 (progn (setf i (1+ end)) (write-char #\Space out))
                 (progn (write-char c out) (incf i)))))
          ;; Triple-quoted string literal """...""" or '''...'''
          ((and (member c '(#\" #\'))
                (<= (+ i 3) len)
                (char= c (char str (1+ i)))
                (char= c (char str (+ i 2))))
           (incf i 3)
           (loop while (< i len) do
             (cond
               ((and (<= (+ i 3) len)
                     (char= c (char str i))
                     (char= c (char str (1+ i)))
                     (char= c (char str (+ i 2))))
                (incf i 3) (return))
               ((char= #\\ (char str i)) (incf i 2))
               (t (incf i))))
           (write-char #\Space out))
          ;; Single-quoted string literal "..." or '...'
          ((member c '(#\" #\'))
           (incf i)
           (loop while (and (< i len) (char/= c (char str i)))
                 do (when (char= #\\ (char str i)) (incf i))
                    (incf i))
           (when (< i len) (incf i))
           (write-char #\Space out))
          (t (write-char c out) (incf i)))))
    (get-output-stream-string out)))

(defun check-shacl-sparql-allowed (query-str)
  "Signal error if SPARQL query uses features forbidden in SHACL constraints."
  (let ((upper-clean (string-upcase (strip-sparql-noise query-str))))
    ;; Forbidden keywords (checked on text with string literals, IRIs and
    ;; comments stripped, so e.g. a FILTER comparing against the literal
    ;; "LOAD" is not mistaken for the LOAD update operation)
    (dolist (kw *shacl-sparql-forbidden*)
      (when (cl-ppcre:scan (format nil "\\b~A\\b" kw) upper-clean)
        (error "SHACL-SPARQL: ~A not allowed in constraint queries" kw)))
    ;; Nested SELECT with SELECT * or different variables — unsupported.
    ;; Searched on upper-clean (literals, IRIs and comments stripped) so a
    ;; literal that merely contains the word SELECT isn't mistaken for a
    ;; second query.
    (let ((first-select (search "SELECT" upper-clean))
          (second-select nil))
      (when first-select
        (setf second-select (search "SELECT" upper-clean :start2 (+ first-select 6))))
      (when second-select
        ;; Allow if inner SELECT uses $THIS, reject SELECT * or other vars
        (let ((after (subseq upper-clean second-select)))
          (unless (cl-ppcre:scan "^SELECT\\s+\\$THIS\\b" after)
            (error "SHACL-SPARQL: unsupported subquery")))))
    ;; AS ?var for a pre-bound variable ($this, $PATH, $shapesGraph,
    ;; $currentShape), in BIND or elsewhere (SHACL 5.3.1, A). Variable
    ;; names are case-sensitive and matched whole, so $PATHX or ?This is
    ;; an ordinary variable; string literals, IRIs and comments are
    ;; stripped first.
    (when (cl-ppcre:scan "(?<![\\w:])(?i:AS)\\s*[?$](?:this|PATH|shapesGraph|currentShape)\\b"
                         (strip-sparql-noise query-str))
      (error "SHACL-SPARQL: AS ?var cannot reassign a pre-bound variable ($this, $PATH, ~
              $shapesGraph, $currentShape)"))))

(defun collect-shacl-prefixes (g resource)
  "Collect sh:prefixes declarations from resource, following owl:imports."
  (let ((prefix-strs nil)
        (visited nil))
    (labels ((collect-from (node)
               (unless (member node visited :test #'equal)
                 (push node visited)
                 ;; Direct sh:declare on this node
                 (dolist (dt (get-triples g :subject node :predicate (sh-uri "declare")))
                   (let* ((decl (triple-object dt))
                          (pfx (lit-val (prop-shape-value g decl "prefix")))
                          (ns (lit-val (prop-shape-value g decl "namespace"))))
                     (when (and pfx ns)
                       (push (format nil "PREFIX ~A: <~A>" pfx ns) prefix-strs))))
                 ;; Follow owl:imports
                 (dolist (it (get-triples g :subject node :predicate "http://www.w3.org/2002/07/owl#imports"))
                   (collect-from (triple-object it))))))
      (dolist (pf-triple (get-triples g :subject resource :predicate (sh-uri "prefixes")))
        (collect-from (triple-object pf-triple))))
    (if prefix-strs (format nil "~{~A~%~}" (nreverse prefix-strs)) "")))

(defun shacl-sparql-term (node)
  "Format a data-graph node as SPARQL term text for pre-binding.
Kind is decided by type, not spelling: a plain string is an IRI or blank
node (e.g. urn:example:pkg, mailto:..., _:b1) and becomes <...>. A literal
is written so that it parses back to the same value: rdf-literals keep
their datatype, language tag and escapes; Lisp booleans and numbers use
SPARQL's bare forms."
  (cond ((stringp node) (format nil "<~A>" node))
        ((eq node t) "true")
        ((null node) "false")
        ((integerp node) (princ-to-string node))
        ((realp node) (format nil "~F" node))
        ((rdf-literal-p node) (format-nt-term node))
        (t (format nil "\"~A\"" (escape-nt-string (princ-to-string node))))))

(defun shacl-replace-var (regex query term)
  "Replace each match of REGEX in QUERY with TERM, taken literally (TERM may
contain backslashes, which a replacement string would interpret)."
  (cl-ppcre:regex-replace-all regex query (lambda (&rest args) (declare (ignore args)) term)
                              :simple-calls t))

(defun shacl-project-focus-term (query focus-term)
  "After $this was replaced by FOCUS-TERM in QUERY, replace FOCUS-TERM by
the variable ?SHACLthis where it is an item of a SELECT clause or of a
GROUP BY clause: an RDF term can't be projected, and SELECT ?SHACLthis is
only valid with GROUP BY if ?SHACLthis is grouped too. ?SHACLthis is
unbound, so grouping by it puts all solutions in one group, as grouping by
the constant would."
  (let ((term (cl-ppcre:quote-meta-chars focus-term)))
    (dolist (clause '("SELECT\\s+(?:DISTINCT\\s+)?" "GROUP\\s+BY\\s+") query)
      (let ((pattern (concatenate 'string
                                  "(?i)(" clause "(?:(?:\\?\\w+|\\([^)]+\\))\\s+)*)"
                                  "(" term ")")))
        (loop for prev = nil then query
              do (setf query (cl-ppcre:regex-replace-all pattern query "\\1?SHACLthis"))
              until (equal query prev))))))

(defun shacl-solution-binding (mu vars name)
  "The value of the variable NAME (without ? or $) in the solution MU of
a SELECT query that projects VARS, or NIL when it is not projected or
not bound. A variable spelled NAME in the query is preferred; else the
name is compared without case, so NAME finds the upcased symbol
SPARQL-TOKENIZE makes for it. The second value is true when it is bound,
so a bound false (NIL) can be told from no binding."
  (flet ((candidate-p (b test)
           (and (symbolp (car b))
                (let ((n (symbol-name (car b))))
                  (and (> (length n) 1)
                       (member (char n 0) '(#\? #\$))
                       (funcall test n name :start1 1)))
                (or (not (listp vars)) (equal vars '("*"))
                    (member (car b) vars)))))
    (let ((cell (or (find-if (lambda (b) (candidate-p b #'string=)) mu)
                    (find-if (lambda (b) (candidate-p b #'string-equal)) mu))))
      (values (cdr cell) (and cell t)))))

(defun shacl-solution-value (mu vars path focus-node)
  "The :value of the result for the solution MU of a SPARQL-based
constraint or SELECT validator (SHACL 5.3.2): ?value when it is bound,
else the focus node for a node shape (no PATH), else NIL (no value). A
value that is the boolean false is the xsd:boolean literal false
(SHACL-RESULT-VALUE), also when ?value is bound to it."
  (multiple-value-bind (v bound) (shacl-solution-binding mu vars "value")
    (cond (bound (shacl-result-value v))
          (path nil)
          (t (shacl-result-value focus-node)))))

(defun shacl-template-text (value)
  "The text that replaces a {?name} or {$name} placeholder of a sh:message
for VALUE: an IRI or blank node as written, a literal as its lexical form."
  (if (rdf-literal-p value)
      (literal-lexical-form value)
      (if (stringp value) value (canonical-lexical-form value))))

(defun shacl-fill-message-template (message lookup)
  "MESSAGE, a sh:message literal, with each {?name} and {$name} replaced
by the text of the value LOOKUP gives for name (a function returning the
value and whether it has one, SHACL 5.3.2). A placeholder without a value
is left as written. The result is a literal with MESSAGE's datatype and
language tag; MESSAGE itself when nothing was replaced."
  (let ((text (when (rdf-literal-p message) (rdf-literal-value message))))
    (if (not (stringp text))
        message
        (let ((filled (cl-ppcre:regex-replace-all
                       "\\{[?$]([^{}?$\\s]+)\\}" text
                       (lambda (match name)
                         (multiple-value-bind (value found) (funcall lookup name)
                           (if found (shacl-template-text value) match)))
                       :simple-calls t)))
          (if (string= filled text)
              message
              (intern-literal filled (rdf-literal-datatype message)
                              (rdf-literal-language message)))))))

(define-condition shacl-ill-formed-shape-warning (warning)
  ((shape :initarg :shape :initform nil :reader shacl-ill-formed-shape-warning-shape)
   (constraint :initarg :constraint :initform nil
               :reader shacl-ill-formed-shape-warning-constraint)
   (reason :initarg :reason :initform "it is ill-formed"
           :reader shacl-ill-formed-shape-warning-reason))
  (:report (lambda (c stream)
             (format stream "SHACL: constraint ~A of shape ~A is ignored: ~A"
                     (shacl-ill-formed-shape-warning-constraint c)
                     (shacl-ill-formed-shape-warning-shape c)
                     (shacl-ill-formed-shape-warning-reason c))))
  (:documentation "Signalled by SHACL-VALIDATE for a constraint in the shapes
graph that is ill-formed and so gives no validation results, such as an
sh:sparql constraint without sh:select. SHAPE is the shape that has the
constraint, CONSTRAINT the constraint node, REASON a text saying what is
wrong."))

(defun shacl-warn-ill-formed (shape constraint reason)
  "Signal a SHACL-ILL-FORMED-SHAPE-WARNING for CONSTRAINT of SHAPE, once
per CONSTRAINT within a SHACL-VALIDATE call."
  (unless (and *shacl-warned-constraints*
               (gethash constraint *shacl-warned-constraints*))
    (when *shacl-warned-constraints*
      (setf (gethash constraint *shacl-warned-constraints*) t))
    (warn 'shacl-ill-formed-shape-warning
          :shape shape :constraint constraint :reason reason)))

(defun check-sparql-constraint (g focus-node constraint shape &key path)
  "Execute the sh:sparql constraint CONSTRAINT of SHAPE against FOCUS-NODE.
Returns list of violations. PATH is the sh:path of SHAPE when it is a
property shape; $PATH becomes its SPARQL property path (SHACL 5.3). A
SELECT query gives one result per solution,
mapped as SHACL 5.3.2 says: sh:resultPath is ?path when that is an IRI,
else PATH; sh:value is ?value, else the
focus node for a node shape; sh:resultMessage is ?message, else the
constraint's sh:message values with {?name} and {$name} filled in from
the solution and from $this, $currentShape and $shapesGraph. A solution
with ?failure true, a query with a feature SHACL forbids (MINUS, VALUES,
an update operation ...) and a query that signals an error signal a
SHACL-FAILURE. A deactivated constraint gives no
results. A constraint without sh:select is ill-formed (SHACL 5.1; sh:ask
is for validators of constraint components, SHACL 6.2.3.2): it gives no
results and signals a SHACL-ILL-FORMED-SHAPE-WARNING."
  (when (shape-deactivated-p g constraint)
    (return-from check-sparql-constraint nil))
  (let* ((select-query (lit-val (prop-shape-value g constraint "select")))
         (messages (shape-messages g constraint))
         (message (if messages
                      (princ-to-string (lit-val (first messages)))
                      "SPARQL constraint violation"))
         (severity (shape-severity g shape))
         (component (sh-uri "SPARQLConstraintComponent"))
         (prefix-str (let ((p (collect-shacl-prefixes g constraint)))
                       (if (string= p "") (collect-shacl-prefixes g shape) p)))
         (shapes-graph-uri (or (graph-name g) "urn:ariadne:default"))
         (violations nil))
    (unless select-query
      (shacl-warn-ill-formed
       shape constraint
       (format nil "the sh:sparql node has no sh:select, so it is not a SPARQL-based ~
                    constraint (SHACL 5.1) and gives no results~:[~;; sh:ask is for ~
                    validators of constraint components (SHACL 6.2.3.2)~]"
               (prop-shape-value g constraint "ask")))
      (return-from check-sparql-constraint nil))
    (let ((clean-query (remove #\Return select-query)))
      (call-with-shacl-failure (lambda () (check-shacl-sparql-allowed clean-query))
                               shape constraint focus-node nil)
      ;; Pre-binding per SHACL B.3.4.2: substitute variables with values
      (let ((fixed-query (shacl-replace-var
                          "\\$this\\b" clean-query (shacl-sparql-term focus-node))))
        (let ((path-text (shacl-query-path-text g path clean-query
                                                shape constraint focus-node)))
          (when path-text
            (setf fixed-query (shacl-replace-var "\\$PATH\\b" fixed-query path-text))))
        (setf fixed-query (cl-ppcre:regex-replace-all
                           "\\$shapesGraph\\b" fixed-query
                           (format nil "<~A>" shapes-graph-uri)))
        (setf fixed-query (cl-ppcre:regex-replace-all
                           "\\$currentShape\\b" fixed-query (format nil "<~A>" shape)))
        ;; Substituted terms can't be projected or grouped by: use ?SHACLthis
        (let* ((patched (shacl-project-focus-term fixed-query (shacl-sparql-term focus-node)))
               (full-query (concatenate 'string prefix-str patched)))
          (multiple-value-bind (solutions form vars)
              (call-with-shacl-failure
               (lambda () (let ((*package* (find-package :ariadne)))
                            (sparql-solutions g full-query (list (cons shapes-graph-uri g)))))
               shape constraint focus-node
               (format nil "the sh:select query of constraint ~A" constraint))
            (when (eq form :select)
              (dolist (mu solutions)
                (when (eq t (lit-val (shacl-solution-binding mu vars "failure")))
                  (error 'shacl-failure
                         :shape shape :constraint constraint :focus-node focus-node
                         :reason (format nil "SHACL-SPARQL: constraint ~A reported a failure"
                                         constraint)))
                (let* ((path-binding (shacl-solution-binding mu vars "path"))
                       (message-binding (shacl-solution-binding mu vars "message"))
                       (result-path (if (and (stringp path-binding)
                                             (not (blank-node-p path-binding)))
                                        path-binding
                                        path)))
                  (flet ((lookup (name)
                           ;; Pre-bound variables, then the solution
                           (cond ((string= name "this") (values focus-node t))
                                 ((string= name "currentShape") (values shape t))
                                 ((string= name "shapesGraph") (values shapes-graph-uri t))
                                 (t (shacl-solution-binding mu vars name)))))
                    (push (make-violation focus-node result-path shape
                                          (if message-binding
                                              (princ-to-string (lit-val message-binding))
                                              message)
                                          :value (shacl-solution-value mu vars path focus-node)
                                          :component component
                                          :source-constraint constraint
                                          :severity severity
                                          :messages (if message-binding
                                                        (list message-binding)
                                                        (mapcar (lambda (m)
                                                                  (shacl-fill-message-template
                                                                   m #'lookup))
                                                                messages)))
                          violations)))))))))
    violations))
