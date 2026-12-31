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

(defun resolve-path-values (g focus-node path)
  "Resolve values for a SHACL property path from focus-node.
PATH can be a simple URI or a blank node with path operators."
  (cond
    ;; Simple predicate path
    ((and (stringp path) (not (eql 0 (search "_:" path))))
     (mapcar #'triple-object (get-triples g :subject focus-node :predicate path)))
    ;; Complex path (blank node)
    ((stringp path)
     (let ((has-first (first (get-triples g :subject path :predicate "http://www.w3.org/1999/02/22-rdf-syntax-ns#first")))
           (inverse (first (get-triples g :subject path :predicate (sh-uri "inversePath"))))
           (alt-list (first (get-triples g :subject path :predicate (sh-uri "alternativePath"))))
           (zero-more (first (get-triples g :subject path :predicate (sh-uri "zeroOrMorePath"))))
           (one-more (first (get-triples g :subject path :predicate (sh-uri "oneOrMorePath"))))
           (zero-one (first (get-triples g :subject path :predicate (sh-uri "zeroOrOnePath")))))
       (cond
         ;; Sequence path (RDF list) — check first, takes priority
         (has-first
          (let ((steps (rdf-list-to-list g path)))
            (sequence-path-values g (list focus-node) steps)))
         ;; sh:inversePath
         (inverse
          (let ((pred (triple-object inverse)))
            (mapcar #'triple-subject (get-triples g :predicate pred :object focus-node))))
         ;; sh:alternativePath (RDF list of paths)
         (alt-list
          (let ((paths (rdf-list-to-list g (triple-object alt-list)))
                (results nil))
            (dolist (p paths)
              (setf results (nconc results (resolve-path-values g focus-node p))))
            results))
         ;; sh:zeroOrMorePath
         (zero-more
          (let ((pred (triple-object zero-more)))
            (transitive-path-values g focus-node pred t)))
         ;; sh:oneOrMorePath
         (one-more
          (let ((pred (triple-object one-more)))
            (transitive-path-values g focus-node pred nil)))
         ;; sh:zeroOrOnePath
         (zero-one
          (let ((pred (triple-object zero-one)))
            (cons focus-node (mapcar #'triple-object (get-triples g :subject focus-node :predicate pred)))))
         ;; Unknown — treat as simple
         (t (mapcar #'triple-object (get-triples g :subject focus-node :predicate path))))))
    (t nil)))

(defun transitive-path-values (g start pred include-self)
  "Follow predicate transitively. If INCLUDE-SELF, include the start node."
  (let ((visited (make-hash-table :test 'equal))
        (result nil))
    (when include-self (push start result) (setf (gethash start visited) t))
    (labels ((walk (node)
               (dolist (tr (get-triples g :subject node :predicate pred))
                 (let ((obj (triple-object tr)))
                   (unless (gethash obj visited)
                     (setf (gethash obj visited) t)
                     (push obj result)
                     (walk obj))))))
      (walk start))
    result))

(defun sequence-path-values (g nodes steps)
  "Follow a sequence of path steps."
  (dolist (step steps)
    (let ((next nil))
      (dolist (node nodes)
        (setf next (nconc next (resolve-path-values g node step))))
      (setf nodes next)))
  nodes)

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

;;; ==========================================================================
;;; Constraint checking
;;; ==========================================================================

(defun check-property-shape (g focus-node prop-shape shape)
  "Check the property shape PROP-SHAPE against FOCUS-NODE. Returns list of
violations; their sh:sourceShape is PROP-SHAPE (SHACL 3.6.2). SHAPE is
the shape that has PROP-SHAPE as an sh:property value (PROP-SHAPE itself
when it is validated on its own); sh:qualifiedValueShapesDisjoint looks up
the sibling property shapes there."
  (let* ((path (prop-shape-path g prop-shape))
         ;; Value nodes are a set (SHACL 1.5): a path can reach a node twice
         (values (remove-duplicates (resolve-path-values g focus-node path)
                                    :test #'equal :from-end t))
         (count (length values))
         (severity (shape-severity g prop-shape))
         (messages (shape-messages g prop-shape))
         (violations nil))
   (flet ((viol (component message &key (value nil value-p))
            ;; A result of PROP-SHAPE for COMPONENT, e.g. "MinCount" for
            ;; sh:MinCountConstraintComponent
            (apply #'make-violation focus-node path prop-shape message
                   :component (sh-uri (concatenate 'string component "ConstraintComponent"))
                   :severity severity :messages messages
                   (when value-p (list :value value)))))
    ;; sh:minCount
    (let ((min-c (lit-val (prop-shape-value g prop-shape "minCount"))))
      (when min-c
        (let ((n (if (stringp min-c) (parse-integer min-c :junk-allowed t) min-c)))
          (when (and n (< count n))
            (push (viol "MinCount" (format nil "minCount ~A but found ~A" n count))
                  violations)))))
    ;; sh:maxCount
    (let ((max-c (lit-val (prop-shape-value g prop-shape "maxCount"))))
      (when max-c
        (let ((n (if (stringp max-c) (parse-integer max-c :junk-allowed t) max-c)))
          (when (and n (> count n))
            (push (viol "MaxCount" (format nil "maxCount ~A but found ~A" n count))
                  violations)))))
    ;; sh:hasValue — a check on the whole value set (SHACL 4.8.3): at least
    ;; one value node must equal the required value. Must run even when
    ;; VALUES is empty, and must push at most one violation, not one per value.
    (let ((required (prop-shape-value g prop-shape "hasValue")))
      (when (and required (not (member required values :test #'equal)))
        (push (viol "HasValue" (format nil "missing required value ~A" required))
              violations)))
    ;; Per-value constraints
    (dolist (val values)
      (let ((str (shacl-node-string val)))
      ;; sh:datatype
      (let ((dt (prop-shape-value g prop-shape "datatype")))
        (when (and dt (not (value-matches-datatype-p val dt)))
          (push (viol "Datatype" (format nil "expected datatype ~A" dt) :value val)
                violations)))
      ;; sh:pattern (SHACL 4.4.3: a blank node never matches)
      (let ((pat (lit-val (prop-shape-value g prop-shape "pattern")))
            (flags (lit-val (prop-shape-value g prop-shape "flags"))))
        (when pat
          (let ((scanner (if (and flags (search "i" flags))
                             (cl-ppcre:create-scanner pat :case-insensitive-mode t)
                             pat)))
            (unless (and str (cl-ppcre:scan scanner str))
              (push (viol "Pattern" (format nil "does not match pattern ~A" pat) :value val)
                    violations)))))
      ;; sh:nodeKind
      (let ((nk (prop-shape-value g prop-shape "nodeKind")))
        (when (and nk (not (value-matches-node-kind-p val nk)))
          (push (viol "NodeKind" (format nil "expected nodeKind ~A" nk) :value val)
                violations)))
      ;; sh:in
      (let ((allowed (prop-shape-list-value g prop-shape "in")))
        (when (and allowed (not (member val allowed :test #'equal)))
          (push (viol "In" (format nil "value not in allowed set") :value val)
                violations)))
      ;; sh:minInclusive
      (let ((limit (prop-shape-value g prop-shape "minInclusive")))
        (when (and limit (not (shacl-value>= val limit)))
          (push (viol "MinInclusive" (format nil "value ~A < minInclusive ~A" val limit)
                      :value val)
                violations)))
      ;; sh:maxInclusive
      (let ((limit (prop-shape-value g prop-shape "maxInclusive")))
        (when (and limit (not (shacl-value<= val limit)))
          (push (viol "MaxInclusive" (format nil "value ~A > maxInclusive ~A" val limit)
                      :value val)
                violations)))
      ;; sh:minExclusive
      (let ((limit (prop-shape-value g prop-shape "minExclusive")))
        (when (and limit (not (shacl-value> val limit)))
          (push (viol "MinExclusive" (format nil "value ~A <= minExclusive ~A" val limit)
                      :value val)
                violations)))
      ;; sh:maxExclusive
      (let ((limit (prop-shape-value g prop-shape "maxExclusive")))
        (when (and limit (not (shacl-value< val limit)))
          (push (viol "MaxExclusive" (format nil "value ~A >= maxExclusive ~A" val limit)
                      :value val)
                violations)))
      ;; sh:minLength (SHACL 4.4.1: a blank node always violates)
      (let ((min-l (lit-val (prop-shape-value g prop-shape "minLength"))))
        (when min-l
          (let ((n (if (numberp min-l) min-l (parse-integer (princ-to-string min-l) :junk-allowed t))))
            (when (and n (or (null str) (< (length str) n)))
              (push (viol "MinLength" (format nil "length ~A < minLength ~A"
                                              (if str (length str) "of a blank node") n)
                          :value val)
                    violations)))))
      ;; sh:maxLength (SHACL 4.4.2: a blank node always violates)
      (let ((max-l (lit-val (prop-shape-value g prop-shape "maxLength"))))
        (when max-l
          (let ((n (if (numberp max-l) max-l (parse-integer (princ-to-string max-l) :junk-allowed t))))
            (when (and n (or (null str) (> (length str) n)))
              (push (viol "MaxLength" (format nil "length ~A > maxLength ~A"
                                              (if str (length str) "of a blank node") n)
                          :value val)
                    violations)))))
      ;; sh:class (SHACL 4.1.1: a SHACL instance, so subclasses count)
      (dolist (cls (prop-shape-values g prop-shape "class"))
        (unless (shacl-instance-p g val cls)
          (push (viol "Class" (format nil "~A is not an instance of ~A" val cls) :value val)
                violations)))
      ;; sh:not — value must NOT satisfy the sub-shape
      (let ((not-shape (prop-shape-value g prop-shape "not")))
        (when (and not-shape (check-value-against-subshape g val not-shape))
          (push (viol "Not" "value satisfies sh:not constraint (should not)" :value val)
                violations)))
      ;; sh:and — value must satisfy ALL sub-shapes
      (let ((and-shapes (prop-shape-list-value g prop-shape "and")))
        (when and-shapes
          (unless (every (lambda (ss) (check-value-against-subshape g val ss)) and-shapes)
            (push (viol "And" "value does not satisfy all sh:and constraints" :value val)
                  violations))))
      ;; sh:or — value must satisfy AT LEAST ONE sub-shape
      (let ((or-shapes (prop-shape-list-value g prop-shape "or")))
        (when or-shapes
          (unless (some (lambda (ss) (check-value-against-subshape g val ss)) or-shapes)
            (push (viol "Or" "value does not satisfy any sh:or constraint" :value val)
                  violations))))
      ;; sh:xone — value must satisfy EXACTLY ONE sub-shape
      (let ((xone-shapes (prop-shape-list-value g prop-shape "xone")))
        (when xone-shapes
          (let ((pass-count (count-if (lambda (ss) (check-value-against-subshape g val ss))
                                      xone-shapes)))
            (unless (= 1 pass-count)
              (push (viol "Xone" (format nil "sh:xone expects exactly 1 match, got ~A" pass-count)
                          :value val)
                    violations)))))))
    ;; sh:equals (SHACL 4.5.1): a result for each value node that is not a
    ;; value of $equals, and for each value of $equals that is not a value node
    (let ((eq-path (prop-shape-value g prop-shape "equals")))
      (when eq-path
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
                  violations)))))
    ;; sh:disjoint
    (let ((disj-path (prop-shape-value g prop-shape "disjoint")))
      (when disj-path
        (let ((other-vals (mapcar #'triple-object (get-triples g :subject focus-node :predicate disj-path))))
          (dolist (val values)
            (when (member val other-vals :test #'equal)
              (push (viol "Disjoint" (format nil "value ~A also in ~A" val disj-path) :value val)
                    violations))))))
    ;; sh:lessThan
    (let ((lt-path (prop-shape-value g prop-shape "lessThan")))
      (when lt-path
        (let ((other-vals (mapcar #'triple-object (get-triples g :subject focus-node :predicate lt-path))))
          (dolist (val values)
            (dolist (ov other-vals)
              (unless (shacl-value< val ov)
                (push (viol "LessThan" (format nil "~A not < ~A" val ov) :value val)
                      violations)))))))
    ;; sh:lessThanOrEquals
    (let ((lte-path (prop-shape-value g prop-shape "lessThanOrEquals")))
      (when lte-path
        (let ((other-vals (mapcar #'triple-object (get-triples g :subject focus-node :predicate lte-path))))
          (dolist (val values)
            (dolist (ov other-vals)
              (unless (shacl-value<= val ov)
                (push (viol "LessThanOrEquals" (format nil "~A not <= ~A" val ov) :value val)
                      violations)))))))
    ;; sh:uniqueLang (SHACL 4.5.5): one result, without sh:value, for each
    ;; language tag that two or more value nodes use
    (let ((ul (lit-val (prop-shape-value g prop-shape "uniqueLang"))))
      (when (or (eq ul t) (equal ul "true"))
        (let ((seen nil) (reported nil))
          (dolist (val values)
            (let ((lang (when (rdf-literal-p val) (rdf-literal-language val))))
              (when (and lang (plusp (length lang)))
                (cond ((not (member lang seen :test #'string-equal))
                       (push lang seen))
                      ((not (member lang reported :test #'string-equal))
                       (push lang reported)
                       (push (viol "UniqueLang" (format nil "duplicate language: ~A" lang))
                             violations)))))))))
    ;; sh:qualifiedValueShape
    (let ((qvs (prop-shape-value g prop-shape "qualifiedValueShape")))
      (when qvs
        (let* ((qmin (lit-val (prop-shape-value g prop-shape "qualifiedMinCount")))
               (qmax (lit-val (prop-shape-value g prop-shape "qualifiedMaxCount")))
               (disjoint-p (let ((d (lit-val (prop-shape-value g prop-shape "qualifiedValueShapesDisjoint"))))
                              (or (eq d t) (equal d "true"))))
               ;; Find sibling qualified shapes (same parent, same path, different qualifiedValueShape)
               (sibling-qvs (when disjoint-p
                               (let ((parent shape)
                                     (siblings nil))
                                 (dolist (ps (shape-property-shapes g parent))
                                   (when (and (not (equal ps prop-shape))
                                              (equal (prop-shape-path g ps) path))
                                     (let ((s-qvs (prop-shape-value g ps "qualifiedValueShape")))
                                       (when s-qvs (push s-qvs siblings)))))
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
    (let ((lang-list (prop-shape-list-value g prop-shape "languageIn")))
      (when lang-list
        (dolist (val values)
          (let ((lang (when (rdf-literal-p val) (rdf-literal-language val))))
            (unless (and lang (shacl-language-matches-p lang lang-list))
              (push (viol "LanguageIn"
                          (if lang
                              (format nil "language ~A not in ~S" lang (mapcar #'lit-val lang-list))
                              "value has no language tag")
                          :value val)
                    violations))))))
    ;; sh:node
    (let ((node-shape (prop-shape-value g prop-shape "node")))
      (when node-shape
        (dolist (val values)
          (unless (check-value-against-subshape g val node-shape)
            (push (viol "Node" (format nil "does not conform to ~A" node-shape) :value val)
                  violations)))))
    ;; Nested sh:property (SHACL 4.7.2): each value node is a focus node of
    ;; the nested property shape, which reports its own results
    (let ((nested-props (shape-property-shapes g prop-shape)))
      (when nested-props
        (dolist (val values)
          (dolist (nps nested-props)
            (unless (shape-deactivated-p g nps)
              (let ((nested-violations (check-property-shape g val nps prop-shape)))
                (setf violations (nconc violations nested-violations))))))))
    violations)))

(defun shape-deactivated-p (g shape)
  "Is SHAPE deactivated (sh:deactivated true)?"
  (let ((d (lit-val (prop-shape-value g shape "deactivated"))))
    (or (eq d t) (equal d "true"))))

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
  "The sh:severity of SHAPE, sh:Violation when it has none (SHACL 2.1.5)."
  (or (prop-shape-value g shape "severity") (sh-uri "Violation")))

(defun shape-messages (g shape)
  "The sh:message values of SHAPE (SHACL 2.1.5), as stored in G."
  (prop-shape-values g shape "message"))

(defun shacl-instance-p (g node class)
  "Is NODE a SHACL instance of CLASS: does it have an rdf:type that is
CLASS or a (transitive) rdfs:subClassOf CLASS (SHACL 1.5)?"
  (and (stringp node)
       (or (has-triple-p g node *rdf-type* class)
           (some (lambda (sub) (has-triple-p g node *rdf-type* sub))
                 (all-subclasses g class)))))

(defun shacl-node-string (val)
  "The string SHACL's str() gives for VAL, as used by sh:pattern,
sh:minLength and sh:maxLength, or NIL for a blank node, which these
constraints reject. Ariadne keeps values, not lexical forms, so a number
gives its printed form."
  (let ((v (lit-val val)))
    (cond ((and (stringp val) (blank-node-p val)) nil)
          ((stringp v) v)
          ((eq v t) "true")
          ((null v) "false")
          ((integerp v) (princ-to-string v))
          ((typep v 'local-time:timestamp) (local-time:format-timestring nil v))
          (t (princ-to-string v)))))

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
datatype's lexical space and range (SHACL 4.2.1 rejects ill-formed
literals)? Importers keep the lexical string when they can't parse a
literal, e.g. \"aldi\"^^xsd:integer or \"300\"^^xsd:byte, so such a string
is checked here. Datatypes not listed below are taken as well-formed. An
ill-formed xsd:boolean can't be told apart from false, because the
importers store it as false."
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
  "Check if VAL matches the expected datatype (SHACL 4.2.1): VAL is a
literal of DATATYPE and, for XSD datatypes, well-formed. An IRI or blank
node never matches; a Lisp string without an IRI scheme is a plain
literal (xsd:string)."
  (cond
    ((rdf-literal-p val)
     (and (equal (rdf-literal-datatype val) datatype)
          (or (not (eql 0 (search *xsd* datatype)))
              (xsd-literal-well-formed-p val))))
    ((stringp val)
     (and (sparql-raw-string-literal-p val)
          (equal datatype (concatenate 'string *xsd* "string"))))
    (t
     (let ((v val))
       (cond
         ((search "integer" datatype) (integerp v))
         ((search "decimal" datatype) (numberp v))
         ((search "float" datatype) (numberp v))
         ((search "double" datatype) (numberp v))
         ((equal datatype (concatenate 'string *xsd* "boolean")) (member v '(t nil)))
         ((search "dateTime" datatype) (typep v 'local-time:timestamp))
         (t nil))))))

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

(defun check-value-against-subshape (g val sub-shape)
  "Check a single value against a sub-shape's constraints. Returns T if valid.
Per SHACL 4.6.2, a member of sh:and/sh:or/sh:not/sh:xone/sh:node is itself a
shape; VAL conforms to it as a focus node. If SUB-SHAPE has sh:path, it is a
property shape, so conformance is checked by resolving the path from VAL,
not by applying its value constraints to VAL directly."
  (let ((path (prop-shape-path g sub-shape)))
    (when path
      (return-from check-value-against-subshape
        (null (check-property-shape g val sub-shape sub-shape)))))
  (let ((dt (prop-shape-value g sub-shape "datatype"))
        (pat (prop-shape-value g sub-shape "pattern"))
        (nk (prop-shape-value g sub-shape "nodeKind"))
        (mini (prop-shape-value g sub-shape "minInclusive"))
        (maxi (prop-shape-value g sub-shape "maxInclusive"))
        (mine (prop-shape-value g sub-shape "minExclusive"))
        (maxe (prop-shape-value g sub-shape "maxExclusive"))
        (cls (prop-shape-value g sub-shape "class"))
        (hv (prop-shape-value g sub-shape "hasValue"))
        (in-list (prop-shape-list-value g sub-shape "in"))
        (not-shape (prop-shape-value g sub-shape "not"))
        (and-shapes (prop-shape-list-value g sub-shape "and"))
        (or-shapes (prop-shape-list-value g sub-shape "or"))
        (xone-shapes (prop-shape-list-value g sub-shape "xone"))
        (prop-shapes (shape-property-shapes g sub-shape))
        (closed (lit-val (prop-shape-value g sub-shape "closed")))
        (node-ref (prop-shape-value g sub-shape "node")))
    (and (or (null dt) (value-matches-datatype-p val dt))
         (or (null pat) (not (stringp (lit-val val))) (cl-ppcre:scan (lit-val pat) (lit-val val)))
         (or (null nk) (value-matches-node-kind-p val nk))
         (or (null mini) (shacl-value>= val mini))
         (or (null maxi) (shacl-value<= val maxi))
         (or (null mine) (shacl-value> val mine))
         (or (null maxe) (shacl-value< val maxe))
         (or (null cls) (shacl-instance-p g val cls))
         (or (null hv) (equal val hv))
         (or (null in-list) (member val in-list :test #'equal))
         (or (null not-shape) (not (check-value-against-subshape g val not-shape)))
         (or (null and-shapes) (every (lambda (ss) (check-value-against-subshape g val ss)) and-shapes))
         (or (null or-shapes) (some (lambda (ss) (check-value-against-subshape g val ss)) or-shapes))
         (or (null xone-shapes) (= 1 (count-if (lambda (ss) (check-value-against-subshape g val ss)) xone-shapes)))
         (or (null prop-shapes)
             (every (lambda (ps)
                      (null (check-property-shape g val ps sub-shape)))
                    prop-shapes))
         ;; sh:closed
         (or (not (or (eq closed t) (equal closed "true")))
             (let ((allowed (mapcar (lambda (ps) (prop-shape-path g ps)) prop-shapes))
                   (ignored (prop-shape-list-value g sub-shape "ignoredProperties")))
               (dolist (ig ignored) (push ig allowed))
               (every (lambda (tr) (member (triple-predicate tr) allowed :test #'equal))
                      (get-triples g :subject val))))
         ;; sh:node (recursive)
         (or (null node-ref) (check-value-against-subshape g val node-ref)))))

;;; ==========================================================================
;;; Node-level constraint checking
;;; ==========================================================================

(defun check-node-constraints (g focus-node shape)
  "Check constraints placed directly on a NodeShape against the focus node.
The focus node is the only value node (SHACL 2.3.1), so results of value
constraints have it as sh:value."
  (let ((violations nil)
        (val focus-node)
        (str (shacl-node-string focus-node))
        (severity (shape-severity g shape))
        (messages (shape-messages g shape)))
   (flet ((viol (component message &key (value focus-node) path)
            ;; A result of SHAPE for COMPONENT, e.g. "Class" for
            ;; sh:ClassConstraintComponent
            (make-violation focus-node path shape message
                            :value value
                            :component (sh-uri (concatenate 'string component "ConstraintComponent"))
                            :severity severity :messages messages)))
    ;; sh:class: the focus node must be a SHACL instance of each class
    (dolist (cls (prop-shape-values g shape "class"))
      (unless (shacl-instance-p g focus-node cls)
        (push (viol "Class" (format nil "not an instance of ~A" cls))
              violations)))
    ;; sh:datatype
    (let ((dt (prop-shape-value g shape "datatype")))
      (when (and dt (not (value-matches-datatype-p val dt)))
        (push (viol "Datatype" (format nil "expected datatype ~A" dt))
              violations)))
    ;; sh:nodeKind
    (let ((nk (prop-shape-value g shape "nodeKind")))
      (when (and nk (not (value-matches-node-kind-p val nk)))
        (push (viol "NodeKind" (format nil "expected nodeKind ~A" nk))
              violations)))
    ;; sh:in
    (let ((allowed (prop-shape-list-value g shape "in")))
      (when (and allowed (not (member val allowed :test #'equal)))
        (push (viol "In" "value not in allowed set")
              violations)))
    ;; sh:hasValue (SHACL 4.8.1): the focus node must be the value; the
    ;; result has no sh:value
    (let ((required (prop-shape-value g shape "hasValue")))
      (when (and required (not (equal val required)))
        (push (viol "HasValue" (format nil "expected hasValue ~A" required) :value nil)
              violations)))
    ;; sh:pattern (a blank node never matches)
    (let ((pat (lit-val (prop-shape-value g shape "pattern")))
          (flags (lit-val (prop-shape-value g shape "flags"))))
      (when pat
        (let ((scanner (if (and flags (search "i" flags))
                           (cl-ppcre:create-scanner pat :case-insensitive-mode t)
                           pat)))
          (unless (and str (cl-ppcre:scan scanner str))
            (push (viol "Pattern" (format nil "does not match pattern ~A" pat))
                  violations)))))
    ;; sh:minInclusive/maxInclusive/minExclusive/maxExclusive
    (let ((mini (prop-shape-value g shape "minInclusive")))
      (when (and mini (not (shacl-value>= val mini)))
        (push (viol "MinInclusive" (format nil "value < minInclusive ~A" mini))
              violations)))
    (let ((maxi (prop-shape-value g shape "maxInclusive")))
      (when (and maxi (not (shacl-value<= val maxi)))
        (push (viol "MaxInclusive" (format nil "value > maxInclusive ~A" maxi))
              violations)))
    (let ((mine (prop-shape-value g shape "minExclusive")))
      (when (and mine (not (shacl-value> val mine)))
        (push (viol "MinExclusive" (format nil "value <= minExclusive ~A" mine))
              violations)))
    (let ((maxe (prop-shape-value g shape "maxExclusive")))
      (when (and maxe (not (shacl-value< val maxe)))
        (push (viol "MaxExclusive" (format nil "value >= maxExclusive ~A" maxe))
              violations)))
    ;; sh:minLength/maxLength (a blank node always violates)
    (let ((min-l (lit-val (prop-shape-value g shape "minLength"))))
      (when min-l
        (let ((n (if (numberp min-l) min-l (parse-integer (princ-to-string min-l) :junk-allowed t))))
          (when (and n (or (null str) (< (length str) n)))
            (push (viol "MinLength" (format nil "length < minLength ~A" n))
                  violations)))))
    (let ((max-l (lit-val (prop-shape-value g shape "maxLength"))))
      (when max-l
        (let ((n (if (numberp max-l) max-l (parse-integer (princ-to-string max-l) :junk-allowed t))))
          (when (and n (or (null str) (> (length str) n)))
            (push (viol "MaxLength" (format nil "length > maxLength ~A" n))
                  violations)))))
    ;; sh:not
    (let ((not-shape (prop-shape-value g shape "not")))
      (when (and not-shape (check-value-against-subshape g val not-shape))
        (push (viol "Not" "satisfies sh:not (should not)")
              violations)))
    ;; sh:and
    (let ((and-shapes (prop-shape-list-value g shape "and")))
      (when and-shapes
        (unless (every (lambda (ss) (check-value-against-subshape g val ss)) and-shapes)
          (push (viol "And" "does not satisfy all sh:and")
                violations))))
    ;; sh:or
    (let ((or-shapes (prop-shape-list-value g shape "or")))
      (when or-shapes
        (unless (some (lambda (ss) (check-value-against-subshape g val ss)) or-shapes)
          (push (viol "Or" "does not satisfy any sh:or")
                violations))))
    ;; sh:xone
    (let ((xone-shapes (prop-shape-list-value g shape "xone")))
      (when xone-shapes
        (let ((pass-count (count-if (lambda (ss) (check-value-against-subshape g val ss))
                                    xone-shapes)))
          (unless (= 1 pass-count)
            (push (viol "Xone" (format nil "sh:xone expects 1 match, got ~A" pass-count))
                  violations)))))
    ;; sh:languageIn (node level): the focus node must be a literal with a
    ;; matching language tag
    (let ((lang-list (prop-shape-list-value g shape "languageIn")))
      (when lang-list
        (let ((lang (when (rdf-literal-p val) (rdf-literal-language val))))
          (unless (and lang (shacl-language-matches-p lang lang-list))
            (push (viol "LanguageIn"
                        (if lang
                            (format nil "language ~A not in ~S" lang (mapcar #'lit-val lang-list))
                            "no language tag"))
                  violations)))))
    ;; sh:closed (SHACL 4.7.3): a result for each triple of the focus node
    ;; whose predicate is not a sh:path of a property shape of SHAPE or in
    ;; sh:ignoredProperties; sh:resultPath is the predicate, sh:value the
    ;; object
    (let ((closed (lit-val (prop-shape-value g shape "closed"))))
      (when (or (eq closed t) (equal closed "true"))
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
    (let ((eq-path (prop-shape-value g shape "equals")))
      (when eq-path
        (let ((vals (remove-duplicates
                     (mapcar #'triple-object (get-triples g :subject focus-node :predicate eq-path))
                     :test #'equal)))
          (unless (member focus-node vals :test #'equal)
            (push (viol "Equals" (format nil "focus node not in values of ~A" eq-path))
                  violations))
          (dolist (v (remove focus-node vals :test #'equal))
            (push (viol "Equals" (format nil "value ~A of ~A is not the focus node" v eq-path)
                        :value v)
                  violations)))))
    ;; sh:disjoint (node level): the focus node must not be a value of $disjoint
    (let ((disj-path (prop-shape-value g shape "disjoint")))
      (when disj-path
        (when (and (stringp focus-node)
                   (has-triple-p g focus-node disj-path focus-node))
          (push (viol "Disjoint" (format nil "focus node is a value of ~A" disj-path))
                violations))))
    ;; sh:node (node level): the focus node must conform to each referenced shape
    (dolist (ref-shape (prop-shape-values g shape "node"))
      (unless (check-value-against-subshape g focus-node ref-shape)
        (push (viol "Node" (format nil "does not conform to ~A" ref-shape))
              violations)))
    violations)))

;;; ==========================================================================
;;; Main validation entry point
;;; ==========================================================================

(defun shacl-validate (g)
  "Validate graph G against all SHACL shapes defined within it.
Returns a plist with :conforms (boolean) and :results (list of violations)."
  (let ((shapes (find-shapes g))
        (components (find-constraint-components g))
        (all-violations nil))
    (dolist (shape shapes)
      (unless (shape-deactivated-p g shape)
          (let ((targets (shape-targets g shape))
                (prop-shapes (shape-property-shapes g shape))
                ;; A shape with sh:path is a property shape (SHACL 2.3): its
                ;; constraints apply to the path's values, not to the focus node
                (is-prop-shape (prop-shape-path g shape))
                (sparql-constraints (mapcar #'triple-object
                                            (get-triples g :subject shape :predicate (sh-uri "sparql")))))
            (dolist (focus targets)
              (if is-prop-shape
                  (let ((violations (check-property-shape g focus shape shape)))
                    (setf all-violations (nconc all-violations violations)))
                  (let ((node-violations (check-node-constraints g focus shape)))
                    (setf all-violations (nconc all-violations node-violations))
                    (dolist (ps prop-shapes)
                      (unless (shape-deactivated-p g ps)
                        (let ((violations (check-property-shape g focus ps shape)))
                          (setf all-violations (nconc all-violations violations)))))))
              ;; SPARQL constraints
              (dolist (sc sparql-constraints)
                (let* ((path-uri (prop-shape-path g shape))
                       (violations (check-sparql-constraint g focus sc shape :path path-uri)))
                  (setf all-violations (nconc all-violations violations))))
              ;; Custom constraint components on the shape itself
              (dolist (comp components)
                (let ((params (component-parameters g comp))
                      (bindings nil)
                      (all-present t))
                  ;; Check if shape has values for all required parameters
                  (dolist (p params)
                    (let* ((path-uri (second p))
                           (optional-p (third p))
                           (val (when path-uri
                                  (let ((tr (first (get-triples g :subject shape :predicate path-uri))))
                                    (when tr (triple-object tr))))))
                      (if val
                          (let ((local (let ((h (position #\# path-uri)))
                                         (if h (subseq path-uri (1+ h))
                                             (let ((s (position #\/ path-uri :from-end t)))
                                               (if s (subseq path-uri (1+ s)) path-uri))))))
                            (push (cons local val) bindings))
                          (unless optional-p (setf all-present nil)))))
                  (when all-present
                    (let ((v (check-component-constraint g focus comp shape
                                                         :path is-prop-shape
                                                         :param-bindings bindings)))
                      (setf all-violations (nconc all-violations v))))))
              ;; Custom constraint components on property shapes
              (dolist (ps (unless is-prop-shape prop-shapes))
                (dolist (comp components)
                  (let ((params (component-parameters g comp))
                        (bindings nil)
                        (all-present t))
                    (dolist (p params)
                      (let* ((path-uri (second p))
                             (optional-p (third p))
                             (val (when path-uri
                                    (let ((tr (first (get-triples g :subject ps :predicate path-uri))))
                                      (when tr (triple-object tr))))))
                        (if val
                            (let ((local (let ((h (position #\# path-uri)))
                                           (if h (subseq path-uri (1+ h))
                                               (let ((s (position #\/ path-uri :from-end t)))
                                                 (if s (subseq path-uri (1+ s)) path-uri))))))
                              (push (cons local val) bindings))
                            (unless optional-p (setf all-present nil)))))
                    (when all-present
                      (let* ((ps-path (prop-shape-path g ps))
                             (v (check-component-constraint g focus comp ps
                                                            :path ps-path
                                                            :param-bindings bindings)))
                        (setf all-violations (nconc all-violations v)))))))))))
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
:source-constraint). A :value of NIL means no sh:value, so a value node
that is the boolean false is not written. A result path that is a blank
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
              (list param path (let ((v (lit-val opt))) (or (eq v t) (equal v "true"))))))
          (get-triples g :subject component :predicate (sh-uri "parameter"))))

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
  "Check a custom constraint component against a focus node."
  (let* ((kind (if path :property :node))
         (validator (component-validator g component kind))
         (violations nil))
    (when validator
      (let ((select-q (lit-val (prop-shape-value g validator "select")))
            (ask-q (lit-val (prop-shape-value g validator "ask")))
            (message (or (lit-val (prop-shape-value g validator "message"))
                         "Custom constraint violation"))
            ;; sh:message of the shape, else of the validator (SHACL 6.4)
            (messages (or (shape-messages g shape) (shape-messages g validator))))
        ;; Collect prefixes from validator
        ;; Check for BIND reassigning pre-bound variables (spec 6.3.3)
        (let ((raw-q (or select-q ask-q "")))
          (when (cl-ppcre:scan "(?i)\\bBIND\\b[^)]*\\bAS\\b\\s*[?$](value|this|PATH)\\b" raw-q)
            (error "SHACL-SPARQL: BIND reassigns pre-bound variable in validator")))
        (let ((prefix-str (collect-shacl-prefixes g validator)))
          (flet ((substitute-params (q)
                   (let ((result (remove #\Return q)))
                     ;; Replace $this with value (SHACL B.3.4.2)
                     (setf result (shacl-replace-var
                                   "\\$this\\b" result (shacl-sparql-term focus-node)))
                     ;; Substituted terms can't be projected or grouped by
                     (setf result (shacl-project-focus-term
                                   result (shacl-sparql-term focus-node)))
                     ;; Replace $PATH
                     (when path
                       (setf result (cl-ppcre:regex-replace-all
                                     "\\$PATH" result (format nil "<~A>" path))))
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
                    (handler-case (let ((*package* (find-package :ariadne)))
                                    (sparql-solutions g q))
                      (error () nil))
                  (when (eq form :select)
                    ;; One result per solution, mapped as for SPARQL-based
                    ;; constraints (SHACL 5.3.2, 6.3): ?value, else the
                    ;; value node (the focus node of a node validator)
                    (dolist (mu solutions)
                      (let ((path-binding (shacl-solution-binding mu vars "path"))
                            (value-binding (shacl-solution-binding mu vars "value"))
                            (message-binding (shacl-solution-binding mu vars "message")))
                        (push (make-violation focus-node
                                              (if (and (stringp path-binding)
                                                       (not (blank-node-p path-binding)))
                                                  path-binding
                                                  path)
                                              shape
                                              (if message-binding
                                                  (princ-to-string (lit-val message-binding))
                                                  message)
                                              :value (or value-binding (unless path focus-node))
                                              :component component
                                              :severity (shape-severity g shape)
                                              :messages (if message-binding
                                                            (list message-binding)
                                                            messages))
                              violations)))))))
            (when ask-q
              (let* ((values-to-check
                       (if path
                           (mapcar #'triple-object
                                   (get-triples g :subject focus-node :predicate path))
                           (list focus-node)))
                     (q-template (substitute-params ask-q)))
                (dolist (val values-to-check)
                  (let* ((q (shacl-replace-var
                             "[?$]value\\b" q-template (shacl-sparql-term val)))
                         (result (handler-case (sparql-via-algebra g q) (error () t))))
                    (unless result
                      (push (make-violation focus-node
                                            (when path path)
                                            shape message
                                            :value val
                                            :component component
                                            :severity (shape-severity g shape)
                                            :messages messages)
                            violations))))))))))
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
    ;; BIND reassigning pre-bound variables ($this, $PATH, $shapesGraph, $currentShape)
    (when (cl-ppcre:scan "(?i)\\bBIND\\b[^)]*\\bAS\\s*[?$](this|PATH|shapesGraph|currentShape)\\b"
                         query-str)
      (error "SHACL-SPARQL: BIND cannot reassign pre-bound variables"))
    ;; Unresolved pre-bound variables other than $this
    (let ((cleaned (cl-ppcre:regex-replace-all "(?i)\\$this\\b|\\$PATH\\b|\\$shapesGraph\\b|\\$currentShape\\b" query-str "")))
      (when (cl-ppcre:scan "\\$[A-Za-z]" cleaned)
        (error "SHACL-SPARQL: unresolved pre-bound variable")))))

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
  "The value of the variable NAME (without ? or $, compared without case)
in the solution MU of a SELECT query that projects VARS, or NIL when it
is not projected or not bound."
  (let ((cell (find-if (lambda (b)
                         (and (symbolp (car b))
                              (let ((n (symbol-name (car b))))
                                (and (> (length n) 1)
                                     (member (char n 0) '(#\? #\$))
                                     (string-equal n name :start1 1)))
                              (or (not (listp vars)) (equal vars '("*"))
                                  (member (car b) vars))))
                       mu)))
    (cdr cell)))

(defun check-sparql-constraint (g focus-node constraint shape &key path)
  "Execute the sh:sparql constraint CONSTRAINT of SHAPE against FOCUS-NODE.
Returns list of violations. A SELECT query gives one result per solution,
mapped as SHACL 5.3.2 says: sh:resultPath is ?path when that is an IRI,
else PATH (the sh:path of a property shape); sh:value is ?value, else the
focus node for a node shape; sh:resultMessage is ?message, else the
constraint's sh:message values. A solution with ?failure true signals an
error. A deactivated constraint gives no results, and so does one without
sh:select (sh:ask is for validators of constraint components, SHACL 6.2.3)."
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
         (violations nil))
    (when select-query
      (let ((clean-query (remove #\Return select-query)))
        (check-shacl-sparql-allowed clean-query)
      ;; Pre-binding per SHACL B.3.4.2: substitute variables with values
      (let ((fixed-query (shacl-replace-var
                           "\\$this\\b" clean-query (shacl-sparql-term focus-node))))
        (when path
          (setf fixed-query (cl-ppcre:regex-replace-all
                              "\\$PATH" fixed-query (format nil "<~A>" path))))
        (setf fixed-query (cl-ppcre:regex-replace-all
                            "\\$shapesGraph" fixed-query
                            (format nil "<~A>" (or (graph-name g) "urn:ariadne:default"))))
        (setf fixed-query (cl-ppcre:regex-replace-all
                            "\\$currentShape" fixed-query (format nil "<~A>" shape)))
        ;; Substituted terms can't be projected or grouped by: use ?SHACLthis
        (let* ((patched (shacl-project-focus-term fixed-query (shacl-sparql-term focus-node)))
               (full-query (concatenate 'string prefix-str patched))
               (shapes-graph-uri (or (graph-name g) "urn:ariadne:default")))
          (multiple-value-bind (solutions form vars)
              (let ((*package* (find-package :ariadne)))
                (sparql-solutions g full-query (list (cons shapes-graph-uri g))))
            (when (eq form :select)
              (dolist (mu solutions)
                (when (eq t (lit-val (shacl-solution-binding mu vars "failure")))
                  (error "SHACL-SPARQL: constraint ~A reported a failure" constraint))
                (let* ((path-binding (shacl-solution-binding mu vars "path"))
                       (value-binding (shacl-solution-binding mu vars "value"))
                       (message-binding (shacl-solution-binding mu vars "message"))
                       (result-path (if (and (stringp path-binding)
                                             (not (blank-node-p path-binding)))
                                        path-binding
                                        path)))
                  (push (make-violation focus-node result-path shape
                                        (if message-binding
                                            (princ-to-string (lit-val message-binding))
                                            message)
                                        :value (or value-binding (unless path focus-node))
                                        :component component
                                        :source-constraint constraint
                                        :severity severity
                                        :messages (if message-binding
                                                      (list message-binding)
                                                      messages))
                        violations)))))))))
    violations))
