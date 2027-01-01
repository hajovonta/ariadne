;;;; transactions.lisp
;;;; Basic transaction support with rollback

(in-package #:ariadne)

(defstruct (transaction (:constructor %make-transaction))
  graph
  (snapshot nil :type list)
  ;; ((s p o) . graph names) for each triple of the snapshot that has
  ;; graph names (TRIPLE-GRAPH-NAMES), NIL first when the triple was made
  ;; without one
  (graph-names nil :type list))

(defun begin-transaction (g)
  "Begin a transaction, capturing a snapshot of current triples and of
the named graphs they are in."
  (let ((triples (get-triples g)))
    (%make-transaction :graph g
                       :snapshot (mapcar (lambda (tr)
                                           (list (triple-subject tr)
                                                 (triple-predicate tr)
                                                 (triple-object tr)))
                                         triples)
                       :graph-names
                       (when (typep g 'graph)
                         (loop for tr in triples
                               for names = (triple-graph-names g tr)
                               when names
                                 collect (cons (list (triple-subject tr)
                                                     (triple-predicate tr)
                                                     (triple-object tr))
                                               (if (triple-graph tr)
                                                   names
                                                   (cons nil names))))))))

(defun rollback-transaction (tx)
  "Restore graph to the snapshot taken at begin-transaction, each triple
in the named graphs it was in then."
  (let ((g (transaction-graph tx)))
    (clear-graph g)
    (loop for ((s p o) . names) in (transaction-graph-names tx)
          do (dolist (name names)
               (add-triple g s p o :graph-name name)))
    (dolist (tr (transaction-snapshot tx))
      (add-triple g (first tr) (second tr) (third tr)))))

(defmacro with-transaction ((graph) &body body)
  "Execute BODY within a transaction. Rolls back on error."
  (let ((tx (gensym "TX")))
    `(let ((,tx (begin-transaction ,graph)))
       (handler-case
           (progn ,@body)
         (error (e)
           (rollback-transaction ,tx)
           (error e))))))
