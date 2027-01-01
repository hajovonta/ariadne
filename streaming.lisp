;;;; streaming.lisp
;;;; Line-by-line streaming import for large files

(in-package #:ariadne)

(defun stream-import-ntriples (g path &key reuse-bnode-labels)
  "Import N-Triples from file, reading line by line. Blank node labels are
per file as IMPORT-NTRIPLES-STREAM describes, with one label mapping for
the whole file; REUSE-BNODE-LABELS true keeps them as written. Each
triple is added with ADD-TRIPLE. Returns the number of triples the file
writes, as IMPORT-NTRIPLES counts them."
  (with-graph-import-lock (g)
    (let ((term (make-written-bnode-mapper g reuse-bnode-labels))
          (count 0))
      (with-open-file (s path :direction :input)
        (loop for line = (read-line s nil nil)
              while line do
              (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
                (when (and (> (length trimmed) 0)
                           (char/= #\# (char trimmed 0)))
                  (multiple-value-bind (subj pred obj)
                      (parse-ntriple-line trimmed)
                    (when (and subj pred obj)
                      (add-triple g (funcall term subj) pred (funcall term obj))
                      (incf count)))))))
      count)))

(defun stream-import-nquads (g path &key reuse-bnode-labels)
  "Import N-Quads from file, reading line by line (IMPORT-NQUADS-STREAM):
a statement with a fourth element goes into that named graph. Blank node
labels, also those of graph names, are per file with one mapping for the
whole file. Returns the number of statements the file writes."
  (with-open-file (s path :direction :input)
    (import-nquads-stream g s :reuse-bnode-labels reuse-bnode-labels)))
