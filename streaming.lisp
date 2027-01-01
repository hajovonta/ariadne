;;;; streaming.lisp
;;;; Line-by-line streaming import for large files

(in-package #:ariadne)

(defun stream-import-ntriples (g path &key reuse-bnode-labels)
  "Import N-Triples from file, reading line by line. Blank node labels are
per file as IMPORT-NTRIPLES-STREAM describes, with one label mapping for
the whole file; REUSE-BNODE-LABELS true keeps them as written."
  (with-graph-import-lock (g)
    (let ((term (make-written-bnode-mapper g reuse-bnode-labels)))
      (with-open-file (s path :direction :input)
        (loop for line = (read-line s nil nil)
              while line do
              (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
                (when (and (> (length trimmed) 0)
                           (char/= #\# (char trimmed 0)))
                  (multiple-value-bind (subj pred obj)
                      (parse-ntriple-line trimmed)
                    (when (and subj pred obj)
                      (add-triple g (funcall term subj) pred (funcall term obj)))))))))))

(defun stream-import-nquads (g path &key reuse-bnode-labels)
  "Import N-Quads from file, reading line by line."
  ;; N-Quads are N-Triples with an optional 4th element
  (stream-import-ntriples g path :reuse-bnode-labels reuse-bnode-labels))
