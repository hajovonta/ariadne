;;;; persistence.lisp
;;;; Save/load graph to/from disk using CL's print/read

(in-package #:ariadne)

(defun save-graph (g path)
  "Save graph to disk."
  (with-open-file (s path :direction :output :if-exists :supersede)
    (let ((*print-readably* t) (*print-circle* nil))
      (print (list :name (graph-name g)
                   :triples (mapcar (lambda (tr)
                                      (list (triple-subject tr)
                                            (triple-predicate tr)
                                            (triple-object tr)))
                                    (get-triples g)))
             s))))

;;; Files written by save-graph and txlog-write are read back with READ.
;;; #. must not run code from them, but SBCL has no other readable
;;; notation for float infinities and prints a bare one as
;;; #.SB-EXT:DOUBLE-FLOAT-POSITIVE-INFINITY. The persistence readtable
;;; therefore accepts #. followed by one of these constant names and
;;; signals a reader error for anything else.

(defparameter *persisted-float-constants*
  '(#+sbcl sb-ext:single-float-positive-infinity
    #+sbcl sb-ext:single-float-negative-infinity
    #+sbcl sb-ext:double-float-positive-infinity
    #+sbcl sb-ext:double-float-negative-infinity)
  "Constants whose names may follow #. in a saved graph or transaction log.")

(define-condition persisted-read-eval-error (reader-error)
  ((form :initarg :form :reader persisted-read-eval-error-form))
  (:report (lambda (c s)
             (format s "#.~S in a saved graph or transaction log is not read: ~
                        only float infinity constants are accepted after #."
                     (persisted-read-eval-error-form c)))))

(defun read-persisted-float-constant (stream subchar arg)
  "#. reader for persisted files: returns the value of a float infinity
constant and signals PERSISTED-READ-EVAL-ERROR for any other form."
  (declare (ignore subchar arg))
  (let ((form (let ((*read-eval* nil)) (read stream t nil t))))
    (cond (*read-suppress* nil)
          ((and (symbolp form) (member form *persisted-float-constants*))
           (symbol-value form))
          (t (error 'persisted-read-eval-error :stream stream :form form)))))

(defparameter *persistence-readtable*
  (let ((rt (copy-readtable nil)))
    (set-dispatch-macro-character #\# #\. #'read-persisted-float-constant rt)
    rt)
  "Standard readtable whose #. only reads float infinity constants.")

(defun read-persisted-form (stream &optional (eof-error-p t) eof-value)
  "Read one form written by save-graph or txlog-write from STREAM without
running code from it."
  (let ((*readtable* *persistence-readtable*)
        (*read-eval* nil))
    (read stream eof-error-p eof-value)))

(defun load-graph (path)
  "Load graph from disk."
  (let ((data (with-open-file (s path :direction :input)
                (read-persisted-form s)))) ; #. in the file must not run code
    (let ((g (make-graph :name (getf data :name))))
      (dolist (tr (getf data :triples))
        (add-triple g (first tr) (second tr) (third tr)))
      g)))


;;; ==========================================================================
;;; Backup / Restore with versioning
;;; ==========================================================================

(defvar *backup-counter* 0)

(defun backup-graph (g directory)
  "Save a timestamped backup of G to DIRECTORY. Returns the backup path."
  (ensure-directories-exist (merge-pathnames "x" directory))
  (let* ((name (or (graph-name g) "graph"))
         (timestamp (multiple-value-bind (sec min hour day month year)
                        (get-decoded-time)
                      (format nil "~4,'0D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D-~3,'0D"
                              year month day hour min sec (incf *backup-counter*))))
         (filename (format nil "~A-~A.ariadne" name timestamp))
         (path (merge-pathnames filename directory)))
    (save-graph g path)
    path))

(defun list-backups (directory)
  "List all backup files in DIRECTORY, newest first."
  (let ((files (directory (merge-pathnames "*.ariadne" directory))))
    (sort files #'string> :key #'namestring)))

(defun restore-latest-backup (directory)
  "Load the most recent backup from DIRECTORY."
  (let ((backups (list-backups directory)))
    (if backups
        (load-graph (first backups))
        (error "No backups found in ~A" directory))))
