;;;; persistence.lisp
;;;; Save/load graph to/from disk using CL's print/read

(in-package #:ariadne)

;;; File format. save-graph writes one form, (:name NAME :triples
;;; ENTRIES), and txlog-write one form per change, (OP . ENTRY) with OP
;;; :add or :remove. An ENTRY is (SUBJECT PREDICATE OBJECT) when the
;;; object prints readably (a string, number, symbol, list, ...). A
;;; triple whose object is an RDF literal is written
;;; (SUBJECT PREDICATE VALUE :datatype DATATYPE [:language LANGUAGE]
;;; [:lexical LEXICAL]), the slots of the rdf-literal, and read back
;;; with INTERN-LITERAL, so the literal is EQ to the one the importers
;;; and SPARQL make. A NaN has no readable notation: its VALUE is written
;;; NIL followed by :nan :double-float or :nan :single-float, in a
;;; literal entry and for a bare NaN object. An entry of three elements
;;; is read as before, so files written by earlier versions load
;;; unchanged; those versions wrote a literal as #<rdf-literal ...>,
;;; which READ-PERSISTED-UNREADABLE reads.

(defun persisted-nan-p (x)
  (and (floatp x) #+sbcl (sb-ext:float-nan-p x) #-sbcl (/= x x)))

(defun make-persisted-nan (type)
  "A quiet NaN of TYPE, :single-float or :double-float."
  (let ((z (ecase type (:single-float 0f0) (:double-float 0d0))))
    #+sbcl (sb-int:with-float-traps-masked (:invalid :divide-by-zero) (/ z z))
    ;; ECL signals FLOATING-POINT-INVALID-OPERATION on 0/0 unless the
    ;; trap is off; SI:TRAP-FPE 'LAST returns the enabled traps
    #+ecl (let ((traps (si:trap-fpe 'last t)))
            (unwind-protect
                 (progn (si:trap-fpe 'floating-point-invalid-operation nil)
                        (/ z z))
              (si:trap-fpe traps t)))
    #-(or sbcl ecl) (/ z z)))

(defun persisted-object-fields (o)
  "The elements save-graph and txlog-write write after the subject and
predicate of a triple whose object is O (see the file format above)."
  (flet ((value-fields (v)
           (if (persisted-nan-p v)
               (list nil :nan (if (typep v 'single-float) :single-float :double-float))
               (list v))))
    (if (rdf-literal-p o)
        (let ((v (value-fields (rdf-literal-value o))))
          (append (list (first v) :datatype (rdf-literal-datatype o))
                  (when (rdf-literal-language o) (list :language (rdf-literal-language o)))
                  (when (rdf-literal-lexical o) (list :lexical (rdf-literal-lexical o)))
                  (rest v)))
        (value-fields o))))

(defun persisted-object (fields entry)
  "The object of the triple of ENTRY, a form read from a file written by
save-graph or txlog-write; FIELDS are its elements after the subject and
predicate (see PERSISTED-OBJECT-FIELDS)."
  (let ((value (first fields)) (plist (rest fields)))
    (cond ((null plist) value)
          ((or (not (listp (cdr (last plist))))
               (oddp (length plist))
               (loop for k in plist by #'cddr
                     thereis (not (member k '(:datatype :language :lexical :nan))))
               (not (member (getf plist :nan) '(nil :single-float :double-float))))
           (error "Malformed entry ~S in a saved graph or transaction log" entry))
          (t (let ((value (if (getf plist :nan) (make-persisted-nan (getf plist :nan)) value)))
               (if (get-properties plist '(:datatype))
                   (intern-literal value (getf plist :datatype)
                                   (getf plist :language) (getf plist :lexical))
                   value))))))

(defun save-graph (g path)
  "Save graph to disk."
  (with-open-file (s path :direction :output :if-exists :supersede)
    (let ((*print-readably* t) (*print-circle* nil))
      (print (list :name (graph-name g)
                   :triples (mapcar (lambda (tr)
                                      (list* (triple-subject tr)
                                             (triple-predicate tr)
                                             (persisted-object-fields (triple-object tr))))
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

;;; Before the file format above, save-graph and txlog-write wrote an RDF
;;; literal as its PRINT-OBJECT method prints it: #<rdf-literal
;;; VALUE^^DATATYPE>, #<rdf-literal VALUE (lexical "LEXICAL")^^DATATYPE>
;;; or #<rdf-literal "STRING"@LANGUAGE>, and txlog-write a NaN as SBCL
;;; prints it, #<DOUBLE-FLOAT quiet NaN>. READ signals an error on #<, so
;;; these files could not be loaded. The persistence readtable reads
;;; these notations and signals PERSISTED-UNREADABLE-ERROR for any other
;;; #<. A datatype IRI ends at the first >, which no IRI contains.

(define-condition persisted-unreadable-error (reader-error)
  ((text :initarg :text :reader persisted-unreadable-error-text))
  (:report (lambda (c s)
             (format s "~A in a saved graph or transaction log is not read: ~
                        only the literals and NaNs earlier versions wrote are read after #<"
                     (persisted-unreadable-error-text c)))))

(defun read-persisted-text (stream stop-chars)
  "The characters of STREAM before the next one of STOP-CHARS."
  (with-output-to-string (out)
    (loop until (member (peek-char nil stream t nil t) stop-chars)
          do (write-char (read-char stream t nil t) out))))

(defun read-persisted-nan (name stream)
  "Read the rest of #<NAME ...>, which must be a NaN as SBCL prints it."
  (let ((text (read-persisted-text stream '(#\>))))
    (read-char stream t nil t)
    (let ((type (cond ((string-equal name "DOUBLE-FLOAT") :double-float)
                      ((string-equal name "SINGLE-FLOAT") :single-float))))
      (if (and type (search "NaN" text))
          (make-persisted-nan type)
          (error 'persisted-unreadable-error :stream stream
                                             :text (format nil "#<~A~A>" name text))))))

(defun read-persisted-literal (stream)
  "Read the rest of #<rdf-literal ...> after the space that follows
rdf-literal, and return the interned literal."
  (labels ((fail (what)
             (error 'persisted-unreadable-error :stream stream
                                                :text (format nil "#<rdf-literal ... ~A" what)))
           (expect (string)
             (loop for c across string
                   unless (char= c (read-char stream t nil t))
                     do (fail (format nil "(~S expected)" string))))
           (datatype ()
             (let ((dt (read-persisted-text stream '(#\>))))
               (read-char stream t nil t)
               (if (string= dt "NIL") nil dt))))
    (let ((value
            (if (char= (peek-char nil stream t nil t) #\")
                (read stream t nil t)
                (let ((text (read-persisted-text stream '(#\^ #\Space #\>))))
                  (cond ((and (> (length text) 2) (string= "#<" text :end2 2))
                         (read-persisted-nan (subseq text 2) stream))
                        ((zerop (length text)) (fail "(no value)"))
                        (t (let ((v (read-from-string text)))
                             (unless (or (realp v) (member v '(t nil)))
                               (fail text))
                             v)))))))
      (case (read-char stream t nil t)
        (#\@ (let ((language (read-persisted-text stream '(#\>))))
               (read-char stream t nil t)
               (intern-literal value +rdf-langstring+ language)))
        (#\Space (expect "(lexical ")
         (let ((lexical (read stream t nil t)))
           (unless (or (stringp lexical) *read-suppress*) (fail "(lexical form not a string)"))
           (expect ")^^")
           (intern-literal value (datatype) nil lexical)))
        (#\^ (expect "^")
         (intern-literal value (datatype)))
        (t (fail "(^^, @ or lexical expected)"))))))

(defun read-persisted-unreadable (stream subchar arg)
  "#< reader for persisted files: reads the literals and NaNs written by
earlier versions (see above) and signals PERSISTED-UNREADABLE-ERROR for
any other #<."
  (declare (ignore subchar arg))
  (let* ((name (read-persisted-text stream '(#\Space #\>)))
         (object (if (string-equal name "rdf-literal")
                     (if (char= (read-char stream t nil t) #\Space)
                         (read-persisted-literal stream)
                         (error 'persisted-unreadable-error :stream stream
                                                            :text "#<rdf-literal>"))
                     (read-persisted-nan name stream))))
    (if *read-suppress* nil object)))

(defparameter *persistence-readtable*
  (let ((rt (copy-readtable nil)))
    (set-dispatch-macro-character #\# #\. #'read-persisted-float-constant rt)
    (set-dispatch-macro-character #\# #\< #'read-persisted-unreadable rt)
    rt)
  "Standard readtable whose #. only reads float infinity constants and
whose #< reads the literals and NaNs earlier versions wrote.")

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
        (add-triple g (first tr) (second tr) (persisted-object (cddr tr) tr)))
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
