(require :uiop)                         

(defparameter *separator* #\;)

(defstruct project id name client model-id budget start-year)

(defstruct ai-model id name developer model-type parameters accuracy)

(defun table-fields (table)
  (case table
    (:project '((:id integer project-id)
                (:name string project-name)
                (:client string project-client)
                (:model-id integer project-model-id)
                (:budget float project-budget)
                (:start-year integer project-start-year)))
    (:ai-model '((:id integer ai-model-id)
                 (:name string ai-model-name)
                 (:developer string ai-model-developer)
                 (:model-type string ai-model-model-type)
                 (:parameters float ai-model-parameters)
                 (:accuracy float ai-model-accuracy)))))

(defun table-constructor (table)
  (case table
    (:project #'make-project)
    (:ai-model #'make-ai-model)))

(defun parse-float (str)
  (let* ((parts (uiop:split-string str :separator '(#\.)))
         (int-part (parse-integer (first parts)))
         (frac-part (second parts)))
    (if frac-part
        (float (+ int-part (/ (parse-integer frac-part)
                              (expt 10 (length frac-part)))))
        (float int-part))))

(defun parse-value (str type)
  (case type
    (integer (parse-integer str))
    (float (parse-float str))
    (t str)))

(defun line-record (line table)
  (let ((cells (uiop:split-string line :separator (list *separator*))))
    (apply (table-constructor table)
           (mapcan (lambda (field cell)
                     (list (first field) (parse-value cell (second field))))
                   (table-fields table)
                   cells))))

(defun read-table (path table)
  (with-open-file (s path)
    (read-line s)                       
    (do ((line (read-line s nil 'eof) (read-line s nil 'eof))
         (records nil))
        ((eq line 'eof) (reverse records))
      (let ((clean (string-trim '(#\Return #\Space) line)))
        (unless (string= clean "")
          (push (line-record clean table) records))))))

(defun field-value (record field)
  (funcall (third field) record))

(defun matches-p (record table filters)
  (every (lambda (field)
           (let ((wanted (getf filters (first field) :any)))
             (or (eq wanted :any)
                 (equal wanted (field-value record field)))))
         (table-fields table)))

(defun select (path table)
  (lambda (&rest filters)
    (remove-if-not (lambda (record) (matches-p record table filters))
                   (read-table path table))))

(defun record-values (record table)
  (mapcar (lambda (field) (field-value record field))
          (table-fields table)))

(defun write-row (s cells)
  (format s "~a" (first cells))
  (dolist (cell (rest cells))
    (format s "~c~a" *separator* cell))
  (format s "~%"))

(defun write-table (path records table)
  (with-open-file (s path :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (write-row s (mapcar (lambda (field) (string-downcase (first field)))
                         (table-fields table)))
    (dolist (record records)
      (write-row s (record-values record table)))))

(defun struct-hash-table (record table)
  (let ((ht (make-hash-table)))
    (dolist (field (table-fields table) ht)
      (setf (gethash (first field) ht) (field-value record field)))))

(defun print-records (records table)
  (format t "~{~20a~}~%"
          (mapcar #'first (table-fields table)))
  (dolist (record records)
    (format t "~{~20a~}~%" (record-values record table))))
