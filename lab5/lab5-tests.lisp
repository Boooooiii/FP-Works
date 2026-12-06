(defparameter *dir* (directory-namestring *load-truename*))

(defun file (name)
  (concatenate 'string *dir* name))

(defun check (name actual expected)
  (format t "~:[FAILED~;passed~]... ~a~%" (equalp actual expected) name))

(defun test-lab5 ()
  (let ((projects (select (file "projects.csv") :project))
        (models (select (file "models.csv") :ai-model)))
    (check "parse-float" (parse-float "120000.75") 120000.75)
    (check "parse-float without dot" (parse-float "7") 7.0)
    (check "all projects" (length (funcall projects)) 5)
    (check "all models" (length (funcall models)) 4)
    (check "project by id"
           (funcall projects :id 3)
           (list (make-project :id 3 :name "Crop Monitor" :client "AgroTech"
                               :model-id 3 :budget 120000.0 :start-year 2021)))
    (check "projects by model-id"
           (mapcar #'project-name (funcall projects :model-id 2))
           '("Chat Assistant" "Fraud Detector"))
    (check "two filters"
           (mapcar #'project-id (funcall projects :start-year 2023
                                                  :client "BankPlus"))
           '(4))
    (check "models by type"
           (mapcar #'ai-model-name (funcall models :model-type "CNN"))
           '("MedNet" "AgroVision"))
    (check "no matches" (funcall projects :client "Nobody") nil)
    (let ((selected (funcall projects :start-year 2023)))
      (write-table (file "selected.csv") selected :project)
      (check "write and read back"
             (funcall (select (file "selected.csv") :project))
             selected))
    (let ((ht (struct-hash-table (first (funcall models :id 2)) :ai-model)))
      (check "hash-table count" (hash-table-count ht) 6)
      (check "hash-table name" (gethash :name ht) "TextGen")
      (check "hash-table accuracy" (gethash :accuracy ht) 0.89))))
