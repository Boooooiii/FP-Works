<p align=center><b>МОНУ НТУУ КПІ ім. Ігоря Сікорського ФПСПМ СПіСКС</b></p>
<p align=center><b>Звіт з лабораторної роботи 5</b><br/>
"Робота з базою даних"<br/>
дисципліни "Вступ до функціонального програмування"</p>
 
<p align=right><b>Студент</b>: Ткаченко Володимир КВ-33</p>
<p align=right><b>Рік</b>: 2026</p>

## Загальне завдання
В роботі необхідно реалізувати утиліти для роботи з базою даних, заданою за варіантом
(п. 5.1.1). База даних складається з кількох таблиць. Таблиці представлені у вигляді CSV
файлів. При зчитуванні записів з таблиць, кожен запис має бути представлений певним
типом в залежності від варіанту: структурою, асоціативним списком або геш-таблицею.
1. Визначити структури та/або утиліти для створення записів з таблиць (в залежності
від типу записів, заданого варіантом).
2. Розробити утиліту(-и) для зчитування таблиць з файлів. Значення колонок мають
бути розібрані відповідно до типу даних у них. Наприклад, рядок — це просто
рядок; числові колонки необхідно розібрати як цілі числа або числа з рухомою
крапкою.
3. Розробити функцію select , яка отримує на вхід шлях до файлу з таблицею, а
також якийсь об'єкт, який дасть змогу зчитати записи конкретного типу або
структури. Це може бути ключ, список з якоюсь допоміжною інформацією, функція і
т. і. За потреби параметрів може бути кілька. select повертає лямбда-вираз,
який, в разі виклику, виконує "вибірку" записів з таблиці, шлях до якої було
передано у select . При цьому лямбда-вираз в якості ключових параметрів може
отримати на вхід значення полів записів таблиці, для того щоб обмежити вибірку
лише заданими значеннями (виконати фільтрування). Вибірка повертається у
вигляді списку записів.
4. Написати утиліту(-и) для запису вибірки (списку записів) у файл.
5. Написати функції для конвертування записів у інший тип (в залежності від
варіанту):
+ структури у геш-таблиці
+ геш-таблиці у асоціативні списки
+ асоціативні списки у геш-таблиці
6. Написати функцію(-ї) для "красивого" виводу записів таблиці (pretty-print).

## Варіант першої частини 16 (4)
| Варіант | База даних                       | Тип записів  |
|:--------|:--------------------------------:|:------------:|
| 4.      | Проєкти із застосуванням ШІ      | Структура    |

| Назва | Таблиці | Опис |
|:-----:|:-------:|:----:|
| Проєкти із застосуванням ШІ | 1. Проєкти<br>2. Моделі штучного інтелекту | База даних моделей штучного інтелекту та проєктів, в яких вони використовуються. |
## Лістинг реалізації завдання
``` lisp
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

```
## Тестові набори та утиліти 
``` lisp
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

``` 
## Тестування
Запуск тестів:
```
* (load "lab5.lisp")
T

* (load "lab5-tests.lisp")
T

* (test-lab5)
passed... parse-float
passed... parse-float without dot
passed... all projects
passed... all models
passed... project by id
passed... projects by model-id
passed... two filters
passed... models by type
passed... no matches
passed... write and read back
passed... hash-table count
passed... hash-table name
passed... hash-table accuracy
NIL
```
Перевірка виводу вмісту таблиць:
``` 
* (print-records (funcall (select "projects.csv" :project)) :project)
ID                  NAME                CLIENT              MODEL-ID            BUDGET              START-YEAR          
1                   Smart Diagnostics   MedCrop             1                   150000.0            2022                
2                   Chat Assistant      RetailOne           2                   80000.0             2023                
3                   Crop Monitor        AgroTech            3                   120000.0            2021                
4                   Fraud Detector      BankPlus            2                   200000.0            2023                
5                   Route Optimizer     LogiTrans           4                   95000.0             2024                
NIL
```
Перевірка запису в файл:
``` 
* (write-table "selected.csv" (funcall (select "projects.csv" :project) :start-year 2023) :project)
NIL
```
Вміст файлу `selected.csv`:
| id | name | client | model-id | budget | start-year |
|----|------|--------|----------|--------|------------|
| 1 | Chat Assistant | RetailOne | 2 | 80000 | 2023 |
| 2 | Fraud Detector | BankPlus | 2 | 200000 | 2023 |
