(in-package #:sql-orm/tests)

;;; MySQL / MariaDB: reflection queries, catalog rows → snapshot (canned, no
;;; server), type folding, generated-key strategy (sql-orm#17).

(deftest mysql-reflection-queries
  (multiple-value-bind (sql params) (reflection-query :mysql :tables)
    (ok (contains "information_schema.TABLES" sql))
    (ok (contains "DATABASE()" sql))
    (ok (null params)))
  (multiple-value-bind (sql params) (reflection-query :mysql :columns :schema "app")
    (ok (contains "information_schema.COLUMNS" sql))
    (ok (contains "information_schema.STATISTICS" sql))
    (ok (contains "TABLE_SCHEMA = ?" sql))
    (ok (not (contains "$1" sql)))
    (dolist (alias '("table_name" "column_name" "data_type" "not_null" "column_default"
                     "extra" "is_primary_key" "is_unique"))
      (ok (contains (format nil "AS ~A" alias) sql) alias))
    (ok (equal params '("app"))))
  (ok (equal (multiple-value-list (reflection-query :mariadb :columns))
             (multiple-value-list (reflection-query :mysql :columns)))))

(defun mysql-rows (mariadb-p)
  "Catalog rows as sql-backend-mysql returns them (keys upcased, 1/0 booleans).
MariaDB quotes string defaults and keeps integer display widths."
  (values
   '((:table_name "items") (:table_name "sql_migrate_version"))
   `((:table_name "items" :column_name "id" :data_type ,(if mariadb-p "int(11)" "int")
      :not_null 1 :column_default :null :extra "auto_increment"
      :is_primary_key 1 :is_unique 0)
     (:table_name "items" :column_name "name" :data_type "varchar(64)" :not_null 1
      :column_default :null :extra "" :is_primary_key 0 :is_unique 1)
     (:table_name "items" :column_name "qty" :data_type ,(if mariadb-p "int(11)" "int")
      :not_null 0 :column_default ,(if mariadb-p "0" "0") :extra ""
      :is_primary_key 0 :is_unique 0)
     (:table_name "items" :column_name "label" :data_type "text" :not_null 0
      :column_default ,(if mariadb-p "'a b'" "a b") :extra ""
      :is_primary_key 0 :is_unique 0)
     (:table_name "items" :column_name "flag" :data_type "tinyint(1)" :not_null 0
      :column_default ,(if mariadb-p "NULL" :null) :extra ""
      :is_primary_key 0 :is_unique 0)
     (:table_name "sql_migrate_version" :column_name "version_num" :data_type "varchar(255)"
      :not_null 1 :column_default :null :extra "" :is_primary_key 1 :is_unique 0))))

(defun canned-mysql (key)
  (multiple-value-bind (table-rows column-rows) (mysql-rows (eq key :mariadb))
    (make-instance 'canned-connection
                   :responses (list (cons (reflection-query key :tables) table-rows)
                                    (cons (reflection-query key :columns) column-rows)))))

(deftest-parametrize mysql-reflect-canned
  ((key) (:mysql) (:mariadb))
  (let* ((c (canned-mysql key))
         (live (reflect-schema c :dialect key :exclude '("sql_migrate_version")))
         (expected (list (tbl :items
                              (col "id" :integer :primary-key t :autoincrement t)
                              (col "name" (list :varchar 64) :not-null t :unique t)
                              (col "qty" :integer :default 0)
                              (col "label" :text :default "a b")
                              (col "flag" :boolean)))))
    (ok (equal (mapcar #'car live) '("items")))
    (ok (schema-snapshot-equal live expected :dialect key) (prin1-to-string live))
    (ok (= 2 (length (canned-log c))) "one :tables and one :columns query")))

(deftest mysql-canonical-types
  (dolist (pair '(("int(11)" "INT") ("INTEGER" "INT") ("bigint(20) unsigned" "BIGINT UNSIGNED")
                  ("tinyint(1)" "BOOLEAN") ("INT AUTO_INCREMENT" "INT")
                  ("double precision" "DOUBLE") ("varchar(64)" "VARCHAR(64)")
                  ("decimal(10,2)" "DECIMAL(10,2)")))
    (ok (string= (canonical-type-sql :mysql (first pair)) (second pair))
        (format nil "~a → ~a" (first pair) (canonical-type-sql :mysql (first pair))))))

(deftest mysql-generated-key-strategy
  (ok (string= "SELECT LAST_INSERT_ID() AS id" (last-insert-id-sql :mysql)))
  (ok (string= "SELECT last_insert_rowid() AS id" (last-insert-id-sql :sqlite3))))

;;; Live (MYSQL_TEST_* env; skipped without a server unless MYSQL_TEST_REQUIRED)

(defun %my-env (name default)
  (let ((v (uiop:getenv name)))
    (if (and v (plusp (length v))) v default)))

(defun %mysql-connect ()
  (handler-case
      (sql-protocol:connect :driver :mysql
                            :host (%my-env "MYSQL_TEST_HOST" "127.0.0.1")
                            :port (parse-integer (%my-env "MYSQL_TEST_PORT" "3306"))
                            :username (%my-env "MYSQL_TEST_USER" "root")
                            :password (%my-env "MYSQL_TEST_PASSWORD" "")
                            :database-name (%my-env "MYSQL_TEST_DATABASE" "cltest")
                            :options '(:connect-timeout 3))
    (sql-protocol:sql-connection-error () nil)))

(deftest mysql-live-persist-and-reflect
  (let ((c (%mysql-connect)))
    (cond
      ((null c)
       (if (uiop:getenv "MYSQL_TEST_REQUIRED")
           (fail "no MySQL server")
           (skip "no MySQL server (MYSQL_TEST_HOST / MYSQL_TEST_PORT)")))
      (t
       (unwind-protect
            (let ((key (schema-dialect-key (sql-query:dialect-for-connection c))))
              ;; other tests clear the registry: define the model here
              (defmodel mysql-item ()
                (id :integer :primary-key t :autoincrement t)
                (name (:varchar 64) :not-null t)
                (qty :integer)
                (:table orm_mysql_items))
              (ok (member key '(:mysql :mariadb)) (prin1-to-string key))
              (sql-protocol:execute c "DROP TABLE IF EXISTS orm_mysql_items")
              (ensure-schema c 'mysql-item)
              (let ((a (make-instance 'mysql-item :name "ada" :qty 1))
                    (b (make-instance 'mysql-item :name "bob")))
                (persist a :connection c)
                (persist b :connection c)
                (ok (eql 1 (slot-value a 'id)) "generated key read back")
                (ok (eql 2 (slot-value b 'id)))
                (ok (equal "bob" (slot-value (find-instance 'mysql-item 2 :connection c) 'name))))
              (let ((live (reflect-schema c :exclude (lambda (n) (string/= n "orm_mysql_items")))))
                (ok (schema-snapshot-equal live (schema-snapshot '(mysql-item)) :dialect key)
                    (prin1-to-string live))))
         (ignore-errors (sql-protocol:execute c "DROP TABLE IF EXISTS orm_mysql_items"))
         (sql-protocol:disconnect c))))))
