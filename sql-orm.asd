(defsystem "sql-orm"
  :version "0.5.1"
  :description "Lispy CLOS ORM for cl-stack — models, relations, calc fields, schema diff on sql-query"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "sql-protocol" "0.2.0") (:version "sql-query" "0.4.0"))
  :properties
  (:cl-repo
   (:ci (:with ("sql-backend-sqlite3" "sql-query-sqlite3" "sql-query-postgres"
                "sql-backend-duckdb" "sql-query-duckdb")
         :load-before-test ("sql-backend-sqlite3" "sql-query-sqlite3"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "meta")
               (:file "defmodel")
               (:file "persistence")
               (:file "relations")
               (:file "schema")
               (:file "algebra")
               (:file "reflect"))
  :in-order-to ((test-op (test-op "sql-orm/tests"))))

(defsystem "sql-orm/tests"
  :depends-on ("sql-orm"
               (:version "sql-backend-sqlite3" "0.2.0")
               "sql-query-sqlite3"
               "sql-query-postgres"
               "sql-backend-duckdb"
               "sql-query-duckdb"
               (:version "sql-query-mysql" "0.2.0")
               (:version "sql-backend-mysql" "0.2.0")
               "json-backend-jzon"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "orm-test")
               (:file "schema-test")
               (:file "s1-fixtures")
               (:file "algebra-test")
               (:file "reflect-test")
               (:file "rebuild-test")
               (:file "duckdb-test")
               (:file "mysql-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
