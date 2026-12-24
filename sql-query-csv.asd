(defsystem "sql-query-csv"
  :version "0.1.2"
  :description "sql-query backend — compile SELECT AST to Lisp over CSV files"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "sql-query" "0.4.0") "csv-protocol" "uiop")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "csv")
               (:file "catalog")
               (:file "runtime")
               (:file "compile"))
  :in-order-to ((test-op (test-op "sql-query-csv/tests"))))

(defsystem "sql-query-csv/tests"
  :depends-on ("sql-query-csv" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "csv-test")
               (:file "join-group-test")
               (:file "public-api-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
