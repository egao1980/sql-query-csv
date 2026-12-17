(in-package #:sql-query-csv/tests)

;;;; Public interface only: src names no other system's internal symbol (pkg::name).

(defun %internal-references (text)
  "Each PKG::NAME in TEXT whose PKG is not sql-query-csv, as a string."
  (loop with own = "SQL-QUERY-CSV"
        for pos = (search "::" text) then (search "::" text :start2 (+ pos 2))
        while pos
        for start = (or (position-if-not (lambda (c)
                                           (or (alphanumericp c) (find c "-_.%*+/")))
                                         text :end pos :from-end t)
                        -1)
        for pkg = (string-upcase (subseq text (1+ start) pos))
        when (and (plusp (length pkg)) (string/= pkg own))
          collect (subseq text (1+ start)
                          (or (position-if-not (lambda (c)
                                                 (or (alphanumericp c) (find c "-_.%*+/:")))
                                               text :start pos)
                              (length text)))))

(deftest internal-reference-scan-works
  (ok (equal '("sql-query::where-expr")
             (%internal-references "(a (sql-query::where-expr x) 'sql-query-csv::ok)")))
  (ok (null (%internal-references "(sql-query:where-expr x) ; no internals"))))

(deftest src-uses-only-public-symbols
  (let ((src (merge-pathnames "src/" (asdf:system-source-directory "sql-query-csv"))))
    (dolist (file (directory (merge-pathnames "*.lisp" src)))
      (let ((refs (%internal-references (uiop:read-file-string file))))
        (ok (null refs)
            (format nil "~a: ~{~a~^, ~}" (file-namestring file) refs))))))
