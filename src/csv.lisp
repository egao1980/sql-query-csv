(in-package #:sql-query-csv)

;;; Records come from csv-protocol (RFC 4180: quoted fields may hold
;;; delimiters, quotes and CR/LF). Header row → keyword keys.

(defun %header-key (name)
  (intern (string-upcase (string-trim '(#\Space #\Tab #\Return) name)) :keyword))

(defun %maybe-number (s)
  (cond
    ((or (null s) (string= s "")) s)
    (t
     (let* ((trimmed (string-trim '(#\Space #\Tab #\Return) s))
            (int (ignore-errors (parse-integer trimmed :junk-allowed nil)))
            (num (unless int
                   (ignore-errors
                     (let (*read-eval*)
                       (let ((v (read-from-string trimmed)))
                         (and (numberp v) v)))))))
       (or int num trimmed)))))

(defun %blank-record-p (cells)
  (and (= 1 (length cells))
       (zerop (length (string-trim '(#\Space #\Tab) (first cells))))))

(defun read-csv-file (path &key (header t) (coerce-numbers t))
  "Return list of plist rows. PATH is a pathname designator. Records follow
RFC 4180 (csv-protocol): a quoted field keeps its CR/LF; blank lines are skipped."
  (let ((raw (remove-if #'%blank-record-p
                        (map 'list (lambda (row) (coerce row 'list))
                             (csv-protocol:decode (uiop:ensure-pathname path)
                                                  :header nil
                                                  :quoting :minimal)))))
    (unless raw
      (return-from read-csv-file nil))
    (if header
        (let ((keys (mapcar #'%header-key (first raw))))
          (mapcar (lambda (cells)
                    (loop for k in keys
                          for v in cells
                          collect k
                          collect (if coerce-numbers (%maybe-number v) v)))
                  (rest raw)))
        (mapcar (lambda (cells)
                  (loop for i from 0
                        for v in cells
                        collect (intern (format nil "COL~d" i) :keyword)
                        collect (if coerce-numbers (%maybe-number v) v)))
                raw))))

(defun %kw (x)
  (ctypecase x
    (null nil)
    (keyword x)
    (symbol (intern (symbol-name x) :keyword))
    (string (%header-key x))))

(defun %qualified-key (table col)
  (intern (format nil "~a.~a"
                  (string-upcase (ident-string table))
                  (string-upcase (ident-string col)))
          :keyword))

(defun csv-col (row key &optional table)
  "Get column KEY from plist ROW. Optional TABLE → TABLE.KEY (also falls back to bare KEY)."
  (let ((k (%kw key)))
    (if table
        (or (getf row (%qualified-key table k))
            (getf row k))
        (or (getf row k)
            ;; unqualified: prefer bare, else unique qualified *.KEY
            (let ((suffix (concatenate 'string "." (symbol-name k)))
                  (found nil)
                  (ambiguous nil))
              (loop for (rk rv) on row by #'cddr
                    for name = (symbol-name rk)
                    when (and (> (length name) (length suffix))
                              (string= name suffix :start1 (- (length name) (length suffix))))
                      do (if found
                             (setf ambiguous t)
                             (setf found rv)))
              (unless ambiguous found))))))

(defun like-match (string pattern)
  "SQL LIKE with % and _ (no ESCAPE)."
  (let ((s (coerce (string string) 'list))
        (p (coerce (string pattern) 'list)))
    (labels ((match (s p)
               (cond
                 ((null p) (null s))
                 ((char= (car p) #\%)
                  (loop for rest on s
                        thereis (match rest (cdr p))
                        finally (return (match nil (cdr p)))))
                 ((null s) nil)
                 ((or (char= (car p) #\_) (char= (car p) (car s)))
                  (match (cdr s) (cdr p)))
                 (t nil))))
      (match s p))))
