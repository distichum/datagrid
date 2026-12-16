;;; datagrid-test-helpers.el --- Shared fixtures for the datagrid tests -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Joshua Lambert

;;; Code:
(require 'datagrid)


;;;; Fixtures

(defun datagrid-test-mk (&rest cols)
  "Wrap COLS in a datagrid struct."
  (datagrid-make :columns (vconcat cols)))

(defun datagrid-test-simple ()
  "Return a 3-column, 4-row datagrid."
  (datagrid-test-mk
   (datagrid-column-make :heading "name"
                         :data ["Alice" "Bob" "Carol" "Dave"]
                         :lom "nominal")
   (datagrid-column-make :heading "score"
                         :data [10 20 30 40]
                         :lom "ratio")
   (datagrid-column-make :heading "group"
                         :data ["x" "y" "x" "y"]
                         :lom "nominal")))

(defun datagrid-test-coded ()
  "Return a single-column datagrid with a code alist."
  (datagrid-test-mk
   (datagrid-column-make
    :heading "rating"
    :data ["Agree" "Disagree" "Neutral" "Agree"]
    :lom "ordinal"
    :code '(("Strongly disagree" . 1)
            ("Disagree"          . 2)
            ("Neutral"           . 3)
            ("Agree"             . 4)
            ("Strongly agree"    . 5)))))

(defsubst datagrid-test-col (dg n)
  "Physical column N of datagrid DG."
  (aref (datagrid-columns dg) n))

(defsubst datagrid-test-ncols (dg)
  "Physical column count of datagrid DG."
  (length (datagrid-columns dg)))


(provide 'datagrid-test-helpers)
;;; datagrid-test-helpers.el ends here
