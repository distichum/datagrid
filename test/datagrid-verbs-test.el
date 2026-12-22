;;; datagrid-verbs-test.el --- ERT tests for datagrid-verbs.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Joshua Lambert

;;; Code:
(require 'ert)
(require 'ert-x)
(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(require 'datagrid-test-helpers)


;;;; datagrid-head

(ert-deftest datagrid-test-head-defaults-to-5x5 ()
  (let* ((dg (datagrid-make-empty 6 10 0))
         (h (datagrid-head dg)))
    (should (= (datagrid-test-ncols h) 5))
    (should (= (length (datagrid-column-data (datagrid-test-col h 0))) 5))))

(ert-deftest datagrid-test-head-limit-rows ()
  (let* ((h (datagrid-head (datagrid-test-simple) nil 2)))
    (should (equal (datagrid-column-data (datagrid-test-col h 0)) ["Alice" "Bob"]))))

(ert-deftest datagrid-test-head-limit-cols ()
  (let* ((h (datagrid-head (datagrid-test-simple) 2 nil)))
    (should (= (datagrid-test-ncols h) 2))
    (should (equal (datagrid-column-heading (datagrid-test-col h 1)) "score"))))

(ert-deftest datagrid-test-head-fewer-cols-than-default ()
  "Should not error when datagrid has fewer than 5 columns."
  (let* ((dg (datagrid-from-vectors ["a" 1 2]))
         (h (datagrid-head dg)))
    (should (= (datagrid-test-ncols h) 1))))

(ert-deftest datagrid-test-head-preserves-metadata ()
  (let* ((dg (datagrid-test-coded))
         (h (datagrid-head dg)))
    (should (equal (datagrid-column-heading (datagrid-test-col h 0)) "rating"))
    (should (equal (datagrid-column-lom (datagrid-test-col h 0)) "ordinal"))
    (should (equal (datagrid-column-code (datagrid-test-col h 0))
                   (datagrid-column-code (datagrid-test-col dg 0))))))


;;;; datagrid-add-column

(ert-deftest datagrid-test-add-column-appends ()
  (let* ((dg (datagrid-test-simple))
         (new-col (datagrid-column-make :heading "new" :data [1 2 3 4]))
         (result (datagrid-add-column dg new-col)))
    (should (= (datagrid-test-ncols result) 4))
    (should (equal (datagrid-column-heading (datagrid-test-col result 3)) "new"))
    (should (equal (datagrid-column-data (datagrid-test-col result 3)) [1 2 3 4]))))

(ert-deftest datagrid-test-add-column-truncates-long-data ()
  (let* ((dg (datagrid-test-simple))
         (new-col (datagrid-column-make :heading "new" :data [1 2 3 4 5 6]))
         (result (datagrid-add-column dg new-col)))
    (should (= (length (datagrid-column-data (datagrid-test-col result 3))) 4))))

(ert-deftest datagrid-test-add-column-extends-short-data ()
  (let* ((dg (datagrid-test-simple))
         (new-col (datagrid-column-make :heading "new" :data [1 2]))
         (result (datagrid-add-column dg new-col)))
    (should (= (length (datagrid-column-data (datagrid-test-col result 3))) 4))
    (should (null (aref (datagrid-column-data (datagrid-test-col result 3)) 3)))))

(ert-deftest datagrid-test-add-column-two-columns-order ()
  (let* ((dg (datagrid-from-vectors ["a" 1 2]))
         (col1 (datagrid-column-make :heading "b" :data [3 4]))
         (col2 (datagrid-column-make :heading "c" :data [5 6]))
         (result (datagrid-add-column dg col1 col2)))
    (should (equal (datagrid-column-heading (datagrid-test-col result 1)) "b"))
    (should (equal (datagrid-column-heading (datagrid-test-col result 2)) "c"))))


;;;; datagrid-add-row (via datagrid-add-data)

(ert-deftest datagrid-test-add-row-basic ()
  (let* ((dg (datagrid-from-vectors ["a" 1 2] ["b" 3 4]))
         (result (datagrid-add-data dg '((5 6) (7 8)) t)))
    (should (= (length (datagrid-column-data (datagrid-test-col result 0))) 4))
    (should (equal (datagrid-column-data (datagrid-test-col result 0)) [1 2 5 7]))
    (should (equal (datagrid-column-data (datagrid-test-col result 1)) [3 4 6 8]))))


;;;; datagrid-add-data

(ert-deftest datagrid-test-add-data-extra-columns-one-message ()
  (let ((dg (datagrid-from-vectors ["a" 1] ["b" 2])))
    ;; Three rows that are each too long still give one message.
    (cl-loop for (seqs horizontal) in '((((3 4 5) (6 7 8) (9 9 9)) nil)
                                        (((3 6 9) (4 7 9) (5 8 9)) t))
             do (ert-with-message-capture messages
                  (should (equal (datagrid-to-alist
                                  (datagrid-add-data dg seqs horizontal))
                                 '((1 3 4 5) (2 6 7 8))))
                  (should (equal messages
                                 (concat "datagrid-add-data: dropped data"
                                         " for 1 extra column\n")))))
    ;; Nothing is dropped, so nothing is said.
    (ert-with-message-capture messages
      (datagrid-add-data dg '((3) (4)))
      (datagrid-add-data dg '((3)))
      (should (equal messages "")))))


;;;; datagrid-bind-rows

(ert-deftest datagrid-test-bind-rows-basic ()
  (let* ((dg1 (datagrid-from-vectors ["a" 1 2] ["b" 3 4]))
         (dg2 (datagrid-from-vectors ["a" 5 6] ["b" 7 8]))
         (result (datagrid-bind-rows dg1 dg2)))
    (should (= (datagrid-test-ncols result) 2))
    (should (equal (datagrid-get-headings result) ["a" "b"]))
    (should (equal (datagrid-column-data (datagrid-test-col result 0)) [1 2 5 6]))
    (should (equal (datagrid-column-data (datagrid-test-col result 1)) [3 4 7 8]))))

(ert-deftest datagrid-test-bind-rows-aligns-by-heading ()
  (let* ((dg1 (datagrid-from-vectors ["a" 1 2] ["b" 3 4]))
         (dg2 (datagrid-from-vectors ["b" 7 8] ["a" 5 6]))
         (result (datagrid-bind-rows dg1 dg2)))
    (should (equal (datagrid-column-data (datagrid-test-col result 0)) [1 2 5 6]))
    (should (equal (datagrid-column-data (datagrid-test-col result 1)) [3 4 7 8]))))

(ert-deftest datagrid-test-bind-rows-fills-missing-columns ()
  (let* ((dg1 (datagrid-from-vectors ["a" 1 2] ["b" 3 4]))
         (dg2 (datagrid-from-vectors ["a" 5 6] ["c" 9 10]))
         (result (datagrid-bind-rows dg1 dg2)))
    (should (equal (datagrid-get-headings result) ["a" "b" "c"]))
    (should (equal (datagrid-column-data (datagrid-test-col result 0)) [1 2 5 6]))
    (should (equal (datagrid-column-data (datagrid-test-col result 1)) [3 4 nil nil]))
    (should (equal (datagrid-column-data (datagrid-test-col result 2)) [nil nil 9 10]))))

(ert-deftest datagrid-test-bind-rows-preserves-metadata-from-first ()
  (let* ((dg1 (datagrid-test-mk
               (datagrid-column-make :heading "rating"
                                     :data ["Agree"]
                                     :lom "ordinal"
                                     :code '(("Agree" . 4)))))
         (dg2 (datagrid-test-mk
               (datagrid-column-make :heading "rating"
                                     :data ["Disagree"]
                                     :lom "nominal"
                                     :code nil)))
         (result (datagrid-bind-rows dg1 dg2)))
    (should (equal (datagrid-column-lom (datagrid-test-col result 0)) "ordinal"))
    (should (equal (datagrid-column-code (datagrid-test-col result 0))
                   '(("Agree" . 4))))))

(ert-deftest datagrid-test-bind-rows-single-grid ()
  (let* ((dg (datagrid-from-vectors ["a" 1 2 3]))
         (result (datagrid-bind-rows dg)))
    (should (equal (datagrid-column-data (datagrid-test-col result 0)) [1 2 3]))))

(ert-deftest datagrid-test-bind-rows-skips-nil-args ()
  (let* ((dg1 (datagrid-from-vectors ["a" 1]))
         (dg2 (datagrid-from-vectors ["a" 2]))
         (result (datagrid-bind-rows nil dg1 nil dg2 nil)))
    (should (equal (datagrid-column-data (datagrid-test-col result 0)) [1 2]))))

(ert-deftest datagrid-test-bind-rows-errors-on-no-args ()
  (should-error (datagrid-bind-rows))
  (should-error (datagrid-bind-rows nil nil)))

(ert-deftest datagrid-test-bind-rows-errors-on-non-datagrid ()
  (let ((dg (datagrid-from-vectors ["a" 1])))
    (should-error (datagrid-bind-rows dg "not a datagrid"))))

(ert-deftest datagrid-test-bind-rows-errors-on-missing-heading ()
  (let ((dg (datagrid-from-vectors ["id" 1] ["" 2])))
    (should-error (datagrid-bind-rows dg dg)))
  (should-error (datagrid-bind-rows (datagrid-from-alist '((1 2) (3 4))))))

(ert-deftest datagrid-test-bind-rows-respects-row-order ()
  (let* ((dg1 (datagrid-from-vectors ["a" 10 20 30]))
         (sorted (datagrid-sort dg1 "a"))
         (reversed (datagrid-make
                    :columns (datagrid-columns sorted)
                    :row-order (vector 2 1 0)))
         (dg2 (datagrid-from-vectors ["a" 40 50]))
         (result (datagrid-bind-rows reversed dg2)))
    (should (equal (datagrid-column-data (datagrid-test-col result 0))
                   [30 20 10 40 50]))))

(ert-deftest datagrid-test-bind-rows-respects-col-order ()
  (let* ((dg1 (datagrid-from-vectors ["a" 1 2] ["b" 3 4]))
         (reordered (datagrid-select dg1 "b" "a"))
         (dg2 (datagrid-from-vectors ["a" 5] ["b" 6]))
         (result (datagrid-bind-rows reordered dg2)))
    (should (equal (datagrid-get-headings result) ["b" "a"]))
    (should (equal (datagrid-column-data (datagrid-test-col result 0)) [3 4 6]))
    (should (equal (datagrid-column-data (datagrid-test-col result 1)) [1 2 5]))))


;;;; datagrid-set-headings

(ert-deftest datagrid-test-set-headings-wrong-count-errors ()
  (let ((dg (datagrid-from-vectors ["a" 1] ["b" 2] ["c" 3])))
    (dolist (headings '(nil ("x") ("x" "y" "z" "w")))
      (should-error (datagrid-set-headings dg headings)))
    ;; The count is of logical columns, and nil clears one heading.
    (should (equal (datagrid-get-headings
                    (datagrid-set-headings (datagrid-select dg "c" "a")
                                           '("x" nil)))
                   ["x" nil]))))

(ert-deftest datagrid-test-set-headings-all ()
  (let* ((dg (datagrid-make-empty 3 2 nil '("a" "b" "c")))
         (result (datagrid-set-headings dg '("x" "y" "z"))))
    (should (equal (datagrid-column-heading (datagrid-test-col result 0)) "x"))
    (should (equal (datagrid-column-heading (datagrid-test-col result 1)) "y"))
    (should (equal (datagrid-column-heading (datagrid-test-col result 2)) "z"))))


;;;; datagrid-remove-column

(ert-deftest datagrid-test-remove-column-first ()
  (let* ((result (datagrid-remove-column (datagrid-test-simple) 0)))
    (should (= (datagrid-test-ncols result) 2))
    (should (equal (datagrid-column-heading (datagrid-test-col result 0)) "score"))))

(ert-deftest datagrid-test-remove-column-middle ()
  (let* ((result (datagrid-remove-column (datagrid-test-simple) 1)))
    (should (= (datagrid-test-ncols result) 2))
    (should (equal (datagrid-column-heading (datagrid-test-col result 0)) "name"))
    (should (equal (datagrid-column-heading (datagrid-test-col result 1)) "group"))))

(ert-deftest datagrid-test-remove-column-last ()
  (let* ((result (datagrid-remove-column (datagrid-test-simple) 2)))
    (should (= (datagrid-test-ncols result) 2))
    (should (equal (datagrid-column-heading (datagrid-test-col result 1)) "score"))))


;;;; datagrid-remove-row

(ert-deftest datagrid-test-remove-row-several ()
  (let ((result (datagrid-remove-row (datagrid-test-simple) 1 3)))
    (should (equal (datagrid-pull result "name") ["Alice" "Carol"]))
    (should (equal (datagrid-pull result "score") [10 30]))))

(ert-deftest datagrid-test-remove-row-order-and-duplicates ()
  (let ((result (datagrid-remove-row (datagrid-test-simple) 3 1 1)))
    (should (equal (datagrid-pull result "name") ["Alice" "Carol"]))))

(ert-deftest datagrid-test-remove-row-ignores-out-of-range ()
  (let ((result (datagrid-remove-row (datagrid-test-simple) -1 4 99 0)))
    (should (equal (datagrid-pull result "name") ["Bob" "Carol" "Dave"]))))

(ert-deftest datagrid-test-remove-row-none ()
  (let ((result (datagrid-remove-row (datagrid-test-simple))))
    (should (equal (datagrid-pull result "name")
                   ["Alice" "Bob" "Carol" "Dave"]))))

(ert-deftest datagrid-test-remove-row-logical-index ()
  ;; Indices are logical rows, so they follow an existing row-order.
  (let* ((reversed (datagrid-slice (datagrid-test-simple) 3 2 1 0))
         (result (datagrid-remove-row reversed 0)))
    (should (equal (datagrid-pull result "name") ["Carol" "Bob" "Alice"]))))


;;;; datagrid-sort

(ert-deftest datagrid-test-sort-numeric-reorders-all-columns ()
  (let* ((dg (datagrid-from-vectors ["n" 3 1 4 1 5] ["s" "c" "a" "d" "b" "e"]))
         (result (datagrid-sort dg 0)))
    (should (equal (datagrid-pull result 0) [1 1 3 4 5]))
    (should (equal (datagrid-pull result 1) ["a" "b" "c" "d" "e"]))))

(ert-deftest datagrid-test-sort-string-column ()
  (let* ((dg (datagrid-from-vectors
              ["s" "banana" "apple" "cherry"]
              ["n" 2 1 3]))
         (result (datagrid-sort dg 0)))
    (should (equal (datagrid-pull result 0)
                   ["apple" "banana" "cherry"]))
    (should (equal (datagrid-pull result 1) [1 2 3]))))

(ert-deftest datagrid-test-sort-does-not-mutate-original ()
  (let* ((dg (datagrid-from-vectors [nil 3 1 2]))
         (original-data (copy-sequence
                         (datagrid-column-data (datagrid-test-col dg 0)))))
    (datagrid-sort dg 0)
    (should (equal (datagrid-column-data (datagrid-test-col dg 0))
                   original-data))))

(ert-deftest datagrid-test-sort-spec-reverse ()
  (let* ((dg (datagrid-from-vectors ["n" 3 1 4 1 5] ["s" "c" "a" "d" "b" "e"]))
         (result (datagrid-sort dg '(:col 0 :reverse t))))
    (should (equal (datagrid-pull result 0) [5 4 3 1 1]))
    (should (equal (datagrid-pull result 1) ["e" "d" "c" "a" "b"]))))

(ert-deftest datagrid-test-sort-spec-key-transform ()
  (let* ((dg (datagrid-from-vectors ["s" "ccc" "a" "bb" "dddd"]))
         (result (datagrid-sort dg '(:col 0 :key length))))
    (should (equal (datagrid-pull result 0) ["a" "bb" "ccc" "dddd"]))))

(ert-deftest datagrid-test-sort-spec-custom-lessp ()
  (let* ((dg (datagrid-from-vectors ["n" 3 1 2]))
         (result (datagrid-sort dg `(:col 0 :lessp ,(lambda (a b) (> a b))))))
    (should (equal (datagrid-pull result 0) [3 2 1]))))

(ert-deftest datagrid-test-sort-multi-key-precedence ()
  (let* ((dg (datagrid-from-vectors
              ["dept" "b" "a" "b" "a"]
              ["name" "xx" "yyy" "z" "w"]))
         ;; dept ascending, then name length ascending within dept.
         (result (datagrid-sort dg "dept" '(:col "name" :key length))))
    (should (equal (datagrid-pull result 0) ["a" "a" "b" "b"]))
    (should (equal (datagrid-pull result 1) ["w" "yyy" "z" "xx"]))))

(ert-deftest datagrid-test-sort-multi-key-reverse-secondary ()
  (let* ((dg (datagrid-from-vectors
              ["status" "ok" "ok" "bad" "ok"]
              ["profit" 10 -30 5 20]))
         ;; status ascending, then absolute profit descending.
         (result (datagrid-sort dg "status"
                                '(:col "profit" :key abs :reverse t))))
    (should (equal (datagrid-pull result 0) ["bad" "ok" "ok" "ok"]))
    (should (equal (datagrid-pull result 1) [5 -30 20 10]))))

(ert-deftest datagrid-test-sort-multi-key-is-stable ()
  ;; Equal primary keys must preserve original row order (a stable
  ;; tie-break), so the trailing column stays in its input sequence.
  (let* ((dg (datagrid-from-vectors ["k" "a" "a" "a"] ["tag" 1 2 3]))
         (result (datagrid-sort dg "k")))
    (should (equal (datagrid-pull result 1) [1 2 3]))))

(ert-deftest datagrid-test-sort-no-keys-returns-input ()
  (let* ((dg (datagrid-from-vectors [nil 3 1 2])))
    (should (equal (datagrid-pull (datagrid-sort dg) 0) [3 1 2]))))

(ert-deftest datagrid-test-sort-bad-spec-signals ()
  (let ((dg (datagrid-from-vectors [nil 1 2])))
    (should-error (datagrid-sort dg '(:key length)))))


;;;; datagrid-create-mask

(ert-deftest datagrid-test-create-mask-numeric-predicate ()
  (let* ((dg (datagrid-test-simple))
         (mask (datagrid-create-mask dg (lambda (x) (> x 15)) 1)))
    (should (equal mask [nil t t t]))))

(ert-deftest datagrid-test-create-mask-string-predicate ()
  (let* ((dg (datagrid-test-simple))
         (mask (datagrid-create-mask dg (lambda (x) (string-equal x "x")) 2)))
    (should (equal mask [t nil t nil]))))


;;;; datagrid-filter-by-mask

(ert-deftest datagrid-test-filter-by-mask-basic ()
  (let* ((dg (datagrid-test-simple))
         (result (datagrid-filter-by-mask dg [t nil t nil])))
    (should (datagridp result))
    (should (equal (datagrid-pull result 0) ["Alice" "Carol"]))
    (should (equal (datagrid-pull result 1) [10 30]))))

(ert-deftest datagrid-test-filter-by-mask-all-false ()
  (let* ((result (datagrid-filter-by-mask (datagrid-test-simple) [nil nil nil nil])))
    (should (= (length (datagrid-pull result 0)) 0))))

(ert-deftest datagrid-test-filter-by-mask-all-true ()
  (let* ((dg (datagrid-test-simple))
         (result (datagrid-filter-by-mask dg [t t t t])))
    (should (equal (datagrid-pull result 0)
                   (datagrid-pull dg 0)))))

(ert-deftest datagrid-test-filter-by-mask-accepts-list-mask ()
  (let* ((result (datagrid-filter-by-mask (datagrid-test-simple) '(t nil t nil))))
    (should (= (length (datagrid-pull result 0)) 2))))

(ert-deftest datagrid-test-filter-by-mask-preserves-metadata ()
  (let* ((dg (datagrid-test-coded))
         (result (datagrid-filter-by-mask dg [t nil t nil])))
    (should (equal (datagrid-column-heading (datagrid-test-col result 0)) "rating"))
    (should (equal (datagrid-column-lom (datagrid-test-col result 0)) "ordinal"))))


;;;; datagrid-filter-vector-by-mask

(ert-deftest datagrid-test-filter-vector-by-mask-is-obsolete ()
  (should (get 'datagrid-filter-vector-by-mask 'byte-obsolete-info)))

(ert-deftest datagrid-test-filter-vector-by-mask-still-works ()
  ;; Obsolete functions keep working until they are removed.
  (let* ((col (datagrid-column-make :heading "n" :data [3 1 2]))
         (result (with-no-warnings
                   (datagrid-filter-vector-by-mask col [t nil t]))))
    (should (equal (datagrid-column-data result) [3 2]))
    (should (equal (datagrid-column-heading result) "n"))))


;;;; datagrid-filter

(ert-deftest datagrid-test-filter-one-column ()
  (let ((result (datagrid-filter (datagrid-test-simple)
                                 (lambda (s) (> s 15)) "score")))
    (should (equal (datagrid-pull result "name") ["Bob" "Carol" "Dave"]))
    (should (equal (datagrid-pull result "score") [20 30 40]))))

(ert-deftest datagrid-test-filter-several-columns-in-order ()
  ;; PRED gets one value per column, in the order of COLS.
  (let ((result (datagrid-filter (datagrid-test-simple)
                                 (lambda (g s) (and (equal g "y") (< s 30)))
                                 "group" "score")))
    (should (equal (datagrid-pull result "name") ["Bob"]))))

(ert-deftest datagrid-test-filter-integer-refs ()
  (let ((result (datagrid-filter (datagrid-test-simple)
                                 (lambda (g) (equal g "x")) 2)))
    (should (equal (datagrid-pull result 0) ["Alice" "Carol"]))))

(ert-deftest datagrid-test-filter-any-non-nil-keeps-row ()
  (let ((result (datagrid-filter (datagrid-test-simple)
                                 (lambda (n) (string-search "a" n))
                                 "name")))
    (should (equal (datagrid-pull result "name") ["Carol" "Dave"]))))

(ert-deftest datagrid-test-filter-no-rows-match ()
  (let ((result (datagrid-filter (datagrid-test-simple) #'ignore "score")))
    (should (datagridp result))
    (should (equal (datagrid-dimensions result) '(3 . 0)))))

(ert-deftest datagrid-test-filter-shares-columns ()
  (let* ((dg (datagrid-test-simple))
         (result (datagrid-filter dg (lambda (s) (> s 15)) "score")))
    (should (eq (datagrid-columns dg) (datagrid-columns result)))
    (should (equal (datagrid-pull dg "score") [10 20 30 40]))))

(ert-deftest datagrid-test-filter-follows-row-and-col-order ()
  ;; Values come from the logical view, and the result keeps it.
  (let* ((dg (thread-first (datagrid-test-simple)
                           (datagrid-sort '(:col "score" :reverse t))
                           (datagrid-select "score" "name")))
         (result (datagrid-filter dg (lambda (s) (< s 40)) "score")))
    (should (equal (datagrid-get-headings result) ["score" "name"]))
    (should (equal (datagrid-pull result "name") ["Carol" "Bob" "Alice"]))))

(ert-deftest datagrid-test-filter-preserves-metadata ()
  (let ((result (datagrid-filter (datagrid-test-coded)
                                 (lambda (r) (equal r "Agree")) "rating")))
    (should (equal (datagrid-pull result 0) ["Agree" "Agree"]))
    (should (equal (datagrid-column-lom (datagrid-test-col result 0))
                   "ordinal"))
    (should (datagrid-column-code (datagrid-test-col result 0)))))

(ert-deftest datagrid-test-filter-matches-filter-by-mask ()
  (let* ((dg (datagrid-test-simple))
         (pred (lambda (s) (/= s 20))))
    (should (equal (datagrid-to-alist (datagrid-filter dg pred "score") t)
                   (datagrid-to-alist
                    (datagrid-filter-by-mask
                     dg (datagrid-create-mask dg pred "score"))
                    t)))))

(ert-deftest datagrid-test-filter-requires-columns ()
  (should-error (datagrid-filter (datagrid-test-simple) #'identity)))

(ert-deftest datagrid-test-filter-bad-heading-errors ()
  (should-error (datagrid-filter (datagrid-test-simple) #'identity "nope")))

(ert-deftest datagrid-test-filter-chains-with-thread-first ()
  (let ((result (thread-first (datagrid-test-simple)
                              (datagrid-filter (lambda (g) (equal g "y"))
                                               "group")
                              (datagrid-filter (lambda (s) (> s 20))
                                               "score"))))
    (should (equal (datagrid-pull result "name") ["Dave"]))))


;;;; datagrid-where

(defun datagrid-test-where-grid ()
  "Return a datagrid whose cells include lists, symbols, and nil."
  (datagrid-test-mk
   (datagrid-column-make :heading "id" :data [1 2 3 4 5])
   (datagrid-column-make :heading "k" :data ["a" "b" nil "" "c"])
   (datagrid-column-make :heading "sym" :data [car list foo nil car])
   (datagrid-column-make :heading "lst" :data [(1 2) (3) nil (1 2) 4])
   (datagrid-column-make :heading "n" :data [2023 2023.0 "2023" nil 5])))

(ert-deftest datagrid-test-where-single-value ()
  (let ((result (datagrid-where (datagrid-test-simple) "group" "x")))
    (should (equal (datagrid-pull result "name") ["Alice" "Carol"]))))

(ert-deftest datagrid-test-where-integer-refs ()
  (let ((result (datagrid-where (datagrid-test-simple) 2 "y")))
    (should (equal (datagrid-pull result 0) ["Bob" "Dave"]))))

(ert-deftest datagrid-test-where-value-list ()
  (let ((result (datagrid-where (datagrid-test-simple)
                                "name" '("Bob" "Dave" "Zed"))))
    (should (equal (datagrid-pull result "score") [20 40]))))

(ert-deftest datagrid-test-where-nil-in-list-matches-nil-cells ()
  (let ((result (datagrid-where (datagrid-test-where-grid) "k" '(nil))))
    (should (equal (datagrid-pull result "id") [3]))))

(ert-deftest datagrid-test-where-lambda-predicate ()
  (let ((result (datagrid-where (datagrid-test-simple)
                                "score" (lambda (s) (> s 25)))))
    (should (equal (datagrid-pull result "name") ["Carol" "Dave"]))))

(ert-deftest datagrid-test-where-named-predicate ()
  (let ((result (datagrid-where (datagrid-test-where-grid)
                                "lst" #'consp)))
    (should (equal (datagrid-pull result "id") [1 2 4]))))

(ert-deftest datagrid-test-where-specs-and-together ()
  (let ((result (datagrid-where (datagrid-test-simple)
                                "group" "y"
                                "score" (lambda (s) (< s 30)))))
    (should (equal (datagrid-pull result "name") ["Bob"]))))

(ert-deftest datagrid-test-where-same-column-twice ()
  (let ((result (datagrid-where (datagrid-test-simple)
                                "score" (lambda (s) (> s 10))
                                "score" (lambda (s) (< s 40)))))
    (should (equal (datagrid-pull result "name") ["Bob" "Carol"]))))

(ert-deftest datagrid-test-where-each-spec-keeps-its-test ()
  ;; A closure made inside the spec loop would see only the last test.
  (let ((result (datagrid-where (datagrid-test-simple)
                                "name" '("Alice" "Bob" "Carol")
                                "group" '("x"))))
    (should (equal (datagrid-pull result "name") ["Alice" "Carol"]))))

(ert-deftest datagrid-test-where-wrapped-list-value ()
  (let ((result (datagrid-where (datagrid-test-where-grid)
                                "lst" '((1 2)))))
    (should (equal (datagrid-pull result "id") [1 4]))))

(ert-deftest datagrid-test-where-wrapped-function-symbol ()
  ;; A bare 'car would be called as a predicate.
  (let ((result (datagrid-where (datagrid-test-where-grid)
                                "sym" '(car))))
    (should (equal (datagrid-pull result "id") [1 5]))))

(ert-deftest datagrid-test-where-equal-is-type-strict ()
  (let ((dg (datagrid-test-where-grid)))
    (should (equal (datagrid-pull (datagrid-where dg "n" 2023) "id") [1]))
    (should (equal (datagrid-pull (datagrid-where dg "n" 2023.0) "id")
                   [2]))
    (should (equal (datagrid-pull (datagrid-where dg "n" "2023") "id")
                   [3]))))

(ert-deftest datagrid-test-where-empty-string-is-a-value ()
  (let ((result (datagrid-where (datagrid-test-where-grid) "k" "")))
    (should (equal (datagrid-pull result "id") [4]))))

(ert-deftest datagrid-test-where-predicate-gets-nil-cells ()
  (let ((result (datagrid-where (datagrid-test-where-grid)
                                "k" #'null)))
    (should (equal (datagrid-pull result "id") [3]))))

(ert-deftest datagrid-test-where-nil-test-errors ()
  (should-error (datagrid-where (datagrid-test-simple) "group" nil)))

(ert-deftest datagrid-test-where-odd-specs-errors ()
  (should-error (datagrid-where (datagrid-test-simple) "group" "x" "score")))

(ert-deftest datagrid-test-where-bad-heading-errors ()
  ;; The heading is checked even when an earlier spec matches no rows.
  (should-error (datagrid-where (datagrid-test-simple)
                                "group" "none" "nope" 1)))

(ert-deftest datagrid-test-where-no-specs-returns-datagrid ()
  (let ((dg (datagrid-test-simple)))
    (should (eq (datagrid-where dg) dg))))

(ert-deftest datagrid-test-where-no-rows-match ()
  (let ((result (datagrid-where (datagrid-test-simple) "group" "z")))
    (should (datagridp result))
    (should (equal (datagrid-dimensions result) '(3 . 0)))))

(ert-deftest datagrid-test-where-follows-row-and-col-order ()
  (let* ((dg (thread-first (datagrid-test-simple)
                           (datagrid-sort '(:col "score" :reverse t))
                           (datagrid-select "score" "name")))
         (result (datagrid-where dg "score" '(10 30 40))))
    (should (equal (datagrid-get-headings result) ["score" "name"]))
    (should (equal (datagrid-pull result "name") ["Dave" "Carol" "Alice"]))))

(ert-deftest datagrid-test-where-shares-columns ()
  (let* ((dg (datagrid-test-simple))
         (result (datagrid-where dg "group" "x")))
    (should (eq (datagrid-columns dg) (datagrid-columns result)))))

(ert-deftest datagrid-test-where-preserves-metadata ()
  (let ((result (datagrid-where (datagrid-test-coded) "rating" "Agree")))
    (should (equal (datagrid-pull result 0) ["Agree" "Agree"]))
    (should (equal (datagrid-column-lom (datagrid-test-col result 0))
                   "ordinal"))
    (should (datagrid-column-code (datagrid-test-col result 0)))))

(ert-deftest datagrid-test-where-matches-filter ()
  (let ((dg (datagrid-test-simple)))
    (should (equal (datagrid-to-alist
                    (datagrid-where dg
                                    "group" "y"
                                    "score" (lambda (s) (> s 20)))
                    t)
                   (datagrid-to-alist
                    (datagrid-filter dg
                                     (lambda (g s) (and (equal g "y")
                                                        (> s 20)))
                                     "group" "score")
                    t)))))


;;;; dplyr-aligned verbs

(ert-deftest datagrid-test-select-mixes-index-and-heading ()
  (let* ((dg (datagrid-test-simple))
         (out (datagrid-select dg "score" 0)))
    (should (equal (datagrid-get-headings out) ["score" "name"]))
    (should (equal (datagrid-pull out 0) [10 20 30 40]))
    (should (equal (datagrid-pull out 1) ["Alice" "Bob" "Carol" "Dave"]))))

(ert-deftest datagrid-test-rename-single-and-alist ()
  (let* ((dg (datagrid-test-simple))
         (single (datagrid-rename dg "name" "who"))
         (multi (datagrid-rename dg '(("name" . "who") (1 . "pts")))))
    (should (equal (datagrid-get-headings single) ["who" "score" "group"]))
    (should (equal (datagrid-get-headings multi) ["who" "pts" "group"]))
    (should (equal (datagrid-get-headings dg) ["name" "score" "group"]))))

(ert-deftest datagrid-test-slice-keeps-column-metadata ()
  (let* ((dg (datagrid-test-simple))
         (out (datagrid-slice dg 0 2)))
    (should (equal (datagrid-pull out 0) ["Alice" "Carol"]))
    (should (equal (datagrid-pull out 1) [10 30]))
    (should (equal (datagrid-column-lom (datagrid-test-col out 1)) "ratio"))))

(ert-deftest datagrid-test-mutate-appends-and-replaces ()
  (let* ((dg (datagrid-test-simple))
         (added (datagrid-mutate dg "double" (lambda (s) (* 2 s)) 1))
         (replaced (datagrid-mutate dg "score" (lambda (s) (1+ s)) 1)))
    (should (equal (datagrid-get-headings added)
                   ["name" "score" "group" "double"]))
    (should (equal (datagrid-pull added "double") [20 40 60 80]))
    (should (equal (datagrid-get-headings replaced) ["name" "score" "group"]))
    (should (equal (datagrid-pull replaced "score") [11 21 31 41]))))

(ert-deftest datagrid-test-mutate-replace-keeps-metadata ()
  (let* ((code '(("low" . 10) ("high" . 40)))
         (dg (datagrid-column-add-code (datagrid-test-simple) "score" code))
         (out (datagrid-mutate dg "score" #'number-to-string "score"))
         (col (datagrid-test-col out 1)))
    (should (equal (datagrid-pull out "score") ["10" "20" "30" "40"]))
    (should (equal (datagrid-column-lom col) "ratio"))
    (should (equal (datagrid-column-code col) code))
    ;; DATAGRID itself is unchanged.
    (should (equal (datagrid-pull dg "score") [10 20 30 40]))))

(ert-deftest datagrid-test-mutate-rejects-non-string-heading ()
  (let ((dg (datagrid-test-simple)))
    (should-error (datagrid-mutate dg nil #'identity 1))
    (should-error (datagrid-mutate dg 1 #'identity 1))))

(ert-deftest datagrid-test-mutate-multiple-source-cols ()
  (let* ((dg (datagrid-test-simple))
         (out (datagrid-mutate dg "label" (lambda (n s) (format "%s:%d" n s))
                               0 1)))
    (should (equal (datagrid-pull out "label")
                   ["Alice:10" "Bob:20" "Carol:30" "Dave:40"]))))

(ert-deftest datagrid-test-rows-patch-fills-only-empties ()
  (let* ((a (datagrid-from-vectors
             ["id" 1 2 3 4]
             ["name" "alice" nil "" "dave"]))
         (b (datagrid-from-vectors
             ["id" 1 2 3 5]
             ["name" "A." "bob" "carol" "ed"]))
         (out (datagrid-rows-patch a b :on "id"
                                   :cols '(("name" . "name")))))
    (should (equal (datagrid-pull out "name")
                   ["alice" "bob" "carol" "dave"]))
    (should (equal (datagrid-pull out "id") [1 2 3 4]))
    (should (equal (datagrid-pull a "name") ["alice" nil "" "dave"]))))

(ert-deftest datagrid-test-rows-patch-on-cons-and-int-cols ()
  (let* ((a (datagrid-from-vectors ["akey" 1 2 3] ["v" nil nil 9]))
         (b (datagrid-from-vectors ["bkey" 2 1 3] ["w" 20 10 30]))
         (out (datagrid-rows-patch a b :on '("akey" . "bkey")
                                   :cols '((1 . 1)))))
    (should (equal (datagrid-pull out 1) [10 20 9]))))

(ert-deftest datagrid-test-rows-patch-on-errors ()
  (let ((a (datagrid-test-simple))
        (cols '(("name" . "name"))))
    (should-error (datagrid-rows-patch a a :cols cols))
    (should-error (datagrid-rows-patch a a :on 5.0 :cols cols))
    (should-error (datagrid-rows-patch a a :on "nope" :cols cols))
    (should-error (datagrid-rows-patch a [1 2] :on "name" :cols cols)
                  :type 'wrong-type-argument)))

(ert-deftest datagrid-test-coalesce-merges-and-drops ()
  (let* ((dg (datagrid-from-vectors
              ["id" 1 2 3 4]
              ["email" "a" nil "c" ""]
              ["email_2" "A" "b" "" "d"]
              ["phone" nil "p2" nil nil]
              ["phone_2" "q1" nil "q3" nil]))
         (out (datagrid-coalesce dg
                                 '("email" "email_2")
                                 '("phone" "phone_2"))))
    (should (equal (datagrid-get-headings out) ["id" "email" "phone"]))
    (should (equal (datagrid-pull out "email") ["a" "b" "c" "d"]))
    (should (equal (datagrid-pull out "phone") ["q1" "p2" "q3" nil]))
    (should (equal (datagrid-get-headings dg)
                   ["id" "email" "email_2" "phone" "phone_2"]))))


;;;; datagrid-pivot-wider

(defun datagrid-test-long ()
  "Return a long datagrid of ids, years, metrics, values, and notes."
  (datagrid-test-mk
   (datagrid-column-make :heading "id" :data ["a" "a" "b" "b" "a"]
                         :lom "nominal")
   (datagrid-column-make :heading "year" :data [2024 2024 2024 2024 2025])
   (datagrid-column-make :heading "metric"
                         :data ["fte" "exp" "fte" "exp" "fte"])
   (datagrid-column-make :heading "value" :data [10 100 20 200 11]
                         :lom "ratio")
   (datagrid-column-make :heading "note" :data ["x" "x" "y" "y" "z"])))

(ert-deftest datagrid-test-pivot-wider-explicit-id-cols ()
  (let ((out (datagrid-pivot-wider (datagrid-test-long) "metric" "value"
                                   :id-cols '("id" "year"))))
    (should (equal (datagrid-get-headings out) ["id" "year" "fte" "exp"]))
    (should (equal (datagrid-pull out "id") ["a" "b" "a"]))
    (should (equal (datagrid-pull out "year") [2024 2024 2025]))
    (should (equal (datagrid-pull out "fte") [10 20 11]))
    (should (equal (datagrid-pull out "exp") [100 200 nil]))))

(ert-deftest datagrid-test-pivot-wider-default-id-cols ()
  (let ((out (datagrid-pivot-wider (datagrid-test-long) "metric" "value")))
    (should (equal (datagrid-get-headings out)
                   ["id" "year" "note" "fte" "exp"]))
    (should (equal (datagrid-pull out "note") ["x" "y" "z"]))))

(ert-deftest datagrid-test-pivot-wider-integer-refs ()
  (should (equal (datagrid-to-alist
                  (datagrid-pivot-wider (datagrid-test-long) 2 3
                                        :id-cols '(0 1)))
                 (datagrid-to-alist
                  (datagrid-pivot-wider (datagrid-test-long) "metric" "value"
                                        :id-cols '("id" "year"))))))

(ert-deftest datagrid-test-pivot-wider-values-fill ()
  (let ((out (datagrid-pivot-wider (datagrid-test-long) "metric" "value"
                                   :id-cols '("id" "year")
                                   :values-fill 0)))
    (should (equal (datagrid-pull out "exp") [100 200 0]))))

(ert-deftest datagrid-test-pivot-wider-values-fn ()
  (let ((out (datagrid-pivot-wider (datagrid-test-long) "metric" "value"
                                   :id-cols '("id")
                                   :values-fn (lambda (vs)
                                                (apply #'+ vs)))))
    (should (equal (datagrid-pull out "fte") [21 20]))
    (should (equal (datagrid-pull out "exp") [100 200]))))

(ert-deftest datagrid-test-pivot-wider-duplicates-list-and-warn ()
  (let* ((warned nil)
         (out (cl-letf (((symbol-function 'display-warning)
                         (lambda (&rest args) (setq warned args))))
                (datagrid-pivot-wider (datagrid-test-long) "metric" "value"
                                      :id-cols '("id")))))
    (should (equal (datagrid-pull out "fte") [(10 11) 20]))
    (should (equal (datagrid-pull out "exp") [100 200]))
    (should (string-match-p "1 cells" (cadr warned)))))

(ert-deftest datagrid-test-pivot-wider-formats-headings ()
  (let ((out (datagrid-pivot-wider (datagrid-test-long) "year" "value"
                                   :id-cols '("metric")
                                   :values-fn (lambda (vs)
                                                (apply #'+ vs)))))
    (should (equal (datagrid-get-headings out) ["metric" "2024" "2025"]))
    (should (equal (datagrid-pull out "2025") [11 nil]))))

(ert-deftest datagrid-test-pivot-wider-keeps-column-metadata ()
  (let* ((out (datagrid-pivot-wider (datagrid-test-long) "metric" "value"
                                    :id-cols '("id" "year")))
         (cols (datagrid-columns out)))
    (should (equal (datagrid-column-lom (aref cols 0)) "nominal"))
    (should (equal (datagrid-column-lom (aref cols 2)) "ratio"))))

(ert-deftest datagrid-test-pivot-wider-respects-row-order ()
  (let ((out (datagrid-pivot-wider
              (datagrid-sort (datagrid-test-long) '(:col "id" :reverse t))
              "metric" "value" :id-cols '("id" "year"))))
    (should (equal (datagrid-pull out "id") ["b" "a" "a"]))))

(ert-deftest datagrid-test-pivot-wider-does-not-mutate-source ()
  (let* ((dg (datagrid-test-long))
         (before (datagrid-to-alist dg t)))
    (datagrid-pivot-wider dg "metric" "value" :id-cols '("id" "year"))
    (should (equal (datagrid-to-alist dg t) before))))


;;;; datagrid-pivot-longer

(defun datagrid-test-wide ()
  "Return a wide datagrid of ids, years, and two ratio metrics."
  (datagrid-test-mk
   (datagrid-column-make :heading "id" :data ["a" "b" "a"] :lom "nominal")
   (datagrid-column-make :heading "year" :data [2024 2024 2025])
   (datagrid-column-make :heading "fte" :data [10 20 11] :lom "ratio")
   (datagrid-column-make :heading "exp" :data [100 200 nil] :lom "ratio")))

(ert-deftest datagrid-test-pivot-longer-basic ()
  (let ((out (datagrid-pivot-longer (datagrid-test-wide) '("fte" "exp"))))
    (should (equal (datagrid-get-headings out) ["id" "year" "name" "value"]))
    (should (equal (datagrid-pull out "id") ["a" "a" "b" "b" "a" "a"]))
    (should (equal (datagrid-pull out "year")
                   [2024 2024 2024 2024 2025 2025]))
    (should (equal (datagrid-pull out "name")
                   ["fte" "exp" "fte" "exp" "fte" "exp"]))
    (should (equal (datagrid-pull out "value") [10 100 20 200 11 nil]))))

(ert-deftest datagrid-test-pivot-longer-headings-and-drop-empty ()
  (let ((out (datagrid-pivot-longer (datagrid-test-wide) '("fte" "exp")
                                    :headings-to "metric"
                                    :values-to "amount"
                                    :values-drop-empty t)))
    (should (equal (datagrid-get-headings out)
                   ["id" "year" "metric" "amount"]))
    (should (equal (datagrid-pull out "metric")
                   ["fte" "exp" "fte" "exp" "fte"]))
    (should (equal (datagrid-pull out "amount") [10 100 20 200 11]))))

(ert-deftest datagrid-test-pivot-longer-integer-refs ()
  (should (equal (datagrid-to-alist
                  (datagrid-pivot-longer (datagrid-test-wide) '(2 3)))
                 (datagrid-to-alist
                  (datagrid-pivot-longer (datagrid-test-wide)
                                         '("fte" "exp"))))))

(ert-deftest datagrid-test-pivot-longer-cols-order ()
  (let ((out (datagrid-pivot-longer (datagrid-test-wide) '("exp" "fte"))))
    (should (equal (seq-take (datagrid-pull out "name") 2) ["exp" "fte"]))))

(ert-deftest datagrid-test-pivot-longer-keeps-column-metadata ()
  (let ((cols (datagrid-columns
               (datagrid-pivot-longer (datagrid-test-wide) '("fte" "exp")))))
    (should (equal (datagrid-column-lom (aref cols 0)) "nominal"))
    (should (equal (datagrid-column-lom (aref cols 2)) "nominal"))
    (should (equal (datagrid-column-lom (aref cols 3)) "ratio")))
  (let ((cols (datagrid-columns
               (datagrid-pivot-longer (datagrid-test-wide) '("year" "fte")))))
    (should (null (datagrid-column-lom (aref cols 3))))))

(ert-deftest datagrid-test-pivot-longer-respects-orders ()
  (let* ((dg (datagrid-select
              (datagrid-sort (datagrid-test-wide) '(:col "fte" :reverse t))
              "fte" "id"))
         (out (datagrid-pivot-longer dg '("fte"))))
    (should (equal (datagrid-get-headings out) ["id" "name" "value"]))
    (should (equal (datagrid-pull out "id") ["b" "a" "a"]))
    (should (equal (datagrid-pull out "value") [20 11 10]))))

(ert-deftest datagrid-test-pivot-longer-inverts-pivot-wider ()
  (let* ((long (datagrid-select (datagrid-test-long)
                                "id" "year" "metric" "value"))
         (round-trip (datagrid-pivot-longer
                      (datagrid-pivot-wider long "metric" "value")
                      '("fte" "exp")
                      :headings-to "metric" :values-drop-empty t)))
    (should (equal (datagrid-to-alist
                    (datagrid-sort round-trip "id" "year" "metric"))
                   (datagrid-to-alist
                    (datagrid-sort long "id" "year" "metric"))))))

(ert-deftest datagrid-test-pivot-longer-errors ()
  (let ((dg (datagrid-test-wide)))
    (should-error (datagrid-pivot-longer dg nil))
    (should-error (datagrid-pivot-longer dg '("nope")))
    (should-error (datagrid-pivot-longer dg '("fte") :headings-to "id"))
    (should-error (datagrid-pivot-longer dg '("fte") :values-to "year"))
    (should-error (datagrid-pivot-longer dg '("fte")
                                         :headings-to "x" :values-to "x"))
    (should-error (datagrid-pivot-longer dg '("fte") :values-to 'v))
    (should-error (datagrid-pivot-longer
                   (datagrid-from-vectors [nil 1 2] ["k" 3 4])
                   '(0)))))

(ert-deftest datagrid-test-pivot-longer-does-not-mutate-source ()
  (let* ((dg (datagrid-test-wide))
         (before (datagrid-to-alist dg t)))
    (datagrid-pivot-longer dg '("fte" "exp"))
    (should (equal (datagrid-to-alist dg t) before))))


;;;; Row and column order composition

(defun datagrid-perm-test-fixture ()
  "Three-column, four-row datagrid for composition tests."
  (datagrid-from-vectors ["name" "Alice" "Bob" "Carol" "Dave"]
                         ["score" 30 10 40 20]
                         ["group" "x" "y" "x" "y"]))


;;;;; Fresh-grid invariants

(ert-deftest datagrid-perm-test-fresh-orders-nil ()
  (let ((dg (datagrid-perm-test-fixture)))
    (should-not (datagrid-row-order dg))
    (should-not (datagrid-col-order dg))))

(ert-deftest datagrid-perm-test-fresh-pull-is-shared ()
  (let* ((dg (datagrid-perm-test-fixture))
         (raw (datagrid-column-data
               (aref (datagrid-columns dg) 1))))
    (should (eq raw (datagrid-pull dg 1)))))


;;;;; Sort

(ert-deftest datagrid-perm-test-sort-sets-row-order ()
  (let* ((dg (datagrid-perm-test-fixture))
         (sorted (datagrid-sort dg 1)))
    (should (datagrid-row-order sorted))
    (should-not (datagrid-col-order sorted))
    (should (equal (datagrid-pull sorted 1) [10 20 30 40]))
    (should (equal (datagrid-pull sorted 0) ["Bob" "Dave" "Alice" "Carol"]))))

(ert-deftest datagrid-perm-test-sort-shares-columns ()
  (let* ((dg (datagrid-perm-test-fixture))
         (sorted (datagrid-sort dg 1)))
    (should (eq (datagrid-columns dg) (datagrid-columns sorted)))))


;;;;; Filter

(ert-deftest datagrid-perm-test-filter-sets-row-order ()
  (let* ((dg (datagrid-perm-test-fixture))
         (mask [t nil t nil])
         (filtered (datagrid-filter-by-mask dg mask)))
    (should (datagrid-row-order filtered))
    (should (equal (datagrid-pull filtered 0) ["Alice" "Carol"]))
    (should (equal (datagrid-pull filtered 1) [30 40]))))

(ert-deftest datagrid-perm-test-filter-shares-columns ()
  (let* ((dg (datagrid-perm-test-fixture))
         (filtered (datagrid-filter-by-mask dg [t t nil nil])))
    (should (eq (datagrid-columns dg) (datagrid-columns filtered)))))


;;;;; Slice

(ert-deftest datagrid-perm-test-slice-sets-row-order ()
  (let* ((dg (datagrid-perm-test-fixture))
         (sliced (datagrid-slice dg 2 0)))
    (should (datagrid-row-order sliced))
    (should (equal (datagrid-pull sliced 0) ["Carol" "Alice"]))
    (should (equal (datagrid-pull sliced 1) [40 30]))))


;;;;; Select

(ert-deftest datagrid-perm-test-select-sets-col-order ()
  (let* ((dg (datagrid-perm-test-fixture))
         (selected (datagrid-select dg "score" "name")))
    (should (datagrid-col-order selected))
    (should-not (datagrid-row-order selected))
    (should (equal (datagrid-get-headings selected) ["score" "name"]))
    (should (equal (datagrid-pull selected 0) [30 10 40 20]))
    (should (equal (datagrid-pull selected 1) ["Alice" "Bob" "Carol" "Dave"]))))

(ert-deftest datagrid-perm-test-select-shares-columns ()
  (let* ((dg (datagrid-perm-test-fixture))
         (selected (datagrid-select dg 1 0)))
    (should (eq (datagrid-columns dg) (datagrid-columns selected)))))


;;;;; Compositions

(ert-deftest datagrid-perm-test-sort-then-filter ()
  ;; Sort ascending by score, then keep first two logical rows via mask.
  (let* ((dg (datagrid-perm-test-fixture))
         (sorted (datagrid-sort dg 1))
         (filtered (datagrid-filter-by-mask sorted [t t nil nil])))
    (should (equal (datagrid-pull filtered 1) [10 20]))
    (should (equal (datagrid-pull filtered 0) ["Bob" "Dave"]))
    (should (eq (datagrid-columns dg) (datagrid-columns filtered)))))

(ert-deftest datagrid-perm-test-filter-then-sort ()
  ;; Filter out rows with group "y", then sort by score.
  (let* ((dg (datagrid-perm-test-fixture))
         (filtered (datagrid-filter-by-mask dg [t nil t nil]))
         (sorted (datagrid-sort filtered 1)))
    (should (equal (datagrid-pull sorted 1) [30 40]))
    (should (equal (datagrid-pull sorted 0) ["Alice" "Carol"]))))

(ert-deftest datagrid-perm-test-slice-then-sort ()
  ;; Take rows 2, 0, 3 (logical [Carol/40, Alice/30, Dave/20]), then sort.
  (let* ((dg (datagrid-perm-test-fixture))
         (sliced (datagrid-slice dg 2 0 3))
         (sorted (datagrid-sort sliced 1)))
    (should (equal (datagrid-pull sorted 1) [20 30 40]))
    (should (equal (datagrid-pull sorted 0) ["Dave" "Alice" "Carol"]))))

(ert-deftest datagrid-perm-test-select-then-pull-by-name ()
  ;; After reordering columns, pulling by heading must find the right data.
  (let* ((dg (datagrid-perm-test-fixture))
         (selected (datagrid-select dg "group" "name")))
    (should (equal (datagrid-pull selected "name")
                   ["Alice" "Bob" "Carol" "Dave"]))
    (should (equal (datagrid-pull selected "group") ["x" "y" "x" "y"]))))

(ert-deftest datagrid-perm-test-select-then-sort ()
  ;; Select reorders columns, and sort still works on the logical index.
  (let* ((dg (datagrid-perm-test-fixture))
         (selected (datagrid-select dg "score" "name"))
         ;; Logical column 0 is now "score".
         (sorted (datagrid-sort selected 0)))
    (should (equal (datagrid-pull sorted 0) [10 20 30 40]))
    (should (equal (datagrid-pull sorted 1) ["Bob" "Dave" "Alice" "Carol"]))))

(ert-deftest datagrid-perm-test-select-twice-composes ()
  (let* ((dg (datagrid-perm-test-fixture))
         (a (datagrid-select dg "score" "name" "group"))
         (b (datagrid-select a "name")))
    (should (equal (datagrid-get-headings b) ["name"]))
    (should (equal (datagrid-pull b 0)
                   ["Alice" "Bob" "Carol" "Dave"]))))

(ert-deftest datagrid-perm-test-sort-twice-composes ()
  ;; Sort ascending twice should be idempotent on the logical ordering.
  (let* ((dg (datagrid-perm-test-fixture))
         (once (datagrid-sort dg 1))
         (twice (datagrid-sort once 1)))
    (should (equal (datagrid-pull once 1) (datagrid-pull twice 1)))
    (should (equal (datagrid-pull once 0) (datagrid-pull twice 0)))))


;;;;; Rename respects col-order

(ert-deftest datagrid-perm-test-rename-after-select ()
  (let* ((dg (datagrid-perm-test-fixture))
         (selected (datagrid-select dg "score" "name"))
         (renamed (datagrid-rename selected 0 "points")))
    (should (equal (datagrid-get-headings renamed) ["points" "name"]))
    ;; Original heading at physical column 1 (score) is what got renamed,
    ;; and the source datagrid's heading must be untouched.
    (should (equal (datagrid-column-heading
                    (aref (datagrid-columns dg) 1))
                   "score"))))


(provide 'datagrid-verbs-test)
;;; datagrid-verbs-test.el ends here
