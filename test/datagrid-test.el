;;; datagrid-test.el --- ERT tests for datagrid.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Joshua Lambert

;;; Code:
(require 'ert)
(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(require 'datagrid-test-helpers)


;;;; datagrid-safe-transpose

(ert-deftest datagrid-test-safe-transpose ()
  ;; Each case is (ROWS EXPECTED). Short rows are padded with nil.
  (dolist (case '((((1 2) (3 4)) ((1 3) (2 4)))
                  (((1 2 3) (4 5)) ((1 4) (2 5) (3 nil)))
                  (([1 2] [3 4]) ((1 3) (2 4)))
                  (nil nil)
                  ([] nil)))
    (should (equal (datagrid-safe-transpose (car case)) (cadr case)))))


;;;; datagrid-unknown-type-to-number

(ert-deftest datagrid-test-unknown-type-to-number-strings ()
  (should (equal (datagrid-unknown-type-to-number ["1" "2" "3"])
                 [1 2 3])))

(ert-deftest datagrid-test-unknown-type-to-number-mixed ()
  (should (equal (datagrid-unknown-type-to-number [1 "2" nil])
                 [1 2 nil])))

(ert-deftest datagrid-test-unknown-type-to-number-empty-string ()
  (should (equal (datagrid-unknown-type-to-number [""])
                 [nil])))


;;;; datagrid-unknown-type-sort

(ert-deftest datagrid-test-unknown-type-sort-numbers ()
  (should (datagrid-unknown-type-sort 1 2))
  (should-not (datagrid-unknown-type-sort 2 1)))

(ert-deftest datagrid-test-unknown-type-sort-strings ()
  (should (datagrid-unknown-type-sort "apple" "banana"))
  (should-not (datagrid-unknown-type-sort "banana" "apple")))

(ert-deftest datagrid-test-sort-nil ()
  (cl-loop for (in up down) in '(([3 nil 1] [1 3 nil] [3 1 nil])
                                 ([nil "b" "a"] ["a" "b" nil] ["b" "a" nil])
                                 ;; Beside symbols, nil is a symbol.
                                 ([t nil t] [nil t t] [t t nil]))
           for dg = (datagrid-from-alist (list (append in nil)))
           do (should (equal (datagrid-pull (datagrid-sort dg 0) 0) up))
           do (should (equal (datagrid-pull
                              (datagrid-sort dg '(:col 0 :reverse t)) 0)
                             down)))
  ;; A predicate of your own decides where nil goes.
  (let ((dg (datagrid-from-alist '((3 nil 1))))
        (lessp (lambda (a b) (< (or a 0) (or b 0)))))
    (should (equal (datagrid-pull (datagrid-sort dg (list :col 0 :lessp lessp))
                                  0)
                   [nil 1 3])))
  (should (equal (datagrid-to-alist
                  (datagrid-count (datagrid-from-vectors ["a" 2 nil 1 nil])
                                  "a"))
                 '((1 2 nil) (1 1 2)))))


;;;; datagrid-column-p

(ert-deftest datagrid-test-column-p-valid-full ()
  (should (datagrid-column-p
           (datagrid-column-make :heading "h" :data [1 2] :lom "ratio"
                                 :code '(("a" . 1))))))

(ert-deftest datagrid-test-column-p-valid-minimal ()
  (should (datagrid-column-p (datagrid-column-make :data [1]))))

(ert-deftest datagrid-test-column-p-rejects-plain-vector ()
  (should-not (datagrid-column-p [1 2 3])))

(ert-deftest datagrid-test-column-p-rejects-non-struct ()
  (should-not (datagrid-column-p "not a column"))
  (should-not (datagrid-column-p nil)))


;;;; datagrid-column-set-length

(ert-deftest datagrid-test-column-set-length-truncate ()
  (let* ((col (datagrid-column-make :heading "x" :data [1 2 3 4 5]))
         (result (datagrid-column-set-length col 3)))
    (should (equal (datagrid-column-data result) [1 2 3]))))

(ert-deftest datagrid-test-column-set-length-extend ()
  (let* ((col (datagrid-column-make :heading "x" :data [1 2]))
         (result (datagrid-column-set-length col 4)))
    (should (equal (datagrid-column-data result) [1 2 nil nil]))))

(ert-deftest datagrid-test-column-set-length-same-returns-original ()
  (let* ((col (datagrid-column-make :heading "x" :data [1 2 3]))
         (result (datagrid-column-set-length col 3)))
    (should (eq result col))))

(ert-deftest datagrid-test-column-set-length-rejects-invalid ()
  ;; Regression: the `datagrid-column-p' check was a variable binding.
  (should-error (datagrid-column-set-length
                 (datagrid-column-make :heading 5 :data [1 2]) 3))
  (should-error (datagrid-column-set-length
                 (datagrid-column-make :data [1 2] :lom 'ratio) 3))
  (should-error (datagrid-column-set-length nil 3))
  (should-error (datagrid-column-set-length [1 2] 3)))

(ert-deftest datagrid-test-add-column-still-validates ()
  (should-error (datagrid-add-column (datagrid-test-simple)
                                     (datagrid-column-make :heading 5 :data [1]))))

(ert-deftest datagrid-test-column-set-length-preserves-metadata ()
  (let* ((col (datagrid-column-make :heading "h" :data [1 2 3]
                                    :lom "ratio" :code '(("a" . 1))))
         (result (datagrid-column-set-length col 2)))
    (should (equal (datagrid-column-heading result) "h"))
    (should (equal (datagrid-column-lom result) "ratio"))
    (should (equal (datagrid-column-code result) '(("a" . 1))))))

(ert-deftest datagrid-test-column-set-length-nil-data ()
  ;; Regression: a column with no data returned nil instead of a column.
  (let ((result (datagrid-column-set-length
                 (datagrid-column-make :heading "x") 3)))
    (should (datagrid-column-p result))
    (should (equal (datagrid-column-data result) [nil nil nil]))))

(ert-deftest datagrid-test-column-seq-subseq ()
  ;; Regression: omitting END signaled an error.
  (let ((col (datagrid-column-make :heading "h" :data [1 2 3 4])))
    (should (equal (datagrid-column-data (seq-subseq col 2)) [3 4]))
    (should (equal (datagrid-column-data (seq-subseq col 1 3)) [2 3]))
    (should (equal (datagrid-column-data (seq-subseq col -2)) [3 4]))
    (should (equal (datagrid-column-heading (seq-subseq col 1)) "h"))))


;;;; datagridp

(ert-deftest datagrid-test-datagridp ()
  (should (datagridp (datagrid-test-simple)))
  (dolist (x '([] [1 2 3] nil))
    (should-not (datagridp x))))


;;;; datagrid-from-alist

(ert-deftest datagrid-test-from-alist-with-headings ()
  (let* ((alist '(("x" . (1 2 3)) ("y" . (4 5 6))))
         (dg (datagrid-from-alist alist t)))
    (should (datagridp dg))
    (should (equal (datagrid-column-heading (datagrid-test-col dg 0)) "x"))
    (should (equal (datagrid-column-data (datagrid-test-col dg 0)) [1 2 3]))))

(ert-deftest datagrid-test-from-alist-no-headings ()
  (let* ((alist '((1 2 3) (4 5 6)))
         (dg (datagrid-from-alist alist nil)))
    (should (datagridp dg))
    (should (null (datagrid-column-heading (datagrid-test-col dg 0))))))

(ert-deftest datagrid-test-from-alist-extend-uneven ()
  (let* ((alist '(("a" . (1 2 3)) ("b" . (4 5))))
         (dg (datagrid-from-alist alist t t)))
    (should (= (length (datagrid-column-data (datagrid-test-col dg 1))) 3))
    (should (null (aref (datagrid-column-data (datagrid-test-col dg 1)) 2)))))

(ert-deftest datagrid-test-from-alist-unequal-lengths-error ()
  ;; Columns are never cut to the shortest. The error names the
  ;; lengths, by heading when there are headings.
  (let ((err (should-error (datagrid-from-alist '(("a" 1 2 3) ("b" 4 5)) t))))
    (should (string-match-p "((\"a\" . 3) (\"b\" . 2))"
                            (error-message-string err))))
  (should-error (datagrid-from-alist '((1 2 3) (4 5)))))

(ert-deftest datagrid-test-from-alist-extend-uneven-no-headings ()
  (should (equal (datagrid-to-alist (datagrid-from-alist '((1 2 3) (4)) nil t))
                 '((1 2 3) (4 nil nil)))))

(ert-deftest datagrid-test-from-alist-keeps-column-order ()
  (should (equal (datagrid-get-headings
                  (datagrid-from-alist '(("x" 1) ("y" 2) ("z" 3)) t))
                 ["x" "y" "z"])))

(ert-deftest datagrid-test-from-alist-empty ()
  (dolist (headings '(nil t))
    (dolist (extend '(nil t))
      (let ((dg (datagrid-from-alist nil headings extend)))
        (should (datagridp dg))
        (should (equal (datagrid-dimensions dg) '(0 . 0)))))))


;;;; datagrid-make-empty

(ert-deftest datagrid-test-make-empty-wrong-heading-count-errors ()
  (should-error (datagrid-make-empty 3 1 0 '("x")))
  (should-error (datagrid-make-empty 1 1 0 '("x" "y")))
  (should (equal (datagrid-get-headings (datagrid-make-empty 2 1)) [nil nil])))

(ert-deftest datagrid-test-make-dimensions ()
  (let ((dg (datagrid-make-empty 3 4)))
    (should (= (datagrid-test-ncols dg) 3))
    (should (= (length (datagrid-column-data (datagrid-test-col dg 0))) 4))))

(ert-deftest datagrid-test-make-init-value ()
  (let ((dg (datagrid-make-empty 2 3 0)))
    (should (equal (datagrid-column-data (datagrid-test-col dg 0)) [0 0 0]))
    (should (equal (datagrid-column-data (datagrid-test-col dg 1)) [0 0 0]))))

(ert-deftest datagrid-test-make-with-headings ()
  (let ((dg (datagrid-make-empty 2 3 nil '("col1" "col2"))))
    (should (equal (datagrid-column-heading (datagrid-test-col dg 0)) "col1"))
    (should (equal (datagrid-column-heading (datagrid-test-col dg 1)) "col2"))))

(ert-deftest datagrid-test-make-nil-headings-by-default ()
  (let ((dg (datagrid-make-empty 2 2)))
    (should (null (datagrid-column-heading (datagrid-test-col dg 0))))))


;;;; datagrid-from-vectors

(ert-deftest datagrid-test-from-vectors-single ()
  (let ((dg (datagrid-from-vectors ["heading" 1 2 3])))
    (should (datagridp dg))
    (should (equal (datagrid-column-heading (datagrid-test-col dg 0)) "heading"))
    (should (equal (datagrid-column-data (datagrid-test-col dg 0)) [1 2 3]))))

(ert-deftest datagrid-test-from-vectors-multiple ()
  (let ((dg (datagrid-from-vectors ["a" 1 2] ["b" 3 4])))
    (should (= (datagrid-test-ncols dg) 2))
    (should (equal (datagrid-column-heading (datagrid-test-col dg 0)) "a"))
    (should (equal (datagrid-column-heading (datagrid-test-col dg 1)) "b"))
    (should (equal (datagrid-column-data (datagrid-test-col dg 1)) [3 4]))))

(ert-deftest datagrid-test-from-vectors-errors-on-list ()
  (should-error (datagrid-from-vectors '("heading" 1 2 3))))

(ert-deftest datagrid-test-from-vectors-bad-arguments ()
  (should-error (datagrid-from-vectors))
  (should-error (datagrid-from-vectors []))
  (should-error (datagrid-from-vectors :extend-uneven t))
  (should-error (datagrid-from-vectors ["a" 1] :extend-uneven t)))

(ert-deftest datagrid-test-from-vectors-unequal-lengths-error ()
  (should-error (datagrid-from-vectors ["a" 1 2] ["b" 3]))
  (should-error (datagrid-from-vectors :extend-uneven nil ["a" 1 2] ["b" 3])))

(ert-deftest datagrid-test-from-vectors-extend-uneven ()
  (let ((dg (datagrid-from-vectors :extend-uneven t ["a" 1 2] ["b" 3] ["c"])))
    (should (equal (datagrid-to-alist dg t)
                   '(("a" 1 2) ("b" 3 nil) ("c" nil nil))))))

(ert-deftest datagrid-test-from-vectors-matches-from-alist ()
  (should (equal (datagrid-to-alist
                  (datagrid-from-vectors :extend-uneven t ["a" 1 2] ["b" 3])
                  t)
                 (datagrid-to-alist
                  (datagrid-from-alist '(("a" 1 2) ("b" 3)) t t)
                  t))))


;;;; datagrid-dimensions

(ert-deftest datagrid-test-dimensions-basic ()
  (should (equal (datagrid-dimensions (datagrid-test-simple)) '(3 . 4))))

(ert-deftest datagrid-test-dimensions-single-column ()
  (let ((dg (datagrid-from-vectors [nil 1 2 3 4 5])))
    (should (equal (datagrid-dimensions dg) '(1 . 5)))))


;;;; datagrid-get-elt

(ert-deftest datagrid-test-get-elt-various-positions ()
  (let ((dg (datagrid-test-simple)))
    (should (equal (datagrid-get-elt dg 0 0) "Alice"))
    (should (equal (datagrid-get-elt dg 1 2) 30))
    (should (equal (datagrid-get-elt dg 2 3) "y"))))


;;;; datagrid-set-elt

(ert-deftest datagrid-test-set-elt-functional ()
  (let* ((dg (datagrid-test-simple))
         (result (datagrid-set-elt dg 1 2 99)))
    (should (equal (datagrid-get-elt result 1 2) 99))
    ;; source datagrid is not modified
    (should (equal (datagrid-get-elt dg 1 2) 30))))

(ert-deftest datagrid-test-set-elt-by-heading ()
  (let* ((dg (datagrid-test-simple))
         (result (datagrid-set-elt dg "group" 0 "z")))
    (should (equal (datagrid-get-elt result 2 0) "z"))
    (should (equal (datagrid-get-elt dg 2 0) "x"))))

(ert-deftest datagrid-test-set-elt-copies-only-target-column ()
  (let* ((dg (datagrid-test-simple))
         (result (datagrid-set-elt dg 1 2 99)))
    ;; the target column's data vector is a fresh copy
    (should-not (eq (datagrid-column-data (datagrid-test-col result 1))
                    (datagrid-column-data (datagrid-test-col dg 1))))
    ;; every other column shares its data vector with the source
    (should (eq (datagrid-column-data (datagrid-test-col result 0))
                (datagrid-column-data (datagrid-test-col dg 0))))
    (should (eq (datagrid-column-data (datagrid-test-col result 2))
                (datagrid-column-data (datagrid-test-col dg 2))))))

(ert-deftest datagrid-test-set-elt-respects-row-order ()
  (let* ((dg (datagrid-from-vectors ["n" 3 1 2]))
         (sorted (datagrid-sort dg 0))          ; logical order [1 2 3]
         (result (datagrid-set-elt sorted 0 0 99)))
    (should (equal (datagrid-pull sorted 0) [1 2 3]))
    ;; writes the logical-row-0 slot, not physical index 0
    (should (equal (datagrid-get-elt result 0 0) 99))
    (should (equal (datagrid-pull result 0) [99 2 3]))
    ;; the sorted source view is untouched
    (should (equal (datagrid-pull sorted 0) [1 2 3]))))

(ert-deftest datagrid-test-set-elt-inplace-mutates-and-returns-same ()
  ;; Use a freshly allocated vector, not a literal: in-place mutation
  ;; would otherwise corrupt the shared constant across test runs.
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make :heading "n" :data (vector 10 20 30 40))))
         (ret (datagrid-set-elt dg 0 2 99 t)))
    ;; in-place returns the same object, mutated
    (should (eq ret dg))
    (should (equal (datagrid-get-elt dg 0 2) 99))))


;;;; datagrid-get-row-data

(ert-deftest datagrid-test-get-row-data-first-row ()
  (should (equal (datagrid-get-row-data (datagrid-test-simple) 0)
                 ["Alice" 10 "x"])))

(ert-deftest datagrid-test-get-row-data-last-row ()
  (should (equal (datagrid-get-row-data (datagrid-test-simple) 3)
                 ["Dave" 40 "y"])))


;;;; datagrid-get-headings

(ert-deftest datagrid-test-get-headings-basic ()
  (should (equal (datagrid-get-headings (datagrid-test-simple))
                 ["name" "score" "group"])))

(ert-deftest datagrid-test-get-headings-nil-headings ()
  (let ((dg (datagrid-from-vectors [nil 1 2] [nil 3 4])))
    (should (equal (datagrid-get-headings dg) [nil nil]))))


;;;; datagrid--resolve-col

(ert-deftest datagrid-test-column-index-out-of-range-errors ()
  ;; One column is hidden, so index 1 is out of range too.
  (let ((dg (datagrid-select (datagrid-from-vectors ["a" 1] ["b" 2]) "a")))
    (dolist (i '(-1 1 9))
      (dolist (fn (list #'datagrid-remove-column #'datagrid-select
                        #'datagrid-pull))
        (should (equal (error-message-string
                        (should-error (funcall fn dg i)))
                       (format "Column index out of range: %d" i)))))
    (should (equal (datagrid-pull dg 0) [1]))))


;;;; datagrid-col-index-by-heading

(ert-deftest datagrid-test-col-index-by-heading ()
  (let ((dg (datagrid-test-simple)))
    (should (= (datagrid-col-index-by-heading dg "name") 0))
    (should (= (datagrid-col-index-by-heading dg "score") 1))
    (should (null (datagrid-col-index-by-heading dg "missing")))))

(ert-deftest datagrid-test-col-index-by-heading-logical-order ()
  ;; The index is the logical position, not the stored one.
  (let ((dg (datagrid-select (datagrid-test-simple) "score" "name")))
    (should (= (datagrid-col-index-by-heading dg "name") 1))
    (should (= (datagrid-col-index-by-heading dg "score") 0))
    (should (null (datagrid-col-index-by-heading dg "group")))))

(ert-deftest datagrid-test-repeated-heading-errors ()
  (let ((dg (datagrid-from-vectors ["a" 1] ["b" 2])))
    (dolist (fn (list (lambda () (datagrid-from-vectors ["a" 1] ["a" 2]))
                      (lambda () (datagrid-rename dg "b" "a"))
                      (lambda () (datagrid-set-headings dg '("x" "x")))
                      (lambda () (datagrid-add-column
                                  dg (datagrid-column-make :heading "a"
                                                           :data [3])))
                      (lambda () (datagrid-select dg "a" "a"))
                      (lambda () (datagrid-count dg "a" :name "a"))
                      ;; 1 and "1" would both be headed "1".
                      (lambda () (datagrid-pivot-wider
                                  (datagrid-from-vectors
                                   ["id" 1 1] ["k" 1 "1"] ["v" 5 6])
                                  "k" "v"))))
      (should (string-match-p "More than one column has the heading"
                              (error-message-string
                               (should-error (funcall fn))))))))

(ert-deftest datagrid-test-repeated-heading-allowed ()
  ;; Missing headings may repeat.
  (should (equal (datagrid-get-headings
                  (datagrid-from-alist '((nil 1) (nil 2) ("" 3) ("" 4)) t))
                 [nil nil "" ""]))
  (let ((dg (datagrid-from-vectors ["a" 1] ["b" 2])))
    ;; Two headings can be swapped in one call.
    (should (equal (datagrid-get-headings
                    (datagrid-rename dg '((0 . "b") (1 . "a"))))
                   ["b" "a"]))
    ;; A heading is free again once its column is left out.
    (should (equal (datagrid-to-alist
                    (datagrid-rename (datagrid-select dg "b") "b" "a") t)
                   '(("a" 2))))))


;;;; datagrid-col-data-by-header

(ert-deftest datagrid-test-col-data-by-header-still-works ()
  ;; Obsolete functions keep working until they are removed.
  (should (equal (with-no-warnings
                   (datagrid-col-data-by-header (datagrid-test-simple)
                                                "score"))
                 [10 20 30 40])))


;;;; datagrid-column-decode

(ert-deftest datagrid-test-column-decode-with-code ()
  ;; "Agree"=4, "Disagree"=2, "Neutral"=3, "Agree"=4
  (should (equal (datagrid-column-decode (datagrid-test-coded) 0) [4 2 3 4])))

(ert-deftest datagrid-test-column-decode-missing-value-is-nil ()
  (let ((dg (datagrid-test-mk (datagrid-column-make
                          :heading "x"
                          :data ["Agree" "Unknown"]
                          :code '(("Agree" . 4))))))
    (should (equal (datagrid-column-decode dg 0) [4 nil]))))

(ert-deftest datagrid-test-column-decode-no-code-returns-data ()
  (let ((dg (datagrid-from-vectors [nil 1 2 3])))
    (should (equal (datagrid-column-decode dg 0) [1 2 3]))))

(ert-deftest datagrid-test-column-decode-numeric-keys ()
  ;; Regression: numeric data signaled an error from `string-equal'.
  (let ((dg (datagrid-test-mk (datagrid-column-make
                          :heading "x"
                          :data [1 2 3]
                          :code '((1 . "Disagree") (2 . "Agree"))))))
    (should (equal (datagrid-column-decode dg 0) ["Disagree" "Agree" nil]))))

(ert-deftest datagrid-test-column-decode-numbers-against-string-keys ()
  (let ((dg (datagrid-test-mk (datagrid-column-make
                          :heading "I like Emacs."
                          :data [5 5 5 5 5]
                          :code '(("Strongly disagree" . 1)
                                  ("Agree" . 4)
                                  ("Strongly agree" . 5))))))
    (should (equal (datagrid-column-decode dg 0 'unmapped)
                   [unmapped unmapped unmapped unmapped unmapped]))))

(ert-deftest datagrid-test-column-decode-symbol-matches-string-key ()
  (let ((dg (datagrid-test-mk (datagrid-column-make
                          :heading "x"
                          :data (vector 'Agree "Agree")
                          :code '(("Agree" . 4))))))
    (should (equal (datagrid-column-decode dg 0) [4 4]))))


;;;; datagrid-column-add-code

(ert-deftest datagrid-test-column-add-code-single-index ()
  (let* ((dg (datagrid-test-simple))
         (code '(("x" . 1) ("y" . 2)))
         (result (datagrid-column-add-code dg 2 code)))
    (should (equal (datagrid-column-code (datagrid-test-col result 2)) code))))

(ert-deftest datagrid-test-column-add-code-multiple-indices ()
  (let* ((dg (datagrid-test-simple))
         (code '(("x" . 1) ("y" . 2)))
         (result (datagrid-column-add-code dg '(0 2) code)))
    (should (equal (datagrid-column-code (datagrid-test-col result 0)) code))
    (should (equal (datagrid-column-code (datagrid-test-col result 2)) code))
    (should (null (datagrid-column-code (datagrid-test-col result 1))))))


;;;; datagrid--group-rows

(ert-deftest datagrid-test-group-rows-first-seen-order ()
  (let ((dg (datagrid-test-simple)))
    (should (equal (datagrid--group-rows dg '(2))
                   '((("x") 0 2) (("y") 1 3))))))

(ert-deftest datagrid-test-group-rows-two-keys ()
  (let ((dg (datagrid-from-vectors ["a" 1 1 2 1] ["b" "p" "q" "p" "p"])))
    (should (equal (datagrid--group-rows dg '(0 1))
                   '(((1 "p") 0 3) ((1 "q") 1) ((2 "p") 2))))))

(ert-deftest datagrid-test-group-rows-no-keys-is-one-group ()
  (let ((dg (datagrid-test-simple)))
    (should (equal (datagrid--group-rows dg nil)
                   '((nil 0 1 2 3))))))

(ert-deftest datagrid-test-group-rows-nil-and-equal-keys ()
  "Nil is its own group and keys are compared with `equal'."
  (let ((dg (datagrid-from-vectors ["k" nil "a" nil "a" 1 1.0])))
    (should (equal (datagrid--group-rows dg '(0))
                   '(((nil) 0 2) (("a") 1 3) ((1) 4) ((1.0) 5))))))

(ert-deftest datagrid-test-group-rows-uses-logical-rows ()
  "Row indices are logical, so they match a sorted view."
  (let* ((dg (datagrid-sort (datagrid-test-simple)
                            '(:col "score" :reverse t)))
         (groups (datagrid--group-rows dg '(2))))
    (should (equal groups '((("y") 0 2) (("x") 1 3))))
    (should (equal (datagrid-pull (datagrid--slice-rows
                                   dg (cdr (assoc '("y") groups)))
                                  "name")
                   ["Dave" "Bob"]))))

(ert-deftest datagrid-test-group-rows-empty-datagrid ()
  (let ((dg (datagrid-from-vectors ["g"])))
    (should-not (datagrid--group-rows dg '(0)))
    (should-not (datagrid--group-rows dg nil))))


;;;; datagrid-to-vec-of-vec

(ert-deftest datagrid-test-to-vec-of-vec-structure ()
  (let* ((dg (datagrid-test-simple))
         (vov (datagrid-to-vec-of-vec dg)))
    (should (vectorp vov))
    (should (= (length vov) 3))
    (should (equal (aref vov 0) ["Alice" "Bob" "Carol" "Dave"]))
    (should (equal (aref vov 1) [10 20 30 40]))))


;;;; datagrid-to-alist

(ert-deftest datagrid-test-to-alist-without-headings ()
  (let* ((dg (datagrid-from-vectors ["a" 1 2] ["b" 3 4]))
         (result (datagrid-to-alist dg)))
    (should (equal result '((1 2) (3 4))))))

(ert-deftest datagrid-test-to-alist-with-headings ()
  (let* ((dg (datagrid-from-vectors ["a" 1 2] ["b" 3 4]))
         (result (datagrid-to-alist dg t)))
    (should (equal result '(("a" 1 2) ("b" 3 4))))))


;;;; datagrid-pull

(ert-deftest datagrid-test-pull-by-index-and-heading ()
  (let ((dg (datagrid-test-simple)))
    (should (equal (datagrid-pull dg 1) [10 20 30 40]))
    (should (equal (datagrid-pull dg "score") [10 20 30 40]))
    (should-error (datagrid-pull dg "missing"))))

;;;; datagrid-column-coerce

(ert-deftest datagrid-test-column-coerce-converts-and-keeps-metadata ()
  (let* ((code '(("low" . 10)))
         (dg (datagrid-column-add-code (datagrid-test-simple) "score" code))
         (out (datagrid-column-coerce
               dg '(("score" . number-to-string) (0 . upcase))))
         (col (datagrid-test-col out 1)))
    (should (equal (datagrid-pull out "name")
                   ["ALICE" "BOB" "CAROL" "DAVE"]))
    (should (equal (datagrid-pull out "score") ["10" "20" "30" "40"]))
    (should (equal (datagrid-column-lom col) "ratio"))
    (should (equal (datagrid-column-code col) code))
    (should (equal (datagrid-pull dg "score") [10 20 30 40]))))

(ert-deftest datagrid-test-column-coerce-list-of-cols ()
  (let* ((dg (datagrid-from-alist '(("a" "1" "2") ("b" "3" "4") ("c" "x" "y"))
                                  t))
         (out (datagrid-column-coerce dg '((("a" "b") . string-to-number)))))
    (should (equal (datagrid-pull out "a") [1 2]))
    (should (equal (datagrid-pull out "b") [3 4]))
    (should (equal (datagrid-pull out "c") ["x" "y"]))))

(ert-deftest datagrid-test-column-coerce-without-headings ()
  (let* ((dg (datagrid-from-alist '(("1" "2") ("x" "y"))))
         (out (datagrid-column-coerce dg '((1 . upcase)))))
    (should (equal (datagrid-pull out 0) ["1" "2"]))
    (should (equal (datagrid-pull out 1) ["X" "Y"]))))

(ert-deftest datagrid-test-column-coerce-respects-row-order ()
  (let* ((dg (datagrid-sort (datagrid-test-simple) '(:col "score" :reverse t)))
         (out (datagrid-column-coerce dg '(("score" . 1+)))))
    (should (equal (datagrid-pull out "score") [41 31 21 11]))))

(ert-deftest datagrid-test-column-coerce-errors ()
  (let ((dg (datagrid-test-simple)))
    (should-error (datagrid-column-coerce dg '(("nope" . identity))))
    (should-error (datagrid-column-coerce dg '((9 . identity))))
    (should-error (datagrid-column-coerce dg '(("score" . not-a-fn))))
    (should-error (datagrid-column-coerce
                   dg '(("score" . identity) (1 . identity))))))

;;;; datagrid--resolve-on

(ert-deftest datagrid-test-resolve-on-shared-ref ()
  ;; One ref names the column in both grids, which may sit at
  ;; different indices.
  (let ((a (datagrid-test-simple))
        (b (datagrid-select (datagrid-test-simple) "score" "name")))
    (should (equal (datagrid--resolve-on "name" a b) '(0 . 1)))
    (should (equal (datagrid--resolve-on 1 a b) '(1 . 1)))))

(ert-deftest datagrid-test-resolve-on-cons ()
  (let ((a (datagrid-test-simple)))
    (should (equal (datagrid--resolve-on '("score" . 0) a a) '(1 . 0)))))

(ert-deftest datagrid-test-resolve-on-errors ()
  (let ((a (datagrid-test-simple)))
    (should-error (datagrid--resolve-on nil a a))
    (should-error (datagrid--resolve-on :id a a))
    (should-error (datagrid--resolve-on "nope" a a))
    (should-error (datagrid--resolve-on "name" a nil)
                  :type 'wrong-type-argument)
    (should-error (datagrid--resolve-on "name" 'x a)
                  :type 'wrong-type-argument)))


;;;; Logical print representation

(ert-deftest datagrid-test-print-summary-reports-logical-dims ()
  "`cl-print-object' reports logical, not physical, dimensions."
  (let* ((dg (datagrid-test-simple))
         (out (cl-prin1-to-string (datagrid-select dg "score"))))
    (should (string-prefix-p "#<datagrid 1 col x 4 rows" out))
    (should (string-match-p "cols: \\[\"score\"\\]" out))))

(ert-deftest datagrid-test-print-hides-unselected-columns ()
  "A projection prints only its selected column, not the shared spine."
  (let* ((dg (datagrid-test-simple))
         (out (cl-prin1-to-string (datagrid-select dg "score"))))
    ;; The physical struct still holds name/group. They must not appear.
    (should-not (string-match-p "Alice" out))
    (should-not (string-match-p "name" out))
    (should (string-match-p "score" out))))

(ert-deftest datagrid-test-print-truncates-head ()
  "Only `datagrid-print-head-rows' rows print, with a remainder count."
  (let* ((dg (datagrid-test-simple))
         (datagrid-print-head-rows 2)
         (out (cl-prin1-to-string dg)))
    (should (string-match-p "Alice" out))
    (should (string-match-p "Bob" out))
    (should-not (string-match-p "Carol" out))
    (should (string-match-p "(2 more)" out))))

(ert-deftest datagrid-test-print-empty-datagrid ()
  "An empty datagrid prints a bare summary with no head."
  (let ((out (cl-prin1-to-string (datagrid-make :columns (vector)))))
    (should (string= out "#<datagrid 0 cols x 0 rows>"))))

(ert-deftest datagrid-test-describe-returns-datagrid ()
  "`datagrid-describe' prints the logical view and returns its argument."
  (let* ((dg (datagrid-test-simple))
         (out (with-output-to-string (should (eq (datagrid-describe dg) dg)))))
    (should (string-prefix-p "#<datagrid 3 cols x 4 rows" out))))


(provide 'datagrid-test)
;;; datagrid-test.el ends here
