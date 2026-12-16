;;; datagrid-stats-test.el --- ERT tests for datagrid-stats.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Joshua Lambert

;;; Code:
(require 'ert)
(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(require 'datagrid-test-helpers)
;; Load Calc so its display variables are special when the tests bind them.
(require 'calc)


;;;; datagrid-group-by

(ert-deftest datagrid-test-group-by-two-groups ()
  (let* ((dg (datagrid-test-simple))
         (result (datagrid-group-by dg 2)))
    (should (= (length result) 2))
    (let ((group-x (cl-find "x" result :key #'car :test #'equal))
          (group-y (cl-find "y" result :key #'car :test #'equal)))
      (should group-x)
      (should group-y)
      (should (equal (aref (cadr group-x) 0) ["Alice" "Carol"]))
      (should (equal (aref (cadr group-y) 0) ["Bob" "Dave"])))))

(ert-deftest datagrid-test-group-by-single-group ()
  (let* ((dg (datagrid-from-vectors ["g" "a" "a" "a"] ["v" 1 2 3]))
         (result (datagrid-group-by dg 0)))
    (should (= (length result) 1))
    (should (equal (car (aref result 0)) "a"))
    (should (equal (aref (cadr (aref result 0)) 1) [1 2 3]))))


;;;; datagrid-reduce-vec

(ert-deftest datagrid-test-reduce-vec-sum ()
  (should (= (datagrid-reduce-vec (datagrid-test-simple) #'+ 1) 100)))

(ert-deftest datagrid-test-reduce-vec-with-code ()
  ;; "Agree"=4 "Disagree"=2 "Neutral"=3 "Agree"=4 → sum=13
  (should (= (datagrid-reduce-vec (datagrid-test-coded) #'+ 0 :code t) 13)))

(ert-deftest datagrid-test-reduce-vec-with-convert ()
  (let ((dg (datagrid-from-vectors [nil "10" "20" "30"])))
    (should (= (datagrid-reduce-vec dg #'+ 0 :convert t) 60))))

(defun datagrid-test-nums (&rest nums)
  "Return a one-column datagrid headed \"v\" holding NUMS."
  (datagrid-test-mk (datagrid-column-make :heading "v" :data (vconcat nums))))

(ert-deftest datagrid-test-reduce-vec-max-all-negative ()
  ;; Regression: a 0 seed made this 0.
  (should (= (datagrid-reduce-vec (datagrid-test-nums -3 -7 -1) #'max 0) -1)))

(ert-deftest datagrid-test-reduce-vec-min-all-positive ()
  ;; Regression: a 0 seed made this 0.
  (should (= (datagrid-reduce-vec (datagrid-test-nums 5 3 9) #'min 0) 3)))

(ert-deftest datagrid-test-reduce-vec-product ()
  ;; Regression: a 0 seed made every product 0.
  (should (= (datagrid-reduce-vec (datagrid-test-nums 2 3 4) #'* 0) 24)))

(ert-deftest datagrid-test-reduce-vec-floats ()
  (should (= (datagrid-reduce-vec (datagrid-test-nums 0.5 0.25 -1.5) #'max 0) 0.5)))

(ert-deftest datagrid-test-reduce-vec-single-element ()
  (let ((calls 0))
    (should (= (datagrid-reduce-vec (datagrid-test-nums -4)
                                    (lambda (a b) (cl-incf calls) (+ a b))
                                    0)
               -4))
    (should (= calls 0))))

(ert-deftest datagrid-test-reduce-vec-left-fold-order ()
  ;; Left fold in row order: (- (- 10 3) 2) = 5.
  (should (= (datagrid-reduce-vec (datagrid-test-nums 10 3 2) #'- 0) 5))
  (should (equal (datagrid-reduce-vec (datagrid-test-nums 1 2 3)
                                      (lambda (acc x) (append acc (list x)))
                                      0 :initial-value nil)
                 '(1 2 3))))

(ert-deftest datagrid-test-reduce-vec-non-numeric ()
  (let ((dg (datagrid-from-vectors [nil "a" "b" "c"])))
    (should (equal (datagrid-reduce-vec dg #'concat 0) "abc"))))

(ert-deftest datagrid-test-reduce-vec-empty-column ()
  (let ((dg (datagrid-test-nums)))
    ;; Zero-argument identity when FUNCTION has one.
    (should (equal (datagrid-reduce-vec dg #'+ 0) 0))
    (should (equal (datagrid-reduce-vec dg #'* 0) 1))
    ;; nil when FUNCTION needs arguments.
    (should (null (datagrid-reduce-vec dg #'max 0)))
    (should (null (datagrid-reduce-vec dg (lambda (a b) (+ a b)) 0)))
    ;; INITIAL-VALUE wins on an empty column.
    (should (equal (datagrid-reduce-vec dg #'max 0 :initial-value 7) 7))))

(ert-deftest datagrid-test-reduce-vec-initial-value ()
  (let ((dg (datagrid-test-nums 1 2 3)))
    (should (= (datagrid-reduce-vec dg #'+ 0 :initial-value 100) 106))
    (should (= (datagrid-reduce-vec dg #'max 0 :initial-value 50) 50))
    (should (= (datagrid-reduce-vec dg #'* 0 :initial-value 0) 0))
    ;; An explicit nil seed is honored, not treated as absent.
    (should (equal (datagrid-reduce-vec dg (lambda (acc x) (cons x acc))
                                        0 :initial-value nil)
                   '(3 2 1)))))

(ert-deftest datagrid-test-reduce-vec-heading-string ()
  (should (= (datagrid-reduce-vec (datagrid-test-simple) #'max "score") 40))
  (should (= (datagrid-reduce-vec (datagrid-test-simple) #'min "score") 10)))

(ert-deftest datagrid-test-reduce-vec-code-product ()
  ;; "Agree"=4 "Disagree"=2 "Neutral"=3 "Agree"=4 -> 96, min 2.
  (should (= (datagrid-reduce-vec (datagrid-test-coded) #'* 0 :code t) 96))
  (should (= (datagrid-reduce-vec (datagrid-test-coded) #'min 0 :code t) 2)))

(ert-deftest datagrid-test-reduce-vec-convert-negative-strings ()
  (let ((dg (datagrid-from-vectors [nil "-5" "-2" "-9"])))
    (should (= (datagrid-reduce-vec dg #'max 0 :convert t) -2))
    (should (= (datagrid-reduce-vec dg #'* 0 :convert t) -90))))

(ert-deftest datagrid-test-reduce-vec-respects-row-order ()
  ;; Sorting, slicing, and filtering set a row-order. The reduction
  ;; must see the logical rows only, in logical order.
  (let* ((dg (datagrid-from-vectors ["k" 3 1 2 4] ["v" -30 -10 -20 -40]))
         (sorted (datagrid-sort dg "k"))
         (sliced (datagrid-slice dg 0 2))
         (filtered (datagrid-filter-by-mask dg [nil t t nil])))
    (should (equal (datagrid-reduce-vec sorted (lambda (acc x) (append acc (list x)))
                                        "v" :initial-value nil)
                   '(-10 -20 -30 -40)))
    (should (= (datagrid-reduce-vec sorted #'- "v") 80))
    (should (= (datagrid-reduce-vec sliced #'max "v") -20))
    (should (= (datagrid-reduce-vec sliced #'* "v") 600))
    (should (= (datagrid-reduce-vec filtered #'min "v") -20))
    (should (= (datagrid-reduce-vec filtered #'+ "v") -30))))

(ert-deftest datagrid-test-reduce-vec-respects-col-order ()
  (let* ((dg (datagrid-from-vectors ["a" 1 2] ["b" -5 -6]))
         (proj (datagrid-select dg "b" "a")))
    (should (= (datagrid-reduce-vec proj #'max 0) -5))
    (should (= (datagrid-reduce-vec proj #'* 1) 2))))

(ert-deftest datagrid-test-reduce-vec-empty-after-filter ()
  (let ((none (datagrid-filter-by-mask (datagrid-test-nums -1 -2) [nil nil])))
    (should (null (datagrid-reduce-vec none #'max 0)))
    (should (equal (datagrid-reduce-vec none #'+ 0) 0))))

(ert-deftest datagrid-test-reduce-vec-does-not-mutate ()
  (let* ((dg (datagrid-test-nums 3 1 2))
         (before (copy-sequence (datagrid-pull dg 0))))
    (datagrid-reduce-vec dg #'* 0)
    (datagrid-reduce-vec dg #'+ 0 :initial-value 10)
    (should (equal (datagrid-pull dg 0) before))))


;;;; datagrid-prep-for-calc

;; Obsolete since 1.1. These tests stay until the function is
;; removed, which is no earlier than 2027-05-19.

(ert-deftest datagrid-test-prep-for-calc ()
  (should (get 'datagrid-prep-for-calc 'byte-obsolete-info))
  (pcase-dolist (`(,input ,expected)
                 '((42 42) ("42" 42) (nil nil) ("" nil) (0.25 (float 25 -2))))
    (should (equal (datagrid-prep-for-calc input) expected))))


;;;; datagrid-calc-function-wrapper

(ert-deftest datagrid-test-calc-function-wrapper-basic ()
  (pcase-dolist (`(,fn ,values ,expected)
                 '(("vsum" (1 2 3 4 5) 15) ("vmean" (1 2 3 4 5) 3)
                   ("vmedian" (1 2 3 4 5) 3) ("vmedian" (1 2 3 4) 2.5)
                   ("vmax" (3 1 4 1 5 9) 9) ("vcount" (1 2 3) 3)))
    (should (= (datagrid-calc-function-wrapper fn values) expected))))

(ert-deftest datagrid-test-calc-function-wrapper-ignores-display-modes ()
  ;; Regression: results were printed with the user's display modes
  ;; and read back, so digit grouping turned 1234567 into 1.
  (let ((calc-group-digits t)
        (calc-float-format '(fix 2))
        (calc-point-char ",")
        (calc-number-radix 16))
    (should (equal (datagrid-calc-function-wrapper "vsum" '(1234567)) 1234567))
    (should (equal (datagrid-calc-function-wrapper "vmean" '(1 2 2))
                   1.66666666667))
    (should (equal (datagrid-calc-function-wrapper "vmean" '(1 2)) 1.5))))

(ert-deftest datagrid-test-calc-function-wrapper-number-types ()
  ;; Whole results are integers, others floats.
  (should (equal (datagrid-calc-function-wrapper "vsum" '(1 2 3)) 6))
  (should (equal (datagrid-calc-function-wrapper "vmax" '(-3 -1)) -1))
  (should (equal (datagrid-calc-function-wrapper "vmean" '(1 2)) 1.5))
  ;; Large integers stay exact.
  (should (equal (datagrid-calc-function-wrapper "vsum" '(1234567890123 1))
                 1234567890124))
  (should (equal (datagrid-calc-function-wrapper "vmax" '(1234567890123 1))
                 1234567890123))
  ;; Very small and negative floats survive the round trip.
  (should (equal (datagrid-calc-function-wrapper "vmean" '(1e-30 3e-30)) 2e-30))
  (should (equal (datagrid-calc-function-wrapper "vmean" '(-0.5 -0.25)) -0.375)))

(ert-deftest datagrid-test-calc-function-wrapper-input-forms ()
  ;; Plain Lisp floats work, as do Calc numbers from prep-for-calc.
  (should (equal (datagrid-calc-function-wrapper "vmean" '(1.5 2.5)) 2))
  (should (equal (datagrid-calc-function-wrapper
                  "vmean" (seq-keep #'datagrid-prep-for-calc '(1.5 "2.5" 3)))
                 2.33333333333))
  (should (equal (datagrid-calc-function-wrapper "vsum" '((frac 1 3) (frac 2 3)))
                 1)))

(ert-deftest datagrid-test-calc-function-wrapper-non-real-result-is-nil ()
  ;; Regression: these all printed as non-numbers and read back as 0.
  (should (null (datagrid-calc-function-wrapper "vsdev" '(5))))
  (should (null (datagrid-calc-function-wrapper "vmedian" '())))
  (should (null (datagrid-calc-function-wrapper "vmin" '())))
  (should (null (datagrid-calc-function-wrapper "vgmean" '(-2 8))))
  (should (null (datagrid-calc-function-wrapper "vflat" '(1 2 3)))))

(ert-deftest datagrid-test-calc-function-wrapper-rejects-bad-input ()
  (should-error (datagrid-calc-function-wrapper "vsum" '(1 "2")))
  (should-error (datagrid-calc-function-wrapper "vsum" '(1 nil)))
  (should-error (datagrid-calc-function-wrapper "vsum" '(1 1.0e+INF)))
  (should-error (datagrid-calc-function-wrapper "vsum" '(1 0.0e+NaN))))

(ert-deftest datagrid-test-calc-function-wrapper-uses-internal-prec ()
  (let ((calc-internal-prec 6))
    (should (equal (datagrid-calc-function-wrapper "vmean" '(1 2 2)) 1.66667))))

(ert-deftest datagrid-test-calc-function-wrapper-leaves-modes-alone ()
  (let ((calc-group-digits t) (calc-internal-prec 15))
    (datagrid-calc-function-wrapper "vmean" '(1 2 2))
    (should (eq calc-group-digits t))
    (should (= calc-internal-prec 15))))


;;;; datagrid-reduce-vec-calc

(ert-deftest datagrid-test-reduce-vec-calc-mean ()
  (should (= (datagrid-reduce-vec-calc (datagrid-test-simple) "vmean" 1) 25.0)))

(ert-deftest datagrid-test-reduce-vec-calc-with-code ()
  (should (= (datagrid-reduce-vec-calc (datagrid-test-coded) "vmean" 0 :code t) 3.25)))

(ert-deftest datagrid-test-reduce-vec-calc-nil-returns-nil-on-empty ()
  (let ((dg (datagrid-from-vectors [nil nil nil nil])))
    (should (null (datagrid-reduce-vec-calc dg "vmean" 0 :convert t)))))


;;;; datagrid-column-frequencies

(ert-deftest datagrid-test-column-frequencies-basic ()
  (let* ((dg (datagrid-from-vectors [nil "a" "b" "a" "c" "a"]))
         (freq (with-no-warnings (datagrid-column-frequencies dg 0))))
    (should (= (cdr (assoc "a" freq)) 3))
    (should (= (cdr (assoc "b" freq)) 1))
    (should (= (cdr (assoc "c" freq)) 1))))

(ert-deftest datagrid-test-column-frequencies-sorted-descending ()
  (let* ((dg (datagrid-from-vectors [nil "a" "b" "a" "b" "b"]))
         (freq (with-no-warnings (datagrid-column-frequencies dg 0))))
    (should (= (cdar freq) 3))
    (should (>= (cdr (nth 0 freq)) (cdr (nth 1 freq))))))

(ert-deftest datagrid-test-column-frequencies-with-code ()
  (let* ((freq (with-no-warnings
                 (datagrid-column-frequencies (datagrid-test-coded) 0 t))))
    (should (= (cdr (assoc 4 freq)) 2))
    (should (= (cdr (assoc 2 freq)) 1))
    (should (= (cdr (assoc 3 freq)) 1))))


;;;; datagrid-column-quartiles

(ert-deftest datagrid-test-column-quartiles-known-values ()
  (let* ((dg (datagrid-from-vectors [nil 15 1 9 3 13 5 11 7]))
         (q (datagrid-column-quartiles dg 0)))
    (should (= (cdr (assoc "1Q" q)) 3.5))
    (should (= (cdr (assoc "2Q" q)) 8))
    (should (= (cdr (assoc "3Q" q)) 12.5))
    (should (= (cdr (assoc "IQR" q)) 9))))

(ert-deftest datagrid-test-column-quartiles-odd-length-exact ()
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make
               :data (vconcat (number-sequence 15 1 -1)))))
         (q (datagrid-column-quartiles dg 0)))
    (should (equal (cdr (assoc "1Q" q)) 4))
    (should (equal (cdr (assoc "2Q" q)) 8))
    (should (equal (cdr (assoc "3Q" q)) 12))))

(ert-deftest datagrid-test-column-quartiles-interpolates ()
  (let* ((dg (datagrid-from-vectors [nil 4 1 3 2]))
         (q (datagrid-column-quartiles dg 0)))
    (should (= (cdr (assoc "1Q" q)) 1.25))
    (should (= (cdr (assoc "2Q" q)) 2.5))
    (should (= (cdr (assoc "3Q" q)) 3.75))))

(ert-deftest datagrid-test-column-quartiles-median-matches-calc ()
  (let ((dg (datagrid-from-vectors [nil 7 2 19 4 11 3 8 30 1 6])))
    (should (= (cdr (assoc "2Q" (datagrid-column-quartiles dg 0)))
               (datagrid-reduce-vec-calc dg "vmedian" 0)))))

(ert-deftest datagrid-test-column-quartiles-single-value ()
  (let* ((dg (datagrid-from-vectors [nil 42]))
         (q (datagrid-column-quartiles dg 0)))
    (should (equal (mapcar #'cdr q) '(42 42 42 0)))))

(ert-deftest datagrid-test-column-quartiles-all-nil-returns-nil ()
  (let* ((dg (datagrid-from-vectors [nil nil nil nil])))
    (should (null (datagrid-column-quartiles dg 0)))))

(ert-deftest datagrid-test-column-quartiles-ignores-nil-values ()
  (should (equal (datagrid-column-quartiles
                  (datagrid-from-vectors [nil 1 nil 3 5 nil 7 9 11 nil 13 15])
                  0)
                 (datagrid-column-quartiles
                  (datagrid-from-vectors [nil 1 3 5 7 9 11 13 15]) 0))))


;;;; datagrid-column-mode

(ert-deftest datagrid-test-column-mode-unimodal-string ()
  (should (equal (datagrid-column-mode
                  (datagrid-from-vectors [nil "a" "b" "a" "c" "a"]) 0)
                 '("a")))
  ;; The mode need not be the first value seen.
  (should (equal (datagrid-column-mode
                  (datagrid-from-vectors [nil "z" "z" "a" "a" "a"]) 0)
                 '("a"))))

(ert-deftest datagrid-test-column-mode-unimodal-numeric ()
  (let* ((dg (datagrid-from-vectors [nil 1 2 2 3 3 3])))
    (should (equal (datagrid-column-mode dg 0) '(3)))))

(ert-deftest datagrid-test-column-mode-empty-returns-nil ()
  (let* ((dg (datagrid-from-vectors [nil])))
    (should (null (datagrid-column-mode dg 0)))))


;;;; datagrid-column-unique

(ert-deftest datagrid-test-column-unique-removes-duplicates ()
  (let* ((dg (datagrid-from-vectors [nil "a" "b" "a" "c"]))
         (uniq (datagrid-column-unique dg 0)))
    (should (= (length uniq) 3))
    (should (seq-contains-p uniq "a" #'equal))
    (should (seq-contains-p uniq "b" #'equal))
    (should (seq-contains-p uniq "c" #'equal))))

(ert-deftest datagrid-test-column-unique-with-code ()
  (let* ((uniq (datagrid-column-unique (datagrid-test-coded) 0 t)))
    (should (= (length uniq) 3))))


;;;; datagrid-column-mad

(ert-deftest datagrid-test-column-mad-basic ()
  (let* ((dg (datagrid-from-vectors [nil 1 2 3 4 5])))
    (should (= (datagrid-column-mad dg 0) 1.0))))

(ert-deftest datagrid-test-column-mad-string-data ()
  (let* ((dg (datagrid-from-vectors [nil "1" "2" "3" "4" "5"])))
    (should (= (datagrid-column-mad dg 0) 1.0))))


;;;; Report functions

(defun datagrid-test-approx= (a b &optional tol)
  (< (abs (- a b)) (or tol 1e-6)))

(defun datagrid-test-ratio-dg ()
  (datagrid-test-mk (datagrid-column-make :heading "r"
                                     :data [1 2 3 4 5]
                                     :lom "ratio")))

(defun datagrid-test-interval-dg ()
  (datagrid-test-mk (datagrid-column-make :heading "i"
                                     :data [10 20 30 40]
                                     :lom "interval")))

(defun datagrid-test-ordinal-dg ()
  (datagrid-test-mk (datagrid-column-make :heading "o"
                                     :data [1 2 2 3 4 5]
                                     :lom "ordinal")))


;;;; datagrid-report-nominal

(ert-deftest datagrid-test-report-nominal-heading-first ()
  (let ((report (datagrid-report-nominal (datagrid-test-simple) 0)))
    (should (equal (car report) "name"))))

(ert-deftest datagrid-test-report-nominal-cardinality ()
  (let ((report (datagrid-report-nominal (datagrid-test-simple) 2)))
    (should (= (cdr (assoc "cardinality" report)) 2))))

(ert-deftest datagrid-test-report-nominal-mode ()
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make :heading "h"
                                    :data ["a" "b" "a" "c" "a"]
                                    :lom "nominal")))
         (report (datagrid-report-nominal dg 0)))
    (should (equal (cdr (assoc "mode" report)) '("a")))))

(ert-deftest datagrid-test-report-nominal-frequency-key-present ()
  (let ((report (datagrid-report-nominal (datagrid-test-simple) 2)))
    (should (assoc "frequency - five or fewer" report))))

(ert-deftest datagrid-test-report-nominal-cardinality-over-five ()
  ;; Regression: cardinality was the length of the top-5 list.
  (let* ((dg (datagrid-from-vectors ["c" "a" "b" "c" "d" "e" "f" "g" "a"]))
         (report (datagrid-report-nominal dg "c")))
    (should (= (cdr (assoc "cardinality" report)) 7))
    (should (= (length (cdr (assoc "frequency - five or fewer" report))) 5))))

(ert-deftest datagrid-test-report-nominal-cardinality-respects-row-order ()
  (let* ((dg (datagrid-from-vectors ["c" "a" "b" "c" "d" "e" "f" "g"]))
         (sliced (datagrid-slice dg 0 1 2 0)))
    (should (= (cdr (assoc "cardinality" (datagrid-report-nominal sliced 0))) 3))))


;;;; Calc-backed functions

(ert-deftest datagrid-test-reduce-vec-calc-floats-without-convert ()
  ;; Plain Lisp floats used to need :convert t.
  (let ((dg (datagrid-from-vectors ["v" 0.5 0.25 1.75])))
    (should (equal (datagrid-reduce-vec-calc dg "vsum" "v") 2.5))
    (should (equal (datagrid-reduce-vec-calc dg "vmax" "v") 1.75))))

(ert-deftest datagrid-test-reduce-vec-calc-sorted-grid ()
  (let* ((dg (datagrid-from-vectors ["k" 3 1 2 4] ["v" 30.5 10 20 40]))
         (view (datagrid-slice (datagrid-sort dg "k") 0 1 2)))
    (should (equal (datagrid-reduce-vec-calc view "vsum" "v") 60.5))
    (should (equal (datagrid-reduce-vec-calc view "vmax" "v") 30.5))))

(ert-deftest datagrid-test-report-interval-single-value ()
  ;; Regression: the standard deviation of one value used to signal.
  (let* ((dg (datagrid-from-vectors ["v" 5]))
         (report (datagrid-report-interval dg "v")))
    (should (equal (cdr (assoc "vmean" report)) 5))
    (should (assoc "vsdev" report))
    (should (null (cdr (assoc "vsdev" report))))))

(ert-deftest datagrid-test-reports-all-nil-column ()
  ;; Regression: reports on an all-nil column used to signal.
  (let ((dg (datagrid-from-vectors ["v" nil nil])))
    (dolist (fn '(datagrid-report-ordinal datagrid-report-interval
                                          datagrid-report-ratio))
      (let ((report (funcall fn dg "v")))
        (should (equal (cdr (assoc "vcount" report)) 0))
        (should (null (cdr (assoc "vmedian" report))))))))

(ert-deftest datagrid-test-report-ratio-gmean-of-negative-is-nil ()
  ;; Regression: a complex geometric mean used to come back as 0.
  (let* ((dg (datagrid-from-vectors ["v" 0.5 -0.5 2.0]))
         (report (datagrid-report-ratio dg "v")))
    (should (assoc "vgmean" report))
    (should (null (cdr (assoc "vgmean" report))))
    (should (equal (cdr (assoc "vmax" report)) 2))))

(ert-deftest datagrid-test-column-mad-mixed-floats ()
  ;; Median 4.75; deviations 5.25 2.25 2.25 5.75; their median 3.75.
  (let ((dg (datagrid-from-vectors [nil 10 2.5 7 -1])))
    (should (equal (datagrid-column-mad dg 0) 3.75))))

(ert-deftest datagrid-test-column-mad-skips-empty-strings ()
  ;; Regression: "" was dropped from the median but counted as 0 in
  ;; the deviations, giving 4.75.
  (let ((dg (datagrid-from-vectors [nil "10" "2.5" "" "7" "-1"])))
    (should (equal (datagrid-column-mad dg 0) 3.75))))

(ert-deftest datagrid-test-column-mad-coded-and-empty ()
  (should (equal (datagrid-column-mad (datagrid-test-coded) 0 t) 0.5))
  (should (null (datagrid-column-mad
                 (datagrid-from-vectors [nil nil nil]) 0))))


;;;; datagrid-report-ordinal

(ert-deftest datagrid-test-report-ordinal-stats ()
  (let ((report (datagrid-report-ordinal (datagrid-test-ordinal-dg) 0)))
    (should (equal (car report) "o"))
    (should (= (cdr (assoc "vcount" report)) 6.0))
    (should (= (cdr (assoc "vmin" report)) 1.0))
    (should (= (cdr (assoc "vmax" report)) 5.0))
    (should (= (cdr (assoc "vmedian" report)) 2.5))
    (should (equal (cdr (assoc "mode" report)) '(2)))
    (should (assoc "quartiles" report))
    (should (assoc "median absolute deviation" report))
    (should-not (assoc "vmean" report))
    (should-not (assoc "vsdev" report))))

(ert-deftest datagrid-test-report-ordinal-with-code ()
  (let ((report (datagrid-report-ordinal (datagrid-test-coded) 0 :code t)))
    (should (= (cdr (assoc "vcount" report)) 4.0))
    (should (= (cdr (assoc "vmin" report)) 2.0))
    (should (= (cdr (assoc "vmax" report)) 4.0))))

(ert-deftest datagrid-test-report-ordinal-with-convert ()
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make :heading "s"
                                    :data ["1" "2" "3" "4" "5"]
                                    :lom "ordinal")))
         (report (datagrid-report-ordinal dg 0 :convert t)))
    (should (= (cdr (assoc "vcount" report)) 5.0))
    (should (= (cdr (assoc "vmedian" report)) 3.0))))


;;;; datagrid-report-interval

(ert-deftest datagrid-test-report-interval-stats ()
  (let ((report (datagrid-report-interval (datagrid-test-interval-dg) 0)))
    (should (equal (car report) "i"))
    (should (= (cdr (assoc "vcount" report)) 4.0))
    (should (= (cdr (assoc "vmin" report)) 10.0))
    (should (= (cdr (assoc "vmax" report)) 40.0))
    (should (= (cdr (assoc "vmedian" report)) 25.0))
    (should (= (cdr (assoc "vmean" report)) 25.0))
    (should (datagrid-test-approx= (cdr (assoc "vsdev" report)) 12.909944487 1e-4))
    (should (assoc "mode" report))
    (should (assoc "quartiles" report))
    (should-not (assoc "vgmean" report))
    (should-not (assoc "rms" report))))


;;;; datagrid-report-ratio

(ert-deftest datagrid-test-report-ratio-stats ()
  (let ((report (datagrid-report-ratio (datagrid-test-ratio-dg) 0)))
    (should (equal (car report) "r"))
    (should (= (cdr (assoc "vcount" report)) 5.0))
    (should (= (cdr (assoc "vmin" report)) 1.0))
    (should (= (cdr (assoc "vmax" report)) 5.0))
    (should (= (cdr (assoc "vmedian" report)) 3.0))
    (should (= (cdr (assoc "vmean" report)) 3.0))
    (should (datagrid-test-approx= (cdr (assoc "vsdev" report)) 1.5811388 1e-4))
    (should (datagrid-test-approx= (cdr (assoc "vgmean" report)) 2.6051710 1e-4))
    (should (datagrid-test-approx= (cdr (assoc "rms" report)) 3.3166247 1e-4))
    (should (assoc "mode" report))
    (should (assoc "quartiles" report))))

(ert-deftest datagrid-test-report-ratio-with-convert ()
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make :heading "s"
                                    :data ["1" "2" "3" "4" "5"]
                                    :lom "ratio")))
         (report (datagrid-report-ratio dg 0 :convert t)))
    (should (= (cdr (assoc "vmean" report)) 3.0))))


;;;; datagrid-report-all-lom dispatch

(ert-deftest datagrid-test-report-all-lom-dispatches-by-lom ()
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make :heading "n"
                                    :data ["a" "b" "a" "c" "b"]
                                    :lom "nominal")
              (datagrid-column-make :heading "o" :data [1 2 3 4 5]
                                    :lom "ordinal")
              (datagrid-column-make :heading "i" :data [10 20 30 40 50]
                                    :lom "interval")
              (datagrid-column-make :heading "r" :data [1.0 2.0 3.0 4.0 5.0]
                                    :lom "ratio")))
         (reports (datagrid-report-all-lom dg)))
    (should (assoc "cardinality" (cdr (nth 0 reports))))
    (should (assoc "median absolute deviation" (cdr (nth 1 reports))))
    (should-not (assoc "vmean" (cdr (nth 1 reports))))
    (should (assoc "vmean" (cdr (nth 2 reports))))
    (should-not (assoc "vgmean" (cdr (nth 2 reports))))
    (should (assoc "vgmean" (cdr (nth 3 reports))))
    (should (assoc "rms" (cdr (nth 3 reports))))))

(ert-deftest datagrid-test-report-all-lom-nil-treated-as-nominal ()
  (let* ((dg (datagrid-test-mk (datagrid-column-make :heading "x"
                                                :data ["a" "b" "a"]
                                                :lom nil)))
         (reports (datagrid-report-all-lom dg)))
    (should (assoc "cardinality" (cdr (nth 0 reports))))))


;;;; dplyr-aligned summaries

(ert-deftest datagrid-test-count-returns-datagrid ()
  (let* ((dg (datagrid-from-vectors ["name" "a" "b" "a" "c" "b" "a"]))
         (out (datagrid-count dg "name"))
         (sorted (datagrid-count dg "name" :sort t :name "freq")))
    (should (equal (datagrid-get-headings out) ["name" "n"]))
    (should (equal (datagrid-pull out 0) ["a" "b" "c"]))
    (should (equal (datagrid-pull out 1) [3 2 1]))
    (should (equal (datagrid-get-headings sorted) ["name" "freq"]))
    (should (equal (datagrid-pull sorted 1) [3 2 1]))))

(ert-deftest datagrid-test-distinct-row-and-column-forms ()
  (let* ((dg (datagrid-from-vectors
              ["name" "a" "b" "a" "c" "b"]
              ["v" 1 2 1 3 9]))
         (col-only (datagrid-distinct dg "name"))
         (rows (datagrid-distinct dg))
         (subset (datagrid-distinct dg "name" "v")))
    (should (equal (datagrid-get-headings col-only) ["name"]))
    (should (equal (datagrid-pull col-only 0) ["a" "b" "c"]))
    (should (equal (datagrid-pull rows 0) ["a" "b" "c" "b"]))
    (should (equal (datagrid-pull rows 1) [1 2 3 9]))
    (should (equal (datagrid-pull subset 0) ["a" "b" "c" "b"]))))

(ert-deftest datagrid-test-summarize-returns-one-row-datagrid ()
  (let* ((dg (datagrid-test-simple))
         (out (datagrid-summarize
               dg
               '((:name "sum" :fn + :col 1)
                 (:name "max" :fn max :col "score")))))
    (should (datagridp out))
    (should (equal (datagrid-dimensions out) '(2 . 1)))
    (should (equal (datagrid-to-alist out t) '(("sum" 100) ("max" 40))))))

(ert-deftest datagrid-test-summarize-negative-and-product ()
  ;; Regression: the 0 seed leaked through summarize too.
  (let* ((dg (datagrid-from-vectors ["v" -4 -2 -8]))
         (out (datagrid-summarize
               dg
               '((:name "max" :fn max :col "v")
                 (:name "min" :fn min :col "v")
                 (:name "prod" :fn * :col 0)
                 (:name "sum" :fn + :col 0)))))
    (should (equal (datagrid-to-alist out t)
                   '(("max" -2) ("min" -8) ("prod" -64) ("sum" -14))))))

(ert-deftest datagrid-test-summarize-initial-value ()
  (let* ((dg (datagrid-from-vectors ["v" 1 2 3]))
         (out (datagrid-summarize
               dg
               '((:name "seeded" :fn + :col "v" :initial-value 10)
                 (:name "nil-seed" :fn (lambda (acc x) (cons x acc))
                        :col "v" :initial-value nil)
                 (:name "unseeded" :fn + :col "v")))))
    (should (equal (datagrid-to-alist out t)
                   '(("seeded" 16)
                     ("nil-seed" (3 2 1))
                     ("unseeded" 6))))))

(ert-deftest datagrid-test-summarize-calc-ignores-initial-value ()
  (let* ((dg (datagrid-from-vectors ["v" 1 2 3]))
         (out (datagrid-summarize
               dg '((:name "m" :fn "vmax" :col "v" :calc t
                           :initial-value 100)))))
    (should (equal (datagrid-to-alist out t) '(("m" 3))))))

(ert-deftest datagrid-test-summarize-old-forms-explain-change ()
  "Calls in the pre-1.1 form signal an error that names the change."
  (let ((dg (datagrid-test-simple)))
    (dolist (thunk
             (list (lambda ()
                     (datagrid-summarize dg '(:name "sum" :fn + :col 1)))
                   (lambda ()
                     (datagrid-summarize dg
                                         '(:name "sum" :fn + :col 1)
                                         '(:name "max" :fn max :col 1)))))
      (let ((err (should-error (funcall thunk))))
        (should (string-match-p "Since version 1\\.1"
                                (error-message-string err)))))))

(ert-deftest datagrid-test-summarize-rejects-unknown-keyword ()
  (let* ((dg (datagrid-test-simple))
         (err (should-error
               (datagrid-summarize dg '((:name "sum" :fn + :col 1))
                                   :bye "group"))))
    (should (string-match-p "Unknown keyword argument :bye"
                            (error-message-string err)))))

(ert-deftest datagrid-test-summarize-help-shows-new-signature ()
  (should (string-match-p
           "(fn DATAGRID SPECS &key BY)"
           (documentation 'datagrid-summarize t))))

(ert-deftest datagrid-test-summarize-ungrouped-empty-datagrid ()
  "Without BY, an empty datagrid still gives one row."
  (let* ((dg (datagrid-from-vectors ["v"]))
         (out (datagrid-summarize
               dg '((:name "sum" :fn + :col "v")
                    (:name "max" :fn max :col "v")))))
    (should (equal (datagrid-to-alist out t) '(("sum" 0) ("max" nil))))))

(ert-deftest datagrid-test-summarize-by-one-column ()
  (let* ((dg (datagrid-test-simple))
         (out (datagrid-summarize
               dg
               '((:name "total" :fn + :col "score")
                 (:name "top" :fn max :col "score"))
               :by "group")))
    (should (equal (datagrid-get-headings out) ["group" "total" "top"]))
    (should (equal (datagrid-pull out "group") ["x" "y"]))
    (should (equal (datagrid-pull out "total") [40 60]))
    (should (equal (datagrid-pull out "top") [30 40]))))

(ert-deftest datagrid-test-summarize-by-index-and-list-forms-agree ()
  (let* ((dg (datagrid-test-simple))
         (specs '((:name "total" :fn + :col "score")))
         (by-heading (datagrid-summarize dg specs :by "group"))
         (by-index (datagrid-summarize dg specs :by 2))
         (by-list (datagrid-summarize dg specs :by '("group"))))
    (should (equal (datagrid-to-alist by-heading t)
                   (datagrid-to-alist by-index t)))
    (should (equal (datagrid-to-alist by-heading t)
                   (datagrid-to-alist by-list t)))))

(ert-deftest datagrid-test-summarize-by-two-columns ()
  (let* ((dg (datagrid-from-vectors
              ["site" "a" "a" "b" "a" "b"]
              ["year" 1 2 1 1 1]
              ["v" 1 10 100 2 200]))
         (out (datagrid-summarize
               dg '((:name "sum" :fn + :col "v"))
               :by '("site" "year"))))
    (should (equal (datagrid-get-headings out) ["site" "year" "sum"]))
    (should (equal (datagrid-pull out "site") ["a" "a" "b"]))
    (should (equal (datagrid-pull out "year") [1 2 1]))
    (should (equal (datagrid-pull out "sum") [3 10 300]))))

(ert-deftest datagrid-test-summarize-by-keeps-key-metadata ()
  "Key columns keep their level of measurement and coding."
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make :heading "rating"
                                    :data ["Agree" "Neutral" "Agree"]
                                    :lom "ordinal"
                                    :code '(("Neutral" . 3)
                                            ("Agree" . 4)))
              (datagrid-column-make :heading "v" :data [1 2 3])))
         (out (datagrid-summarize
               dg '((:name "sum" :fn + :col "v")) :by "rating"))
         (key (aref (datagrid-columns out) 0))
         (sum (aref (datagrid-columns out) 1)))
    (should (equal (datagrid-column-lom key) "ordinal"))
    (should (equal (datagrid-column-code key)
                   '(("Neutral" . 3) ("Agree" . 4))))
    (should (equal (datagrid-column-decode out "rating") [4 3]))
    (should-not (datagrid-column-lom sum))
    (should (equal (datagrid-pull out "sum") [4 2]))))

(ert-deftest datagrid-test-summarize-by-code-and-calc-per-group ()
  "Spec options such as :code and :calc apply within each group."
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make :heading "g" :data ["a" "b" "a" "b"])
              (datagrid-column-make :heading "r"
                                    :data ["lo" "hi" "hi" "hi"]
                                    :code '(("lo" . 1) ("hi" . 5)))))
         (out (datagrid-summarize
               dg '((:name "coded-sum" :fn + :col "r" :code t)
                    (:name "coded-max" :fn "vmax" :col "r"
                           :code t :calc t))
               :by "g")))
    (should (equal (datagrid-pull out "coded-sum") [6 10]))
    (should (equal (datagrid-pull out "coded-max") [5 5]))))

(ert-deftest datagrid-test-summarize-by-nil-key-is-a-group ()
  (let* ((dg (datagrid-from-vectors ["g" "a" nil "a" nil] ["v" 1 2 3 4]))
         (out (datagrid-summarize
               dg '((:name "sum" :fn + :col "v")) :by "g")))
    (should (equal (datagrid-pull out "g") ["a" nil]))
    (should (equal (datagrid-pull out "sum") [4 6]))))

(ert-deftest datagrid-test-summarize-by-follows-row-order ()
  "Groups appear in the datagrid's logical row order."
  (let* ((dg (datagrid-sort (datagrid-test-simple)
                            '(:col "score" :reverse t)))
         (out (datagrid-summarize
               dg '((:name "first" :fn (lambda (acc _x) acc)
                           :col "name"))
               :by "group")))
    (should (equal (datagrid-pull out "group") ["y" "x"]))
    (should (equal (datagrid-pull out "first") ["Dave" "Carol"]))))

(ert-deftest datagrid-test-summarize-by-on-filtered-view ()
  "Grouping a filtered view sees only the kept rows."
  (let* ((dg (datagrid-filter-by-mask (datagrid-test-simple)
                                      [t t nil t]))
         (out (datagrid-summarize
               dg '((:name "total" :fn + :col "score")) :by "group")))
    (should (equal (datagrid-pull out "group") ["x" "y"]))
    (should (equal (datagrid-pull out "total") [10 60]))))

(ert-deftest datagrid-test-summarize-by-empty-datagrid ()
  "With BY and no rows, the result has headings and no rows."
  (let* ((dg (datagrid-test-mk
              (datagrid-column-make :heading "g" :data [] :lom "nominal")
              (datagrid-column-make :heading "v" :data [])))
         (out (datagrid-summarize
               dg '((:name "sum" :fn + :col "v")) :by "g")))
    (should (equal (datagrid-get-headings out) ["g" "sum"]))
    (should (equal (datagrid-dimensions out) '(2 . 0)))))

(ert-deftest datagrid-test-summarize-bad-column-errors-without-rows ()
  "Column references are checked even when there are no groups."
  (let ((dg (datagrid-from-vectors ["g"] ["v"])))
    (should-error (datagrid-summarize
                   dg '((:name "sum" :fn + :col "missing")) :by "g"))
    (should-error (datagrid-summarize
                   dg '((:name "sum" :fn + :col "v")) :by "missing"))))

(ert-deftest datagrid-test-summarize-chains-with-thread-first ()
  (let ((out (thread-first (datagrid-test-simple)
               (datagrid-summarize '((:name "total" :fn + :col "score"))
                                   :by "group")
               (datagrid-sort '(:col "total" :reverse t)))))
    (should (equal (datagrid-pull out "group") ["y" "x"]))
    (should (equal (datagrid-pull out "total") [60 40]))))


;;;; datagrid-group-modify

(ert-deftest datagrid-test-group-modify-one-row-per-group ()
  (let* ((dg (datagrid-from-vectors
              ["g" "a" "b" "a" "b" "a"]
              ["v" 1 10 2 20 3]
              ["tag" "x" "y" "x" "y" "x"]))
         (out (datagrid-group-modify
               dg
               (lambda (sub)
                 (let ((vs (datagrid-pull sub "v"))
                       (ks (datagrid-pull sub "g")))
                   (datagrid-test-mk
                    (datagrid-column-make :heading "g"   :data (vector (aref ks 0)))
                    (datagrid-column-make :heading "sum" :data (vector (seq-reduce #'+ vs 0))))))
               "g")))
    (should (equal (datagrid-get-headings out) ["g" "sum"]))
    (should (equal (datagrid-pull out "g")   ["a" "b"]))
    (should (equal (datagrid-pull out "sum") [6 30]))))

(ert-deftest datagrid-test-group-modify-multi-row-per-group ()
  (let* ((dg (datagrid-from-vectors ["g" "a" "b" "a" "b"] ["v" 1 10 2 20]))
         (out (datagrid-group-modify
               dg
               (lambda (sub)
                 (let* ((vs (datagrid-pull sub "v"))
                        (ks (datagrid-pull sub "g"))
                        (n  (length vs)))
                   (datagrid-test-mk
                    (datagrid-column-make :heading "g" :data (make-vector n (aref ks 0)))
                    (datagrid-column-make :heading "v" :data vs))))
               "g")))
    (should (equal (datagrid-get-headings out) ["g" "v"]))
    (should (equal (datagrid-pull out "g") ["a" "a" "b" "b"]))
    (should (equal (datagrid-pull out "v") [1 2 10 20]))))

(ert-deftest datagrid-test-group-modify-empty-input ()
  (let* ((dg (datagrid-from-vectors ["g"] ["v"]))
         (out (datagrid-group-modify dg #'identity "g")))
    (should (datagridp out))
    (should (zerop (datagrid--ncols out)))))

(ert-deftest datagrid-test-group-modify-schema-mismatch ()
  (let ((dg (datagrid-from-vectors ["g" "a" "b"] ["v" 1 2])))
    (should-error
     (datagrid-group-modify
      dg
      (lambda (sub)
        (let ((ks (datagrid-pull sub "g"))
              (vs (datagrid-pull sub "v")))
          (if (equal (aref ks 0) "a")
              (datagrid-test-mk (datagrid-column-make :heading "g" :data (vector (aref ks 0)))
                           (datagrid-column-make :heading "v" :data vs))
            (datagrid-test-mk (datagrid-column-make :heading "g"     :data (vector (aref ks 0)))
                         (datagrid-column-make :heading "other" :data vs)))))
      "g"))))

(ert-deftest datagrid-test-group-modify-first-result-not-datagrid ()
  ;; The first group's result must be validated too, not just the rest.
  (let* ((dg (datagrid-from-vectors ["g" "a" "b"] ["v" 1 2]))
         (err (should-error
               (datagrid-group-modify
                dg
                (lambda (sub)
                  (if (equal (aref (datagrid-pull sub "g") 0) "a")
                      'not-a-datagrid
                    sub))
                "g"))))
    (should (string-match-p "not a datagrid" (error-message-string err)))))


(provide 'datagrid-stats-test)
;;; datagrid-stats-test.el ends here
