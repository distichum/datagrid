;;; datagrid-report-variants.el --- Alternatives to datagrid--report-numeric  -*- lexical-binding: t -*-

;; Copyright (C) 2025 Joshua Lambert

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Two alternatives to `datagrid--report-numeric' in datagrid-stats.el.
;; Both take the same arguments and return the same report.
;;
;; Commit 9aa1488 created `datagrid--report-numeric' by merging the
;; ordinal, interval, and ratio reports, which differed only in their
;; list of Calc statistics. It calls the Calc wrapper once per
;; statistic. It builds a one-column datagrid so it can reuse the
;; public mode, quartile, and MAD helpers, which take a datagrid and a
;; column. That datagrid gets its own copy of the data because Calc
;; then needed floats in its own form, which Lisp helpers cannot use.
;;
;; At the time, the wrapper called the Calc function directly, so one
;; call per statistic was cheap. Commit 8bf0944 moved the wrapper to
;; `calc-eval' with the list passed as text, to stop display modes
;; from changing results. Each call now parses the whole list, so the
;; report pays that cost once per statistic and twice more for MAD.
;;
;; `datagrid--report-numeric-shared-vec' converts the column to a Calc
;; vector once and passes it to one `calc-eval' call per statistic.
;;
;; `datagrid--report-numeric-one-call' converts the column once and
;; computes every statistic in a single `calc-eval' call.
;;
;; Both reuse the median for MAD instead of computing it again. Mode
;; and quartiles are computed as before.

;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'calc)
(require 'calc-ext)
(require 'datagrid-stats)

(defun datagrid--report-numeric-shared-vec (datagrid col stats-name code
                                                     convert include-mad)
  "Build a numeric summary report for DATAGRID column at COL.
This returns the same report as `datagrid--report-numeric'. It
converts the column to a Calc vector once and passes that vector to
one `calc-eval' call per statistic.

COL is a zero-based column number or a heading string. STATS-NAME is
a list of Calc function abbreviations to compute. CODE and CONVERT
have the same meaning as in the public report functions. If
INCLUDE-MAD is non-nil, append the median absolute deviation."
  (datagrid--check datagrid)
  (cl-flet ((to-calc (x)
              (pcase x
                ((pred integerp) x)
                ((and (pred floatp) (guard (< (abs x) 1.0e+INF)))
                 (math-read-number (number-to-string x)))
                ((or `(float ,(pred integerp) ,(pred integerp))
                     `(frac ,(pred integerp) ,(pred integerp)))
                 x)
                (_ (error "Not a finite number for Calc: %S" x))))
            (calc (abbrev calc-vec)
              (let ((result
                     (calc-eval
                      (list (list (intern (concat "calcFunc-" abbrev))
                                  calc-vec)
                            'calc-internal-prec calc-internal-prec
                            'calc-display-working-message nil))))
                (cond ((consp result)
                       (error "Calc error in %s: %s" abbrev (cadr result)))
                      ((string-match-p
                        "\\`-?[0-9]+\\.?[0-9]*\\(?:e-?[0-9]+\\)?\\'" result)
                       (string-to-number result))))))
    (let* ((idx (datagrid--resolve-col datagrid col))
           (vec (datagrid--pull-decoded datagrid idx code))
           (lst (datagrid--prep-calc-vec vec convert))
           (calc-vec (cons 'vec (cl-loop for x in lst
                                         collect (to-calc x))))
           (stats (cl-loop for statn in stats-name
                           collect (calc statn calc-vec)))
           ;; Mode and quartiles need nil kept and strings converted.
           (plain (datagrid-unknown-type-to-number vec))
           (new-dg (datagrid-make
                    :columns (vector (datagrid-column-make :data plain))))
           (mad (when include-mad
                  (let* ((nums (seq-keep #'identity plain))
                         (pos (cl-position "vmedian" stats-name
                                           :test #'equal))
                         (median (if pos
                                     (nth pos stats)
                                   (calc "vmedian"
                                         (cons 'vec
                                               (cl-loop for x in nums
                                                        collect
                                                        (to-calc x)))))))
                    (when median
                      (calc "vmedian"
                            (cons 'vec
                                  (cl-loop for x in nums
                                           collect (to-calc
                                                    (abs (- x median)))))))))))
      (append
       (list (datagrid-column-heading
              (elt (datagrid-columns datagrid)
                   (datagrid--col-at datagrid idx))))
       (cl-mapcar #'cons stats-name stats)
       (list (cons "mode" (datagrid-column-mode new-dg 0)))
       (list (cons "quartiles" (datagrid-column-quartiles new-dg 0)))
       (when include-mad
         (list (cons "median absolute deviation" mad)))))))

(defun datagrid--report-numeric-one-call (datagrid col stats-name code
                                                   convert include-mad)
  "Build a numeric summary report for DATAGRID column at COL.
This returns the same report as `datagrid--report-numeric'. It
converts the column to a Calc vector once and computes every
statistic in a single `calc-eval' call. MAD needs the median first,
so it takes one more call.

COL is a zero-based column number or a heading string. STATS-NAME is
a list of Calc function abbreviations to compute. CODE and CONVERT
have the same meaning as in the public report functions. If
INCLUDE-MAD is non-nil, append the median absolute deviation."
  (datagrid--check datagrid)
  (cl-flet ((to-calc-vec (lst)
              (cons 'vec
                    (cl-loop
                     for x in lst
                     collect
                     (pcase x
                       ((pred integerp) x)
                       ((and (pred floatp) (guard (< (abs x) 1.0e+INF)))
                        (math-read-number (number-to-string x)))
                       ((or `(float ,(pred integerp) ,(pred integerp))
                            `(frac ,(pred integerp) ,(pred integerp)))
                        x)
                       (_ (error "Not a finite number for Calc: %S" x))))))
            (calc-all (abbrevs calc-vec)
              ;; Each `$' is CALC-VEC. Results come back one per line.
              (let ((result
                     (calc-eval
                      (list (mapconcat (lambda (a) (concat a "($)"))
                                       abbrevs ", ")
                            'calc-internal-prec calc-internal-prec
                            'calc-display-working-message nil)
                      "\n" calc-vec)))
                (when (consp result)
                  (error "Calc error in %s: %s"
                         (string-join abbrevs ", ") (cadr result)))
                (cl-loop
                 for s in (split-string result "\n")
                 collect (and (string-match-p
                               "\\`-?[0-9]+\\.?[0-9]*\\(?:e-?[0-9]+\\)?\\'" s)
                              (string-to-number s))))))
    (let* ((idx (datagrid--resolve-col datagrid col))
           (vec (datagrid--pull-decoded datagrid idx code))
           (lst (datagrid--prep-calc-vec vec convert))
           ;; Add a median for MAD when the report does not have one.
           (pos (and include-mad
                     (cl-position "vmedian" stats-name :test #'equal)))
           (extra (and include-mad (not pos)))
           (results (calc-all (if extra
                                  (append stats-name '("vmedian"))
                                stats-name)
                              (to-calc-vec lst)))
           (stats (seq-take results (length stats-name)))
           ;; Mode and quartiles need nil kept and strings converted.
           (plain (datagrid-unknown-type-to-number vec))
           (new-dg (datagrid-make
                    :columns (vector (datagrid-column-make :data plain))))
           (mad (when include-mad
                  (let ((nums (seq-keep #'identity plain))
                        (median (nth (or pos (length stats-name)) results)))
                    (when median
                      (car (calc-all
                            '("vmedian")
                            (to-calc-vec
                             (cl-loop for x in nums
                                      collect (abs (- x median)))))))))))
      (append
       (list (datagrid-column-heading
              (elt (datagrid-columns datagrid)
                   (datagrid--col-at datagrid idx))))
       (cl-mapcar #'cons stats-name stats)
       (list (cons "mode" (datagrid-column-mode new-dg 0)))
       (list (cons "quartiles" (datagrid-column-quartiles new-dg 0)))
       (when include-mad
         (list (cons "median absolute deviation" mad)))))))

(provide 'datagrid-report-variants)
;;; datagrid-report-variants.el ends here