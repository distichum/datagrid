;;; datagrid-calc-proposed.el --- Faster Calc wrapper  -*- lexical-binding: t -*-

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

;; A proposed replacement for `datagrid-calc-function-wrapper' in
;; datagrid-stats.el, with a new helper, `datagrid--calc-number'.
;;
;; The current wrapper writes the whole list as text and Calc parses
;; it back. That parse grows much faster than the list. At 10,000
;; numbers it takes about 1.9 seconds, while the statistic itself takes
;; a few milliseconds. This version builds the formula as a Calc object
;; and passes it to `calc-eval', so Calc parses no text. Only Lisp
;; floats are converted through a string, one at a time. Integers and
;; Calc numbers are passed as they are. The result is handled as
;; before, so return values do not change.
;;
;; Loading this file after datagrid replaces the current definition.
;; To benchmark it, byte-compile it with the package as described in
;; datagrid-bench.el, then run:
;;
;;   DATAGRID_BENCH_FILTER='calc\|Calc\|report' \
;;   emacs -Q --batch -L . -L benchmarks -l datagrid-bench \
;;     -l datagrid-calc-proposed -f datagrid-bench-batch
;;
;; Best times at 10,000 rows, before and after:
;;
;;   vmean of a float column      2,229 ms    38 ms
;;   vmean of an integer column     900 ms   1.3 ms
;;   report-ratio                  16.9 s    462 ms
;;   report-all-lom                25.1 s    604 ms
;;
;; The test suite passes with this version loaded. Its results match
;; the current wrapper on 18 Calc functions and 6 kinds of input.

;;; Code:
(require 'cl-lib)
(require 'calc)
(require 'calc-ext)
(require 'datagrid-stats)

(defun datagrid--calc-number (x)
  "Return the number X in Calc's internal form.
X is a Lisp integer, a finite Lisp float, or a Calc float or
fraction. Integers and Calc numbers are returned as they are. A
float is written with `number-to-string' and read back with
`math-read-number', which gives the value Calc reads from that text.
Signal an error for anything else."
  (pcase x
    ((pred integerp) x)
    ((and (pred floatp) (guard (< (abs x) 1.0e+INF)))
     (math-read-number (number-to-string x)))
    ((or `(float ,(pred integerp) ,(pred integerp))
         `(frac ,(pred integerp) ,(pred integerp)))
     x)
    (_ (error "Not a finite number for Calc: %S" x))))

(defun datagrid-calc-function-wrapper (func-abbrev lst)
  "Call a Calc vector function for a list.
FUNC-ABBREV is a string which comes from a Calc function.
LST is a list. This function only handles single-variable vector
statistics.

Examples:

  (datagrid-calc-function-wrapper \"vmax\" \\='(1 2 3 4 5 5000))
  (datagrid-calc-function-wrapper \"vflat\" \\='(1 2 3 4 5 5000))
  (datagrid-calc-function-wrapper \"vmedian\" \\='(1 2 3 4 5 5000))

LST must hold only numbers, without nil. They may be Lisp numbers
or Calc numbers. Lisp floats are passed to Calc exactly, so they
need no conversion first.

The calculation runs through `calc-eval' with Calc's default modes,
apart from `calc-internal-prec', so display settings such as digit
grouping cannot change the result. Return a Lisp number, or nil
when Calc cannot reduce the input to a real number, as for the
median of an empty list or the standard deviation of one value.

You can find Calc functions by doing \\[describe-function] and
typing calcFunc- and viewing completions. You can also find the
functions in the Calc documentation in many places. Info node
`(calc) Single-Variable Statistics' lists the single-variable
statistics, which include:

vcount, vsum, vprod, vmax, vmean, vmeane, vmedian, vhmean,
vgmean, agmean, rms, vsdev, vpsdev, vvar, vpvar, vflat

Also see Info node `(calc) Function Index'. Usually you will find
the Emacs Lisp function name followed by the abbreviation. For
example (calc-vector-mean) [vmean]."
  (let* ((vec (cons 'vec (cl-loop for x in lst
                                  collect (datagrid--calc-number x))))
         (formula (list (intern (concat "calcFunc-" func-abbrev)) vec))
         (result (calc-eval (list formula
                                  'calc-internal-prec calc-internal-prec
                                  'calc-display-working-message nil))))
    (cond ((consp result)
           (error "Calc error in %s: %s" func-abbrev (cadr result)))
          ((string-match-p "\\`-?[0-9]+\\.?[0-9]*\\(?:e-?[0-9]+\\)?\\'"
                           result)
           (string-to-number result)))))

(provide 'datagrid-calc-proposed)
;;; datagrid-calc-proposed.el ends here