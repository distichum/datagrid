;;; datagrid-bench.el --- Benchmarks for datagrid -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Joshua Lambert

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; Timing cases for the datagrid functions most likely to affect
;; performance. Each case belongs to a tier:
;;
;;   T1  costly single calls (Calc, import, transpose, export)
;;   T2  helpers that run once per row, cell, or comparison
;;   T3  functions whose cost grows badly with input size
;;
;; Every case runs on a generated grid at each size in
;; `datagrid-bench-sizes'. The grid is deterministic, so runs on
;; different commits time the same data.
;;
;; Byte-compile the package and this file first. Interpreted code is
;; many times slower and hides the costs that users see. From the
;; repository root:
;;
;;   emacs -Q --batch -L . -f batch-byte-compile \
;;     datagrid.el datagrid-verbs.el datagrid-stats.el datagrid-join.el \
;;     benchmarks/datagrid-bench.el
;;
;; Then run every case:
;;
;;   emacs -Q --batch -L . -L benchmarks -l datagrid-bench \
;;     -f datagrid-bench-batch
;;
;; These environment variables control a batch run:
;;
;;   DATAGRID_BENCH_SIZES   row counts, as in "1000,10000,100000"
;;   DATAGRID_BENCH_FILTER  regexp matched against "T<tier> <name>",
;;                          so "^T1" selects tier 1 and "join" selects
;;                          the joins
;;   DATAGRID_BENCH_REPEAT  timed runs per case (default 3)
;;   DATAGRID_BENCH_ALL     non-empty to run cases past their row limit
;;   DATAGRID_BENCH_RECORD  history file to append the run to, such as
;;                          benchmarks/history.dat
;;   DATAGRID_BENCH_COMMIT  commit to record, for a copy of the code
;;                          outside git. Otherwise git is asked, and
;;                          "+changes" marks uncommitted changes.
;;   DATAGRID_BENCH_MACHINE machine to record, when /proc/cpuinfo is
;;                          missing or not the description wanted
;;   DATAGRID_BENCH_NOTE    free text to record with the run
;;
;; To record a run for later comparison:
;;
;;   DATAGRID_BENCH_RECORD=benchmarks/history.dat \
;;     DATAGRID_BENCH_SIZES=1000,10000,100000 \
;;     emacs -Q --batch -L . -L benchmarks -l datagrid-bench \
;;     -f datagrid-bench-batch
;;
;; The source blocks in benchmarks/results.org compare the recorded
;; runs. See datagrid-bench-history.el for the file format.
;;
;; Interactively, load this file and call `datagrid-bench-run'.
;; Results go to the *datagrid-bench* buffer.
;;
;; The CSV import cases need csv-mode or pcsv. They are skipped when
;; the library cannot be loaded.

;;; Code:
(require 'cl-lib)
(require 'benchmark)
(require 'datagrid)
(require 'datagrid-verbs)
(require 'datagrid-stats)
(require 'datagrid-join)
(require 'datagrid-bench-history)
;; Load Calc now so its load time is not counted in the first Calc case.
(require 'calc)


;;;; Settings

(defvar datagrid-bench-sizes '(1000 10000)
  "Row counts to run every case at.")

(defvar datagrid-bench-repeat 3
  "Number of timed runs per case and size.")

(defvar datagrid-bench-extra-cols 10
  "Number of extra integer columns in the generated grid.
They make the grid wider, which shows costs that grow with the
number of columns.")

(defvar datagrid-bench-ignore-limits nil
  "Non-nil means run cases at sizes past their :max-rows limit.")


;;;; Data generation

(defconst datagrid-bench--likert
  ["Strongly disagree" "Disagree" "Neutral" "Agree" "Strongly agree"]
  "Labels for the coded rating column.")

(defun datagrid-bench--rng (seed)
  "Return a function that gives a new pseudo-random integer per call.
SEED starts the sequence. The same SEED always gives the same
sequence, unlike `random'."
  (let ((x seed))
    (lambda ()
      (setq x (mod (+ (* x 1103515245) 12345) 2147483648))
      (ash x -8))))

(defun datagrid-bench-make-grid (nrows &optional extra-cols)
  "Return a deterministic datagrid with NROWS rows for benchmarks.
EXTRA-COLS is the number of extra integer columns. It defaults to
`datagrid-bench-extra-cols'.

The columns are:
  id      unique integers 0 to NROWS - 1
  name    strings in shuffled order, for string sorts
  group   20 distinct strings, for grouping and joins
  bucket  id divided by 10, for many small groups
  metric  10 distinct strings, for pivoting with bucket
  rating  Likert strings with a code alist
  score   floats from 0 to 1000
  count   integers from 0 to 99
  note    strings, every third one empty or nil
  alt     strings, for coalescing with note
  x01...  integers"
  (let* ((rand (datagrid-bench--rng 42))
         (extra (or extra-cols datagrid-bench-extra-cols))
         (vec (lambda (f)
                (let ((v (make-vector nrows nil)))
                  (dotimes (r nrows)
                    (aset v r (funcall f r)))
                  v)))
         (col (lambda (heading lom f &optional code)
                (datagrid-column-make :heading heading :lom lom :code code
                                      :data (funcall vec f)))))
    (datagrid-make
     :columns
     (vconcat
      (list
       (funcall col "id" "nominal" #'identity)
       (funcall col "name" "nominal"
                (lambda (_r) (format "name-%07d" (funcall rand))))
       (funcall col "group" "nominal"
                (lambda (_r) (format "g%02d" (mod (funcall rand) 20))))
       (funcall col "bucket" "nominal" (lambda (r) (/ r 10)))
       (funcall col "metric" "nominal" (lambda (r) (format "m%d" (% r 10))))
       (funcall col "rating" "ordinal"
                (lambda (_r) (aref datagrid-bench--likert
                                   (mod (funcall rand) 5)))
                (cl-loop for label across datagrid-bench--likert
                         for i from 1
                         collect (cons label i)))
       (funcall col "score" "ratio"
                (lambda (_r) (/ (mod (funcall rand) 100000) 100.0)))
       (funcall col "count" "interval"
                (lambda (_r) (mod (funcall rand) 100)))
       (funcall col "note" nil
                (lambda (r) (pcase (% r 6)
                              (0 nil)
                              (3 "")
                              (_ (format "note-%d" r)))))
       (funcall col "alt" nil (lambda (r) (format "alt-%d" r))))
      (cl-loop for k from 1 to extra
               collect (funcall col (format "x%02d" k) nil
                                (lambda (_r) (mod (funcall rand) 1000))))))))

(defun datagrid-bench--rows (dg)
  "Return DG as a list of row lists, headings first."
  (cons (append (datagrid-get-headings dg) nil)
        (datagrid-safe-transpose (datagrid-to-alist dg))))

(defun datagrid-bench--id-lookup (dg &optional extra)
  "Return a datagrid keyed by the ids of DG, in reverse order.
It has an id column and two value columns. When EXTRA is non-nil,
it also has as many ids again that DG does not have."
  (let* ((n (datagrid--nrows dg))
         (m (if extra (* 2 n) n))
         (ids (make-vector m nil)))
    (dotimes (i m)
      (aset ids i (- m 1 i)))
    (datagrid-make
     :columns
     (vector (datagrid-column-make :heading "id" :data ids)
             (datagrid-column-make
              :heading "label"
              :data (cl-map 'vector (lambda (i) (format "label-%d" i)) ids))
             (datagrid-column-make
              :heading "note"
              :data (cl-map 'vector (lambda (i) (format "patched-%d" i))
                            ids))))))

(defun datagrid-bench--group-lookup ()
  "Return a 20-row datagrid keyed by the group values."
  (datagrid-make
   :columns
   (vector (datagrid-column-make
            :heading "group"
            :data (vconcat (cl-loop for g below 20
                                    collect (format "g%02d" g))))
           (datagrid-column-make
            :heading "label"
            :data (vconcat (cl-loop for g below 20
                                    collect (format "label-%d" g))))
           (datagrid-column-make
            :heading "weight"
            :data (vconcat (number-sequence 1 20))))))


;;;; Case registry

(defvar datagrid-bench-cases nil
  "List of benchmark cases in the order they run.
Each case is a plist with these keys:
  :name      a string that describes the case
  :tier      1, 2, or 3
  :run       a function of one argument, the setup result, that does
             the timed work
  :setup     a function of one argument, the grid, whose result is
             passed to :run. It is not timed. The default passes the
             grid through.
  :teardown  a function of one argument, the setup result, called
             after the timed runs
  :requires  a feature that must load for the case to run
  :max-rows  the largest size the case runs at by default")

(defun datagrid-bench-define (name tier &rest props)
  "Define a benchmark case called NAME in TIER.
PROPS are the other keys described in `datagrid-bench-cases'. A case
with the same NAME is replaced, so reloading this file is safe."
  (let ((case (append (list :name name :tier tier) props)))
    (setq datagrid-bench-cases
          (append (cl-remove name datagrid-bench-cases
                             :key (lambda (c) (plist-get c :name))
                             :test #'equal)
                  (list case)))
    name))


;;;; Tier 1: costly single calls

(datagrid-bench-define
 "calc wrapper: vmean of score" 1
 :setup (lambda (dg) (append (datagrid-pull dg "score") nil))
 :run (lambda (nums) (datagrid-calc-function-wrapper "vmean" nums)))

(datagrid-bench-define
 "calc wrapper: vmedian of score" 1
 :setup (lambda (dg) (append (datagrid-pull dg "score") nil))
 :run (lambda (nums) (datagrid-calc-function-wrapper "vmedian" nums)))

(datagrid-bench-define
 "reduce-vec: + of score, no Calc" 1
 :run (lambda (dg) (datagrid-reduce-vec dg #'+ "score")))

(datagrid-bench-define
 "report-ratio: score" 1
 :run (lambda (dg) (datagrid-report-ratio dg "score")))

(datagrid-bench-define
 "report-ordinal: rating, decoded" 1
 :run (lambda (dg) (datagrid-report-ordinal dg "rating" :code t :convert t)))

(datagrid-bench-define
 "report-all-lom" 1
 :max-rows 10000
 :run (lambda (dg) (datagrid-report-all-lom dg)))

(datagrid-bench-define
 "summarize :by group, Calc vmean" 1
 :run (lambda (dg)
        (datagrid-summarize
         dg '((:name "mean" :fn "vmean" :col "score" :calc t))
         :by "group")))

(datagrid-bench-define
 "summarize :by group, +" 1
 :run (lambda (dg)
        (datagrid-summarize dg '((:name "total" :fn + :col "score"))
                            :by "group")))

(datagrid-bench-define
 "safe-transpose: rows to columns" 1
 :setup (lambda (dg) (cdr (datagrid-bench--rows dg)))
 :run (lambda (rows) (datagrid-safe-transpose rows)))

(datagrid-bench-define
 "from-rows: import row lists" 1
 :setup #'datagrid-bench--rows
 :run (lambda (rows) (datagrid--from-rows rows t)))

(defun datagrid-bench--write-csv (dg &optional coding)
  "Write DG to a temporary CSV file and return its name.
CODING is the coding system to write the file in. If it is nil, Emacs
chooses one, which gives UTF-8 without a byte order mark."
  (let ((file (make-temp-file "datagrid-bench-" nil ".csv"))
        (coding-system-for-write coding))
    (datagrid-to-csv-file dg file t)
    file))

(datagrid-bench-define
 "from-csv-file: csv-mode" 1
 :requires 'csv-mode
 :setup #'datagrid-bench--write-csv
 :run (lambda (file) (datagrid-from-csv-file file t))
 :teardown #'delete-file)

(datagrid-bench-define
 "from-csv-file: pcsv" 1
 :requires 'pcsv
 :setup #'datagrid-bench--write-csv
 :run (lambda (file) (datagrid-from-csv-file file t 'pcsv))
 :teardown #'delete-file)

(datagrid-bench-define
 "from-csv-file: csv-mode, UTF-8 BOM" 1
 :requires 'csv-mode
 :setup (lambda (dg) (datagrid-bench--write-csv dg 'utf-8-with-signature))
 :run (lambda (file) (datagrid-from-csv-file file t))
 :teardown #'delete-file)

(datagrid-bench-define
 "from-csv-file: pcsv, UTF-8 BOM" 1
 :requires 'pcsv
 :setup (lambda (dg) (datagrid-bench--write-csv dg 'utf-8-with-signature))
 :run (lambda (file) (datagrid-from-csv-file file t 'pcsv))
 :teardown #'delete-file)

(datagrid-bench-define
 "from-csv-file: csv-mode, UTF-16LE BOM" 1
 :requires 'csv-mode
 :setup (lambda (dg) (datagrid-bench--write-csv dg 'utf-16le-with-signature))
 :run (lambda (file) (datagrid-from-csv-file file t))
 :teardown #'delete-file)

;; pcsv reads a UTF-16 file whole, not in blocks.
(datagrid-bench-define
 "from-csv-file: pcsv, UTF-16LE BOM" 1
 :requires 'pcsv
 :setup (lambda (dg) (datagrid-bench--write-csv dg 'utf-16le-with-signature))
 :run (lambda (file) (datagrid-from-csv-file file t 'pcsv))
 :teardown #'delete-file)

(datagrid-bench-define
 "to-org-table" 1
 :run (lambda (dg) (datagrid-to-org-table dg)))

(datagrid-bench-define
 "to-org-table :digits 2" 1
 :run (lambda (dg) (datagrid-to-org-table dg :digits 2)))

(datagrid-bench-define
 "to-org-table :footer" 1
 :run (lambda (dg) (datagrid-to-org-table dg :footer "Total")))

(datagrid-bench-define
 "insert-csv into a buffer" 1
 :run (lambda (dg)
        (with-temp-buffer
          (datagrid--insert-csv dg t))))


;;;; Tier 2: per-row, per-cell, and per-comparison helpers

(datagrid-bench-define
 "distinct: group" 2
 :run (lambda (dg) (datagrid-distinct dg "group")))

(datagrid-bench-define
 "distinct: all columns" 2
 :run (lambda (dg) (datagrid-distinct dg)))

(datagrid-bench-define
 "sort: one key, strings" 2
 :run (lambda (dg) (datagrid-sort dg "name")))

(datagrid-bench-define
 "sort: one key, floats" 2
 :run (lambda (dg) (datagrid-sort dg "score")))

(datagrid-bench-define
 "sort: one key, floats, :lessp <" 2
 :run (lambda (dg) (datagrid-sort dg '(:col "score" :lessp <))))

(datagrid-bench-define
 "sort: three keys" 2
 :run (lambda (dg)
        (datagrid-sort dg "group" '(:col "count" :reverse t) "name")))

(datagrid-bench-define
 "count: group" 2
 :run (lambda (dg) (datagrid-count dg "group")))

(datagrid-bench-define
 "pull every column, natural order" 2
 :run (lambda (dg)
        (dotimes (j (datagrid--ncols dg))
          (datagrid-pull dg j))))

(datagrid-bench-define
 "pull every column, after sort" 2
 :setup (lambda (dg) (datagrid-sort dg "name"))
 :run (lambda (dg)
        (dotimes (j (datagrid--ncols dg))
          (datagrid-pull dg j))))

(datagrid-bench-define
 "get-elt by index, every row" 2
 :run (lambda (dg)
        (dotimes (r (datagrid--nrows dg))
          (datagrid-get-elt dg 6 r))))

(datagrid-bench-define
 "get-elt by heading, every row" 2
 :run (lambda (dg)
        (dotimes (r (datagrid--nrows dg))
          (datagrid-get-elt dg "score" r))))

(datagrid-bench-define
 "mutate: new column" 2
 :run (lambda (dg) (datagrid-mutate dg "double" (lambda (x) (* 2 x)) "score")))

(datagrid-bench-define
 "mutate: new column, after sort" 2
 :setup (lambda (dg) (datagrid-sort dg "name"))
 :run (lambda (dg) (datagrid-mutate dg "double" (lambda (x) (* 2 x)) "score")))

(datagrid-bench-define
 "mutate: replace column" 2
 :run (lambda (dg) (datagrid-mutate dg "score" (lambda (x) (* 2 x)) "score")))

(datagrid-bench-define
 "filter: one column" 2
 :run (lambda (dg) (datagrid-filter dg (lambda (x) (> x 500)) "score")))

(datagrid-bench-define
 "filter: two columns" 2
 :run (lambda (dg)
        (datagrid-filter dg (lambda (s c) (and (> s 500) (< c 50)))
                         "score" "count")))

(datagrid-bench-define
 "create-mask + filter-by-mask" 2
 :run (lambda (dg)
        (datagrid-filter-by-mask
         dg (datagrid-create-mask dg (lambda (x) (> x 500)) "score"))))

(datagrid-bench-define
 "where: four columns" 2
 :run (lambda (dg)
        (datagrid-where dg
                        "group" "g03"
                        "metric" '("m1" "m2" "m3")
                        "rating" '("Agree" "Strongly agree")
                        "count" (lambda (c) (< c 50)))))

(datagrid-bench-define
 "column-coerce: two columns" 2
 :run (lambda (dg)
        (datagrid-column-coerce dg '((("count" "x01") . 1+)))))

(datagrid-bench-define
 "column-decode: rating" 2
 :run (lambda (dg) (datagrid-column-decode dg "rating")))


;;;; Tier 3: costs that grow badly with input size

(datagrid-bench-define
 "remove-row: every 10th row" 3
 :setup (lambda (dg)
          (cons dg (number-sequence 0 (1- (datagrid--nrows dg)) 10)))
 :run (lambda (state) (apply #'datagrid-remove-row (car state) (cdr state))))

(datagrid-bench-define
 "add-row: one row" 3
 :setup (lambda (dg)
          (cons dg (append (datagrid-get-row-data dg 0) nil)))
 :run (lambda (state) (datagrid-add-row (car state) (cdr state))))

(datagrid-bench-define
 "left-join on group, 2 columns" 3
 :setup (lambda (dg) (cons dg (datagrid-bench--group-lookup)))
 :run (lambda (state)
        (datagrid-left-join (car state) (cdr state) :on "group")))

(datagrid-bench-define
 "left-join on id, 2 columns" 3
 :setup (lambda (dg) (cons dg (datagrid-bench--id-lookup dg)))
 :run (lambda (state)
        (datagrid-left-join (car state) (cdr state) :on "id")))

(datagrid-bench-define
 "inner-join on id, 2 columns" 3
 :setup (lambda (dg) (cons dg (datagrid-bench--id-lookup dg)))
 :run (lambda (state)
        (datagrid-inner-join (car state) (cdr state) :on "id")))

(datagrid-bench-define
 "full-join on id, extra keys" 3
 :setup (lambda (dg) (cons dg (datagrid-bench--id-lookup dg t)))
 :run (lambda (state)
        (datagrid-full-join (car state) (cdr state) :on "id")))

(datagrid-bench-define
 "anti-join on id" 3
 :setup (lambda (dg) (cons dg (datagrid-bench--id-lookup dg)))
 :run (lambda (state)
        (datagrid-anti-join (car state) (cdr state) :on "id")))

(datagrid-bench-define
 "rows-patch on id: note" 3
 :setup (lambda (dg) (cons dg (datagrid-bench--id-lookup dg)))
 :run (lambda (state)
        (datagrid-rows-patch (car state) (cdr state)
                             :on "id" :cols '(("note" . "note")))))

(datagrid-bench-define
 "summarize :by bucket, +" 3
 :run (lambda (dg)
        (datagrid-summarize dg '((:name "total" :fn + :col "score"))
                            :by "bucket")))

(datagrid-bench-define
 "summarize-across by group" 3
 :run (lambda (dg) (datagrid-summarize-across dg #'length "group")))

(datagrid-bench-define
 "group-by: group" 3
 :run (lambda (dg) (datagrid-group-by dg "group")))

(datagrid-bench-define
 "group-modify by group, first row" 3
 :run (lambda (dg)
        (datagrid-group-modify dg (lambda (g) (datagrid-slice g 0)) "group")))

(datagrid-bench-define
 "group-modify by bucket, first row" 3
 :run (lambda (dg)
        (datagrid-group-modify dg (lambda (g) (datagrid-slice g 0)) "bucket")))

(datagrid-bench-define
 "pivot-wider: bucket x metric" 3
 :run (lambda (dg)
        (datagrid-pivot-wider dg "metric" "score" :id-cols '("bucket"))))

(datagrid-bench-define
 "pivot-longer: score, count" 3
 :run (lambda (dg)
        (datagrid-pivot-longer dg '("score" "count") :headings-to "measure")))

(datagrid-bench-define
 "bind-rows: grid with itself" 3
 :run (lambda (dg) (datagrid-bind-rows dg dg)))

(datagrid-bench-define
 "coalesce: note, alt" 3
 :run (lambda (dg) (datagrid-coalesce dg '("note" "alt"))))


;;;; Running

(defconst datagrid-bench--buffer "*datagrid-bench*"
  "Buffer that interactive runs write to.")

(defun datagrid-bench--emit (fmt &rest args)
  "Write FMT with ARGS to the output of the current run.
In batch, write to standard output. Otherwise append to
`datagrid-bench--buffer'."
  (let ((s (apply #'format fmt args)))
    (if noninteractive
        (princ s)
      (with-current-buffer (get-buffer-create datagrid-bench--buffer)
        (goto-char (point-max))
        (insert s))
      (redisplay))))

(defun datagrid-bench--compiled-p (symbol)
  "Return non-nil if the function SYMBOL is byte or native compiled."
  (let ((f (indirect-function symbol)))
    (if (fboundp 'compiled-function-p)
        (compiled-function-p f)
      (byte-code-function-p f))))

(defun datagrid-bench--skip-reason (case nrows)
  "Return why CASE does not run at NROWS rows, or nil if it runs."
  (let ((feature (plist-get case :requires))
        (max-rows (plist-get case :max-rows)))
    (cond ((and feature (not (require feature nil t)))
           (format "skipped, %s not installed" feature))
          ((and max-rows (> nrows max-rows)
                (not datagrid-bench-ignore-limits))
           (format "skipped, over %d rows" max-rows)))))

(defun datagrid-bench--time-case (case grid repeat)
  "Time CASE on GRID REPEAT times.
Return a plist with :best and :mean in seconds, :gcs, the mean
number of garbage collections per run, and :gc-time, the mean
seconds per run spent in them."
  (let* ((setup (plist-get case :setup))
         (run (plist-get case :run))
         (teardown (plist-get case :teardown))
         (state (if setup (funcall setup grid) grid))
         (times nil)
         (gcs 0)
         (gc-time 0.0))
    (unwind-protect
        (dotimes (_ repeat)
          (garbage-collect)
          (pcase-let ((`(,elapsed ,n-gc ,gc-elapsed)
                       (benchmark-call (lambda () (funcall run state)))))
            (push elapsed times)
            (setq gcs (+ gcs n-gc)
                  gc-time (+ gc-time gc-elapsed))))
      (when teardown
        (funcall teardown state)))
    (list :best (apply #'min times)
          :mean (/ (apply #'+ times) (length times))
          :gcs (/ (float gcs) repeat)
          :gc-time (/ gc-time repeat))))

(defun datagrid-bench--header ()
  "Write the run environment and warn about interpreted code."
  (datagrid-bench--emit "Emacs %s, gc-cons-threshold %d\n"
                        emacs-version gc-cons-threshold)
  (dolist (f '(datagrid-pull datagrid-bench--time-case))
    (unless (datagrid-bench--compiled-p f)
      (datagrid-bench--emit
       "WARNING: %s is not compiled, so timings include interpreter cost.\n"
       f))))

(defun datagrid-bench-run (&optional filter sizes repeat)
  "Run the benchmark cases and return their results.
FILTER is a regexp matched against \"T<tier> <name>\" for each case.
Only matching cases run. Nil runs them all. SIZES is a list of row
counts and defaults to `datagrid-bench-sizes'. REPEAT is the number of
timed runs per case and defaults to `datagrid-bench-repeat'.

Return a list of (NROWS NAME . RESULT) for the cases that ran, where
RESULT is a plist as from `datagrid-bench--time-case'.

Interactively, prompt for FILTER and show the results in the
*datagrid-bench* buffer."
  (interactive (list (let ((s (read-string "Case regexp (empty for all): ")))
                       (unless (string-empty-p s) s))))
  (unless noninteractive
    (with-current-buffer (get-buffer-create datagrid-bench--buffer)
      (erase-buffer))
    (display-buffer datagrid-bench--buffer))
  (let ((sizes (or sizes datagrid-bench-sizes))
        (repeat (or repeat datagrid-bench-repeat))
        (cases (cl-remove-if-not
                (lambda (c)
                  (or (null filter)
                      (string-match-p filter
                                      (format "T%d %s" (plist-get c :tier)
                                              (plist-get c :name)))))
                datagrid-bench-cases))
        (results nil))
    (datagrid-bench--header)
    (dolist (nrows sizes)
      (let ((grid (datagrid-bench-make-grid nrows)))
        (datagrid-bench--emit
         "\n%d rows x %d columns, best of %d\n"
         nrows (datagrid--ncols grid) repeat)
        (datagrid-bench--emit "%-4s %-36s %11s %11s %7s %9s\n"
                              "Tier" "Case" "Best ms" "Mean ms" "GCs/run"
                              "GC ms/run")
        (dolist (case cases)
          (let ((name (plist-get case :name))
                (tier (plist-get case :tier))
                (skip (datagrid-bench--skip-reason case nrows)))
            (if skip
                (datagrid-bench--emit "T%-3d %-36s %s\n" tier name skip)
              (condition-case err
                  (let ((r (datagrid-bench--time-case case grid repeat)))
                    (push (cons nrows (cons name r)) results)
                    (datagrid-bench--emit
                     "T%-3d %-36s %11.2f %11.2f %7.1f %9.2f\n"
                     tier name
                     (* 1000 (plist-get r :best))
                     (* 1000 (plist-get r :mean))
                     (plist-get r :gcs)
                     (* 1000 (plist-get r :gc-time))))
                (error
                 (datagrid-bench--emit "T%-3d %-36s FAILED: %s\n"
                                       tier name
                                       (error-message-string err)))))))))
    (nreverse results)))

;;;; Recording

(defun datagrid-bench--env (name)
  "Return the environment variable NAME, or nil when unset or empty."
  (let ((value (getenv name)))
    (and value (not (string-empty-p value)) value)))

(defun datagrid-bench--commit ()
  "Return the datagrid commit being timed, or nil when unknown.
Use DATAGRID_BENCH_COMMIT when it is set. Otherwise ask git in the
directory of datagrid.el, and add \"+changes\" when the work tree
differs from the commit."
  (or (datagrid-bench--env "DATAGRID_BENCH_COMMIT")
      (let ((default-directory
             (file-name-directory (locate-library "datagrid"))))
        (with-temp-buffer
          (when (eql 0 (ignore-errors
                         (call-process "git" nil t nil
                                       "rev-parse" "--short" "HEAD")))
            (concat (string-trim (buffer-string))
                    (unless (eql 0 (call-process "git" nil nil nil
                                                 "diff" "--quiet" "HEAD"))
                      "+changes")))))))

(defun datagrid-bench--machine ()
  "Return a description of the machine, or nil when unknown.
Use DATAGRID_BENCH_MACHINE when it is set. Otherwise return the CPU
model name from /proc/cpuinfo."
  (or (datagrid-bench--env "DATAGRID_BENCH_MACHINE")
      (when (file-readable-p "/proc/cpuinfo")
        (with-temp-buffer
          (insert-file-contents "/proc/cpuinfo")
          (when (re-search-forward "^model name\\s-*: \\(.*\\)$" nil t)
            (match-string 1))))))

(defun datagrid-bench--record (results repeat)
  "Return RESULTS as a run for `datagrid-bench-history-append'.
RESULTS is a list as returned by `datagrid-bench-run'. REPEAT is the
number of timed runs per case."
  (cl-flet ((ms (seconds) (/ (round (* 100000 seconds)) 100.0)))
    (list :date (format-time-string "%Y-%m-%d")
          :commit (datagrid-bench--commit)
          :emacs emacs-version
          :machine (datagrid-bench--machine)
          :repeat repeat
          :note (datagrid-bench--env "DATAGRID_BENCH_NOTE")
          :results
          (cl-loop for (nrows name . r) in results
                   for case = (cl-find name datagrid-bench-cases
                                       :key (lambda (c) (plist-get c :name))
                                       :test #'equal)
                   collect (list nrows (plist-get case :tier) name
                                 (ms (plist-get r :best))
                                 (ms (plist-get r :mean)))))))

(defun datagrid-bench-batch ()
  "Run the benchmarks from the command line.
Read the DATAGRID_BENCH_* environment variables described in the
commentary of datagrid-bench.el. When DATAGRID_BENCH_RECORD names a
file, append the run to it."
  ;; Make installed packages such as csv-mode loadable under -Q.
  (require 'package)
  (package-initialize)
  (let* ((sizes (getenv "DATAGRID_BENCH_SIZES"))
         (filter (getenv "DATAGRID_BENCH_FILTER"))
         (repeat (if-let* ((r (datagrid-bench--env "DATAGRID_BENCH_REPEAT")))
                     (string-to-number r)
                   datagrid-bench-repeat))
         (record (datagrid-bench--env "DATAGRID_BENCH_RECORD"))
         (datagrid-bench-ignore-limits
          (not (string-empty-p (or (getenv "DATAGRID_BENCH_ALL") ""))))
         (results (datagrid-bench-run
                   (and filter (not (string-empty-p filter)) filter)
                   (and sizes (mapcar #'string-to-number
                                      (split-string sizes "[, ]+" t)))
                   repeat)))
    (when record
      (let ((run (datagrid-bench--record results repeat)))
        (unless (plist-get run :machine)
          (datagrid-bench--emit
           (concat "\nWARNING: the machine is unknown. Set"
                   " DATAGRID_BENCH_MACHINE so its runs are compared"
                   " only with each other.\n")))
        (datagrid-bench-history-append record run))
      (datagrid-bench--emit "\nRecorded the run in %s\n" record))
    results))

(provide 'datagrid-bench)
;;; datagrid-bench.el ends here
