;;; datagrid-bench-history.el --- Benchmark history  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Joshua Lambert

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; A history file keeps every recorded benchmark run, so timings can
;; be compared across commits. It holds one Lisp form per run, oldest
;; first, and each new run is added at the end:
;;
;;   (:date "2026-12-02"
;;    :commit "258de2c"
;;    :emacs "30.2"
;;    :machine "Intel(R) Core(TM) Ultra 5 235U"
;;    :repeat 3
;;    :note "Free text about the run."
;;    :results
;;    ((1000 1 "calc wrapper: vmean of score" 2.38 2.51)
;;     (10000 1 "calc wrapper: vmean of score" 23.29 25.21)))
;;
;; Each result is (NROWS TIER NAME BEST-MS MEAN-MS). Runs are matched
;; by NAME and NROWS, so a renamed case starts a new row.
;;
;; `datagrid-bench-batch' appends a run when DATAGRID_BENCH_RECORD
;; names the file. `datagrid-bench-history-table' turns the file into
;; an Org table, which a source block in results.org shows.
;;
;; Timings from different machines cannot be compared, so a table
;; shows one machine's runs. The machine is the CPU model unless
;; DATAGRID_BENCH_MACHINE names it. Set that variable when two
;; machines share a CPU model, or when /proc/cpuinfo is missing, as on
;; macOS and Windows.
;;
;; Timings from different days can differ because the machine runs
;; faster or slower, even for code that did not change. Compare a
;; changed case with unchanged cases from the same run before reading
;; a ratio as a speedup.

;;; Code:
(require 'cl-lib)


;;;; Reading and writing

(defun datagrid-bench-history-read (file)
  "Return the runs recorded in FILE, oldest first.
Return nil when FILE does not exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((runs nil))
        (condition-case nil
            (while t
              (push (read (current-buffer)) runs))
          (end-of-file nil))
        (nreverse runs)))))

(defun datagrid-bench-history--format (run)
  "Return RUN as text, with one key or result per line.
Keys with a nil value are left out."
  (concat
   "("
   (string-join (cl-loop for (key value) on run by #'cddr
                         unless (or (eq key :results) (null value))
                         collect (format "%S %S" key value))
                "\n ")
   "\n :results\n ("
   (mapconcat #'prin1-to-string (plist-get run :results) "\n  ")
   "))\n"))

(defun datagrid-bench-history-append (file run)
  "Append RUN to the history FILE.
RUN is a plist as described in the commentary of
datagrid-bench-history.el. Create FILE when it does not exist."
  (with-temp-buffer
    (unless (file-exists-p file)
      (insert ";; -*- mode: lisp-data -*-\n"
              ";; datagrid benchmark runs, oldest first."
              " See datagrid-bench-history.el.\n"))
    (insert "\n" (datagrid-bench-history--format run))
    (write-region nil nil file 'append)))


;;;; Comparing runs

(defun datagrid-bench-history--case-keys (runs nrows)
  "Return the (TIER NAME) pairs in RUNS at NROWS rows.
Cases in the newest run come first, in its order. Cases that only
older runs have follow, newest run first."
  (let ((keys nil))
    (dolist (run (reverse runs))
      (dolist (result (plist-get run :results))
        (when (eql (car result) nrows)
          (let ((key (list (nth 1 result) (nth 2 result))))
            (unless (member key keys)
              (push key keys))))))
    (nreverse keys)))

(defun datagrid-bench-history-table (file nrows &optional recent machine)
  "Return an Org table that compares the runs in FILE at NROWS rows.
Only runs from MACHINE with results at NROWS are compared. MACHINE is
compared with each run's :machine, and it defaults to the machine of
the newest run in FILE. Times from different machines are not
comparable, so one table never mixes them.

The first time column is the oldest run compared, and the RECENT
newest runs follow. RECENT defaults to 3. Times are best of the run's
repeats, in ms.

When two or more runs are shown, the last column is the speedup: the
case's oldest time divided by its newest, from the runs shown that
have the case. 2.0 means the case takes half as long, and below 1.0
means it got slower. A case missing from a run is blank in that run's
column. The speedup is blank when fewer than two runs have the case.

The table is a list of rows with a header and `hline', as a source
block with \":results table\" expects."
  (let* ((all (datagrid-bench-history-read file))
         (machine (or machine (plist-get (car (last all)) :machine)))
         (runs (cl-remove-if-not
                (lambda (run)
                  (and (equal (plist-get run :machine) machine)
                       (cl-find nrows (plist-get run :results) :key #'car)))
                all))
         (recent (or recent 3))
         (shown (if (> (length runs) (1+ recent))
                    (cons (car runs) (last runs recent))
                  runs))
         (speedup (> (length shown) 1)))
    (append
     (list (append '("Tier" "Case")
                   (cl-loop for run in shown
                            collect (format "%s %s"
                                            (plist-get run :date)
                                            (plist-get run :commit)))
                   (when speedup '("Speedup")))
           'hline)
     (cl-loop
      for (tier name) in (datagrid-bench-history--case-keys shown nrows)
      for times = (cl-loop
                   for run in shown
                   collect (nth 3 (cl-find-if
                                   (lambda (r)
                                     (and (eql (car r) nrows)
                                          (equal (nth 2 r) name)))
                                   (plist-get run :results))))
      ;; Compare the case's oldest and newest times, skipping runs
      ;; that left it out, so a partial run does not blank the speedup.
      for present = (remq nil times)
      for old = (car present)
      for new = (car (last present))
      collect (append (list (format "T%d" tier) name)
                      (cl-loop for time in times collect (or time ""))
                      (when speedup
                        (list (if (and (cdr present) (> new 0))
                                  (/ (round (* 100 (/ old new))) 100.0)
                                ""))))))))

(provide 'datagrid-bench-history)
;;; datagrid-bench-history.el ends here