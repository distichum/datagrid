;;; datagrid-io-test.el --- ERT tests for datagrid-io.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Joshua Lambert

;;; Code:
(require 'ert)
(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(require 'datagrid-test-helpers)


;;;; CSV readers

;; These need csv-mode or pcsv and are skipped when it is missing.

(declare-function csv-mode "csv-mode")

(defmacro datagrid-test-with-csv-buffer (text &rest body)
  "Run BODY in a temporary `csv-mode' buffer holding TEXT."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (csv-mode)
     ,@body))

(defmacro datagrid-test-with-csv-file (var text &rest body)
  "Run BODY with VAR bound to a temporary CSV file holding TEXT."
  (declare (indent 2))
  `(let ((,var (make-temp-file "datagrid-test" nil ".csv" ,text)))
     (unwind-protect (progn ,@body)
       (delete-file ,var))))

(defmacro datagrid-test-with-bytes-file (var bytes &rest body)
  "Run BODY with VAR bound to a temporary file holding BYTES unchanged.
BYTES is a unibyte string, so a test can write a byte order mark or a
file in any coding."
  (declare (indent 2))
  `(let ((,var (let ((coding-system-for-write 'no-conversion))
                 (make-temp-file "datagrid-test" nil ".csv" ,bytes))))
     (unwind-protect (progn ,@body)
       (delete-file ,var))))

(defmacro datagrid-test-each-parser (parser &rest body)
  "Run BODY once for each installed CSV parser, with PARSER bound to it.
Skip the test when neither csv-mode nor pcsv is installed."
  (declare (indent 1))
  `(progn
     (skip-unless (or (locate-library "csv-mode") (locate-library "pcsv")))
     (dolist (,parser '(csv-mode pcsv))
       (when (require ,parser nil t)
         ,@body))))

(ert-deftest datagrid-test-from-csv-buffer-with-headings ()
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-csv-buffer "a,b\n1,2\n3,4\n"
    (let ((dg (datagrid-from-csv-buffer (current-buffer) t)))
      (should (equal (datagrid-get-headings dg) ["a" "b"]))
      (should (equal (datagrid-to-alist dg) '(("1" "3") ("2" "4")))))))

(ert-deftest datagrid-test-from-csv-buffer-without-headings ()
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-csv-buffer "a,b\n1,2\n"
    (let ((dg (datagrid-from-csv-buffer (current-buffer))))
      (should (equal (datagrid-get-headings dg) [nil nil]))
      (should (equal (datagrid-to-alist dg) '(("a" "1") ("b" "2")))))))

(ert-deftest datagrid-test-from-csv-buffer-pads-short-rows ()
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-csv-buffer "a,b,c\n1,2,3\n4\n"
    (let ((dg (datagrid-from-csv-buffer (current-buffer) t)))
      (should (equal (datagrid-to-alist dg t)
                     '(("a" "1" "4") ("b" "2" nil) ("c" "3" nil)))))))

(ert-deftest datagrid-test-from-csv-buffer-quoted-fields ()
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-csv-buffer "name,note\nx,\"a, b\"\n"
    (should (equal (datagrid-pull (datagrid-from-csv-buffer (current-buffer) t)
                                  "note")
                   ["a, b"]))))

(ert-deftest datagrid-test-from-csv-buffer-empty ()
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-csv-buffer ""
    (let ((dg (datagrid-from-csv-buffer (current-buffer) t)))
      (should (datagridp dg))
      (should (equal (datagrid-dimensions dg) '(0 . 0))))))

(ert-deftest datagrid-test-from-csv-buffer-long-row-errors ()
  ;; The error names the first row that is too long.
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-csv-buffer "a,b\n1,2\n3,4,5\n6,7,8,9\n"
    (let ((err (should-error (datagrid-from-csv-buffer (current-buffer) t))))
      (should (string-match-p "row 3 has 3 fields, but the first row has 2"
                              (error-message-string err))))))

(ert-deftest datagrid-test-from-csv-buffer-long-row-without-headings ()
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-csv-buffer "1\n2,3\n"
    (should-error (datagrid-from-csv-buffer (current-buffer)))))

(ert-deftest datagrid-test-from-csv-buffer-skips-bom ()
  ;; A byte order mark left in the buffer is not part of the first
  ;; field, and a quoted first field is still unquoted.
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-csv-buffer "\uFEFF\"a\",b\n1,2\n"
    (should (equal (datagrid-get-headings
                    (datagrid-from-csv-buffer (current-buffer) t))
                   ["a" "b"]))))

(ert-deftest datagrid-test-from-csv-file-with-headings ()
  ;; CRLF line endings are accepted.
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f "a,b\r\n1,2\r\n"
      (let ((dg (datagrid-from-csv-file f t parser)))
        (should (equal (datagrid-get-headings dg) ["a" "b"]))
        (should (equal (datagrid-to-alist dg) '(("1") ("2"))))))))

(ert-deftest datagrid-test-from-csv-file-without-headings ()
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f "a,b\n1,2\n"
      (let ((dg (datagrid-from-csv-file f nil parser)))
        (should (equal (datagrid-get-headings dg) [nil nil]))
        (should (equal (datagrid-to-alist dg) '(("a" "1") ("b" "2"))))))))

(ert-deftest datagrid-test-from-csv-file-uneven-rows ()
  ;; Short rows are padded and long rows signal an error.
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f "a,b,c\n1,2,3\n4\n"
      (should (equal (datagrid-to-alist (datagrid-from-csv-file f t parser) t)
                     '(("a" "1" "4") ("b" "2" nil) ("c" "3" nil)))))
    (datagrid-test-with-csv-file f "a,b\n1,2,3\n"
      (should-error (datagrid-from-csv-file f t parser)))))

(ert-deftest datagrid-test-from-csv-file-pcsv-quoted-fields ()
  ;; A quoted field may hold a comma, a doubled quote, or a newline.
  ;; Only pcsv reads a field across lines.
  (skip-unless (require 'pcsv nil t))
  (datagrid-test-with-csv-file f
      "name,note\nx,\"a, b\"\ny,\"say \"\"hi\"\"\"\nz,\"line 1\nline 2\"\n"
    (let ((dg (datagrid-from-csv-file f t 'pcsv)))
      (should (equal (datagrid-pull dg "name") ["x" "y" "z"]))
      (should (equal (datagrid-pull dg "note")
                     ["a, b" "say \"hi\"" "line 1\nline 2"])))))

(ert-deftest datagrid-test-from-csv-file-extend-uneven-obsolete ()
  ;; The fourth argument is left out of the advertised calling
  ;; convention, so the byte-compiler warns about it, and it is
  ;; ignored.
  (should (equal (get-advertised-calling-convention
                  (symbol-function 'datagrid-from-csv-file))
                 '(file-path &optional headings parser)))
  (skip-unless (require 'pcsv nil t))
  (datagrid-test-with-csv-file f "a,b\n1,2\n3\n"
    (let ((expected '(("a" "1" "3") ("b" "2" nil))))
      (with-no-warnings
        (dolist (ext '(nil t))
          (should (equal (datagrid-to-alist
                          (datagrid-from-csv-file f t 'pcsv ext) t)
                         expected)))))))

(ert-deftest datagrid-test-from-csv-file-empty ()
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f ""
      (should (equal (datagrid-dimensions (datagrid-from-csv-file f t parser))
                     '(0 . 0))))))

(ert-deftest datagrid-test-from-csv-file-skips-bom ()
  ;; A UTF-8 byte order mark is not part of the first heading, and a
  ;; quoted first field is still unquoted.
  (datagrid-test-each-parser parser
    (datagrid-test-with-bytes-file f "\357\273\277\"a\",b\r\n1,2\r\n"
      (let ((dg (datagrid-from-csv-file f t parser)))
        (should (equal (datagrid-get-headings dg) ["a" "b"]))
        (should (equal (datagrid-to-alist dg) '(("1") ("2"))))))
    (datagrid-test-with-bytes-file f "\357\273\277"
      (should (equal (datagrid-dimensions (datagrid-from-csv-file f t parser))
                     '(0 . 0))))))

(ert-deftest datagrid-test-from-csv-file-skips-bom-forced-coding ()
  ;; The byte order mark is skipped even when the file is read as plain
  ;; UTF-8, which keeps the mark as a character.
  (skip-unless (require 'csv-mode nil t))
  (datagrid-test-with-bytes-file f "\357\273\277a,b\n1,2\n"
    (let ((coding-system-for-read 'utf-8))
      (should (equal (datagrid-get-headings (datagrid-from-csv-file f t))
                     ["a" "b"])))))

(ert-deftest datagrid-test-from-csv-file-pcsv-bom-across-blocks ()
  ;; pcsv reads a file in blocks. With a byte order mark, every block
  ;; must still decode the same as a file without one, including
  ;; multibyte text and quoted fields that cross a block boundary.
  (skip-unless (require 'pcsv nil t))
  (let* ((body (concat "id,name,note\n"
                       (cl-loop for i below 2000
                                concat (format "%d,caf\303\251%d,\"a, b\"\n"
                                               i i))))
         (large-file-warning-threshold 20000))
    (datagrid-test-with-bytes-file plain body
      (datagrid-test-with-bytes-file bom (concat "\357\273\277" body)
        (let ((want (datagrid-to-alist
                     (datagrid-from-csv-file plain t 'pcsv) t)))
          (should (equal (car (nth 1 want)) "name"))
          (should (equal (nth 1 (nth 1 want)) "café0"))
          (should (equal (datagrid-to-alist
                          (datagrid-from-csv-file bom t 'pcsv) t)
                         want)))))))

(ert-deftest datagrid-test-from-csv-file-pcsv-latin-1 ()
  ;; A file without a byte order mark keeps pcsv's own guess of its
  ;; coding, so a Latin-1 file is not read as UTF-8.
  (skip-unless (require 'pcsv nil t))
  (datagrid-test-with-bytes-file f "a,caf\351\n1,2\n"
    (should (equal (datagrid-get-headings (datagrid-from-csv-file f t 'pcsv))
                   ["a" "café"]))))

(ert-deftest datagrid-test-from-csv-file-utf-16 ()
  ;; A UTF-16 file with a byte order mark is read in either byte order.
  ;; It is larger than a pcsv block, because pcsv would split a
  ;; little-endian newline between blocks.
  (let* ((text (concat "id,name\n"
                       (cl-loop for i below 500
                                concat (format "%d,Köln%d\n" i i))))
         (large-file-warning-threshold 20000))
    (dolist (coding '(utf-16le-with-signature utf-16be-with-signature))
      (datagrid-test-with-bytes-file f (encode-coding-string text coding)
        (datagrid-test-each-parser parser
          (let ((dg (datagrid-from-csv-file f t parser)))
            (should (equal (datagrid-get-headings dg) ["id" "name"]))
            (should (equal (datagrid-dimensions dg) '(2 . 500)))
            (should (equal (aref (datagrid-pull dg "name") 499)
                           "Köln499"))))))))

(ert-deftest datagrid-test-from-tsv-file-utf-16 ()
  (datagrid-test-each-parser parser
    (datagrid-test-with-bytes-file f
        (encode-coding-string "a\tb\nx, y\tKöln\n" 'utf-16le-with-signature)
      (should (equal (datagrid-to-alist (datagrid-from-tsv-file f t parser) t)
                     '(("a" "x, y") ("b" "Köln")))))))

(ert-deftest datagrid-test-from-csv-file-pcsv-narrowed-caller ()
  ;; pcsv decodes from the start of the buffer that is current when it
  ;; is called, so a narrowed buffer must not leave text undecoded.
  (skip-unless (require 'pcsv nil t))
  (datagrid-test-with-bytes-file f "a,b\nx,K\303\266ln\n"
    (with-temp-buffer
      (insert (make-string 40 ?x))
      (narrow-to-region 21 41)
      (should (equal (datagrid-pull (datagrid-from-csv-file f t 'pcsv) "b")
                     ["Köln"])))))


;;;; datagrid-from-tsv-file

(ert-deftest datagrid-test-from-tsv-file-with-headings ()
  ;; A comma is data, an empty field is kept, and CRLF is accepted.
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f "a\tb\tc\r\n1\tx, y\t3\r\n4\t\t6\r\n"
      (should (equal (datagrid-to-alist (datagrid-from-tsv-file f t parser) t)
                     '(("a" "1" "4") ("b" "x, y" "") ("c" "3" "6")))))))

(ert-deftest datagrid-test-from-tsv-file-skips-bom ()
  (datagrid-test-each-parser parser
    (datagrid-test-with-bytes-file f "\357\273\277a\tb\n1\t2\n"
      (should (equal (datagrid-get-headings
                      (datagrid-from-tsv-file f t parser))
                     ["a" "b"])))))

(ert-deftest datagrid-test-from-tsv-file-without-headings ()
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f "a\tb\n1\t2\n"
      (let ((dg (datagrid-from-tsv-file f nil parser)))
        (should (equal (datagrid-get-headings dg) [nil nil]))
        (should (equal (datagrid-to-alist dg) '(("a" "1") ("b" "2"))))))))

(ert-deftest datagrid-test-from-tsv-file-quoted-tab ()
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f "a\tb\n\"1\t2\"\t3\n"
      (should (equal (datagrid-to-alist (datagrid-from-tsv-file f t parser) t)
                     '(("a" "1\t2") ("b" "3")))))))

(ert-deftest datagrid-test-from-tsv-file-uneven-rows ()
  ;; Short rows are padded and long rows signal an error.
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f "a\tb\n1\n"
      (should (equal (datagrid-to-alist (datagrid-from-tsv-file f t parser) t)
                     '(("a" "1") ("b" nil)))))
    (datagrid-test-with-csv-file f "a\tb\n1\t2\t3\n"
      (should-error (datagrid-from-tsv-file f t parser)))))

(ert-deftest datagrid-test-from-tsv-file-empty ()
  (datagrid-test-each-parser parser
    (datagrid-test-with-csv-file f ""
      (should (equal (datagrid-dimensions (datagrid-from-tsv-file f t parser))
                     '(0 . 0))))))

(ert-deftest datagrid-test-from-tsv-file-csv-still-uses-comma ()
  ;; Reading a TSV file does not change the separator for CSV files.
  (skip-unless (require 'pcsv nil t))
  (datagrid-test-with-csv-file f "a\tb\n1\t2\n"
    (datagrid-from-tsv-file f t 'pcsv))
  (datagrid-test-with-csv-file f "a,b\n1,x\ty\n"
    (should (equal (datagrid-to-alist (datagrid-from-csv-file f t 'pcsv) t)
                   '(("a" "1") ("b" "x\ty"))))))

(ert-deftest datagrid-test-from-tsv-file-unknown-parser ()
  (datagrid-test-with-csv-file f "a\tb\n"
    (should-error (datagrid-from-tsv-file f t 'no-such-parser))))


;;;; datagrid-from-fixed-width-file

(defmacro datagrid-test-with-fwf-file (var text &rest body)
  "Bind VAR to a temporary file holding TEXT, run BODY, then delete it."
  (declare (indent 2))
  `(let ((,var (make-temp-file "datagrid-test" nil ".txt" ,text)))
     (unwind-protect (progn ,@body)
       (delete-file ,var))))

(ert-deftest datagrid-test-from-fixed-width-file-fields ()
  ;; Columns 3-4 and 9 are not in the spec and are skipped. Values are
  ;; trimmed, and a blank field is an empty string.
  (datagrid-test-with-fwf-file f "20  0112 x\n 5     8 Ry\n"
    (let ((dg (datagrid-from-fixed-width-file
               f '(("state" 1 2) ("month" 5 6) ("n" 7 8) ("tag" 10 11)))))
      (should (equal (datagrid-get-headings dg)
                     ["state" "month" "n" "tag"]))
      (should (equal (datagrid-to-alist dg)
                     '(("20" "5") ("01" "") ("12" "8") ("x" "Ry")))))))

(ert-deftest datagrid-test-from-fixed-width-file-spec-order ()
  ;; Columns follow SPEC, not the file, and fields may overlap.
  (datagrid-test-with-fwf-file f "20250131\n"
    (should (equal (datagrid-to-alist
                    (datagrid-from-fixed-width-file
                     f '(("day" 7 8) ("year" 1 4) ("date" 1 8))))
                   '(("31") ("2025") ("20250131"))))))

(ert-deftest datagrid-test-from-fixed-width-file-short-lines ()
  ;; A line that ends inside a field gives what it has, and a line
  ;; that ends before a field gives nil. CRLF endings are not data.
  (datagrid-test-with-fwf-file f "abcdef\r\nabcd\r\nab\r\n\r\n"
    (should (equal (datagrid-to-alist
                    (datagrid-from-fixed-width-file
                     f '(("x" 1 2) ("y" 3 4) ("z" 5 6))))
                   '(("ab" "ab" "ab" nil)
                     ("cd" "cd" nil nil)
                     ("ef" nil nil nil))))))

(ert-deftest datagrid-test-from-fixed-width-file-last-line ()
  ;; A last line without a newline is still a row.
  (datagrid-test-with-fwf-file f "1\n2"
    (should (equal (datagrid-pull
                    (datagrid-from-fixed-width-file f '(("a" 1 1)))
                    "a")
                   ["1" "2"]))))

(ert-deftest datagrid-test-from-fixed-width-file-empty ()
  ;; An empty file keeps the columns of SPEC.
  (datagrid-test-with-fwf-file f ""
    (let ((dg (datagrid-from-fixed-width-file f '(("a" 1 1) ("b" 2 3)))))
      (should (equal (datagrid-dimensions dg) '(2 . 0)))
      (should (equal (datagrid-get-headings dg) ["a" "b"])))))

(ert-deftest datagrid-test-from-fixed-width-file-skips-bom ()
  ;; A byte order mark does not shift the positions on line 1, whether
  ;; decoding drops it or keeps it, and a file that holds only a mark
  ;; has no rows.
  (datagrid-test-with-bytes-file f "\357\273\277ab12\ncd34\n"
    (dolist (coding '(nil utf-8))
      (let ((coding-system-for-read coding))
        (should (equal (datagrid-to-alist
                        (datagrid-from-fixed-width-file
                         f '(("x" 1 2) ("n" 3 4))))
                       '(("ab" "cd") ("12" "34")))))))
  (datagrid-test-with-bytes-file f "\357\273\277"
    (should (equal (datagrid-dimensions
                    (datagrid-from-fixed-width-file f '(("a" 1 1))))
                   '(1 . 0)))))

(ert-deftest datagrid-test-from-fixed-width-file-bad-spec ()
  (datagrid-test-with-fwf-file f "abc\n"
    (should-error (datagrid-from-fixed-width-file f nil))
    (dolist (entry '(("a" 0 1) ("a" 3 2) ("a" 1) (a 1 2) ("a" 1.0 2)))
      (let ((err (should-error (datagrid-from-fixed-width-file
                                f (list '("ok" 1 1) entry)))))
        (should (string-match-p (regexp-quote (format "%S" entry))
                                (error-message-string err)))))))


;;;; datagrid-from-xlsx-file

;; datagrid-test.xlsx has two sheets. "Notes", the first tab, holds
;; one cell, AA1. "Members" holds every kind of cell value, a missing
;; cell and row, styled empty cells past the data, and a row whose
;; cells give no reference.

(defconst datagrid-test-xlsx
  (expand-file-name "datagrid-test.xlsx"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The workbook the xlsx tests read.")

(ert-deftest datagrid-test-from-xlsx-file-values ()
  (skip-unless (and (libxml-available-p) (executable-find "unzip")))
  (should (equal (datagrid-to-alist
                  (datagrid-from-xlsx-file datagrid-test-xlsx t "Members") t)
                 '(("name" "Ann" nil nil "Cy & Di" "Eve")
                   ("visits" 34 2.5 nil nil 7)
                   ("joined" "2024-03-01" "2024-03-01 13:30:00" nil
                    "18:00:00" "1900-02-28")
                   ("member" t nil nil nil nil)
                   ("2026" "#DIV/0!" "ok" nil nil nil)))))

(ert-deftest datagrid-test-from-xlsx-file-sheet-by-position ()
  ;; The first tab is read by default, though its file is sheet2.xml.
  (skip-unless (and (libxml-available-p) (executable-find "unzip")))
  (let ((dg (datagrid-from-xlsx-file datagrid-test-xlsx)))
    (should (equal (datagrid-dimensions dg) '(27 . 1)))
    (should (equal (datagrid-get-headings dg) (make-vector 27 nil)))
    (should (equal (datagrid-pull dg 26) ["far"])))
  (should (equal (datagrid-dimensions
                  (datagrid-from-xlsx-file datagrid-test-xlsx nil 1))
                 '(5 . 6))))

(ert-deftest datagrid-test-from-xlsx-file-errors ()
  (skip-unless (and (libxml-available-p) (executable-find "unzip")))
  (dolist (sheet '("Nope" 2 -1 nope))
    (should (string-match-p "Sheets are (\"Notes\" \"Members\")"
                            (error-message-string
                             (should-error (datagrid-from-xlsx-file
                                            datagrid-test-xlsx t sheet))))))
  (should-error (datagrid-from-xlsx-file "no-such-file.xlsx")
                :type 'file-missing)
  (datagrid-test-with-csv-file f "a,b\n"
    (should-error (datagrid-from-xlsx-file f))))

(ert-deftest datagrid-test-xlsx-date ()
  (should (equal (datagrid--xlsx-date 1 nil) "1900-01-01"))
  (should (equal (datagrid--xlsx-date 61 nil) "1900-03-01"))
  (should (equal (datagrid--xlsx-date 0 t) "1904-01-01"))
  ;; The same day is 1462 days earlier in the 1904 count.
  (should (equal (datagrid--xlsx-date 43890.25 t) "2024-03-01 06:00:00")))


;;;; datagrid-from-ods-file

;; datagrid-test.ods was saved by LibreOffice Calc, and then its two
;; identical "z" rows were joined into one repeated row, as other
;; programs write them. "Notes", the first tab, holds one merged
;; cell, AA1:AB1. "Members" holds every kind of cell value, a comment,
;; a missing cell and row, and a styled column past the data, and
;; ends in a run of a million empty rows.

(defconst datagrid-test-ods
  (expand-file-name "datagrid-test.ods"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The spreadsheet the ods tests read.")

(ert-deftest datagrid-test-from-ods-file-values ()
  (skip-unless (and (libxml-available-p) (executable-find "unzip")))
  (should (equal (datagrid-to-alist
                  (datagrid-from-ods-file datagrid-test-ods t "Members") t)
                 '(("name" "Ann" nil nil "Cy   & Di" "Eve\nSmith" "z" "z")
                   ("visits" 34 2.5 nil 0.5 7 "z" "z")
                   ("joined" "2024-03-01" "2024-03-01 13:30:00" nil
                    "18:00:00" "1900-02-28" nil nil)
                   ("member" t nil nil nil nil nil nil)
                   ("2026" "#DIV/0!" "ok" nil 3.5 nil nil nil)))))

(ert-deftest datagrid-test-from-ods-file-sheet-by-position ()
  (skip-unless (and (libxml-available-p) (executable-find "unzip")))
  (let ((dg (datagrid-from-ods-file datagrid-test-ods)))
    (should (equal (datagrid-dimensions dg) '(27 . 1)))
    (should (equal (datagrid-pull dg 26) ["far"])))
  (should (equal (datagrid-dimensions
                  (datagrid-from-ods-file datagrid-test-ods nil 1))
                 '(5 . 8))))

(ert-deftest datagrid-test-from-ods-file-errors ()
  (skip-unless (and (libxml-available-p) (executable-find "unzip")))
  (dolist (sheet '("Nope" 2 -1 nope))
    (should (string-match-p "Sheets are (\"Notes\" \"Members\")"
                            (error-message-string
                             (should-error (datagrid-from-ods-file
                                            datagrid-test-ods t sheet))))))
  (should-error (datagrid-from-ods-file "no-such-file.ods")
                :type 'file-missing)
  (should (string-match-p "is not an ods spreadsheet"
                          (error-message-string
                           (should-error (datagrid-from-ods-file
                                          datagrid-test-xlsx)))))
  (datagrid-test-with-csv-file f "a,b\n"
    (should-error (datagrid-from-ods-file f))))

(ert-deftest datagrid-test-ods-date ()
  (should (equal (datagrid--ods-date "2024-03-01") "2024-03-01"))
  (should (equal (datagrid--ods-date "PT36H00M00S") "36:00:00"))
  ;; Seconds are rounded, and rounding can reach the next day.
  (should (equal (datagrid--ods-date "2024-03-01T13:29:59.9999")
                 "2024-03-01 13:30:00"))
  (should (equal (datagrid--ods-date "2024-12-31T23:59:59.6")
                 "2025-01-01 00:00:00"))
  (should (equal (datagrid--ods-date "PT00H00M01.4S") "00:00:01")))


;;;; datagrid-from-org-table

(ert-deftest datagrid-test-from-org-table-with-headings ()
  ;; The rule is dropped, and the numeric heading becomes a string that
  ;; heading lookup finds. Numeric data stays numeric.
  (let ((dg (datagrid-from-org-table
             '(("id" "status" 40) hline (1 "Available" "x") (2 "Paged" ""))
             t)))
    (should (equal (datagrid-get-headings dg) ["id" "status" "40"]))
    (should (equal (datagrid-pull dg "id") [1 2]))
    (should (equal (datagrid-pull dg "40") ["x" ""]))
    (should (equal (datagrid-col-index-by-heading dg "40") 2))))

(ert-deftest datagrid-test-from-org-table-without-headings ()
  ;; Without headings, numbers in the first row are data and stay
  ;; numbers.
  (let ((dg (datagrid-from-org-table '((1 "a") hline (2 "b")))))
    (should (equal (datagrid-get-headings dg) [nil nil]))
    (should (equal (datagrid-to-alist dg) '((1 2) ("a" "b"))))))

(ert-deftest datagrid-test-from-org-table-rows-and-rules ()
  ;; Short rows are padded. A long row is an error, counted without
  ;; the rules.
  (should (equal (datagrid-to-alist
                  (datagrid-from-org-table '(("a" "b") hline (1)) t) t)
                 '(("a" 1) ("b" nil))))
  (let ((err (should-error (datagrid-from-org-table
                            '(("a") hline (1) (2 3)) t))))
    (should (string-match-p "Row 3 has 2 fields, but the first row has 1"
                            (error-message-string err)))))

(ert-deftest datagrid-test-from-rows-renames-repeated-headings ()
  (cl-loop for (in out) in '((("a" "a" "a") ["a" "a_2" "a_3"])
                             ;; A rename never takes another column's heading.
                             (("a" "a" "a_2") ["a" "a_3" "a_2"])
                             (("" "a" "" nil) ["" "a" "" nil]))
           do (should (equal (datagrid-get-headings
                              (datagrid--from-rows (list in) t))
                             out)))
  ;; Numeric headings are strings by the time they are compared.
  (should (equal (datagrid-to-alist
                  (datagrid-from-org-table '((40 "40") (1 2)) t) t)
                 '(("40" 1) ("40_2" 2))))
  ;; Without headings, the first row is data.
  (should (equal (datagrid-to-alist (datagrid--from-rows '(("a" "a")) nil))
                 '(("a") ("a")))))

(ert-deftest datagrid-test-from-org-table-empty ()
  (dolist (table '(nil (hline)))
    (dolist (headings '(nil t))
      (should (equal (datagrid-dimensions
                      (datagrid-from-org-table table headings))
                     '(0 . 0))))))

(defvar datagrid--test-babel-result nil
  "The datagrid built inside the Org Babel block of a test.")

(ert-deftest datagrid-test-from-org-table-babel ()
  ;; What Org Babel passes with :colnames no reads as expected. Babel
  ;; prints a block's value, so the block stores the datagrid instead.
  (skip-unless (require 'ob-emacs-lisp nil t))
  (setq datagrid--test-babel-result nil)
  (with-temp-buffer
    (insert "#+name: tbl\n"
            "| id | 40 |\n|----+----|\n|  1 | x  |\n|  2 |    |\n\n"
            "#+begin_src emacs-lisp :var tbl=tbl :colnames no\n"
            "  (setq datagrid--test-babel-result\n"
            "        (datagrid-from-org-table tbl t))\n"
            "  nil\n"
            "#+end_src\n")
    (org-mode)
    (goto-char (point-min))
    (search-forward "#+begin_src")
    (let ((org-confirm-babel-evaluate nil))
      (org-babel-execute-src-block)))
  (let ((dg datagrid--test-babel-result))
    (should (equal (datagrid-get-headings dg) ["id" "40"]))
    (should (equal (datagrid-to-alist dg) '((1 2) ("x" ""))))))


;;;; datagrid-to-org-table

(defun datagrid-test-org-grid ()
  "Return a 2-column, 2-row datagrid for Org table tests."
  (datagrid-from-vectors ["a" "x" "y"] ["b" 1.2345 2]))

(ert-deftest datagrid-test-to-org-table-default-headings-and-hline ()
  (should (equal (datagrid-to-org-table (datagrid-test-org-grid))
                 '(("a" "b") hline ("x" 1.2345) ("y" 2)))))

(ert-deftest datagrid-test-to-org-table-hline-nil ()
  (should (equal (datagrid-to-org-table (datagrid-test-org-grid) :hline nil)
                 '(("a" "b") ("x" 1.2345) ("y" 2)))))

(ert-deftest datagrid-test-to-org-table-headings-nil ()
  (should (equal (datagrid-to-org-table (datagrid-test-org-grid) :headings nil)
                 '(("x" 1.2345) ("y" 2)))))

(ert-deftest datagrid-test-to-org-table-hline-ignored-without-headings ()
  (should (equal (datagrid-to-org-table (datagrid-test-org-grid)
                                        :headings nil :hline t)
                 '(("x" 1.2345) ("y" 2)))))

(ert-deftest datagrid-test-to-org-table-digits-rounds-floats-only ()
  (should (equal (datagrid-to-org-table (datagrid-test-org-grid) :digits 2)
                 '(("a" "b") hline ("x" 1.23) ("y" 2))))
  (should (equal (cadr (nth 2 (datagrid-to-org-table
                               (datagrid-test-org-grid) :digits 0)))
                 1)))

(ert-deftest datagrid-test-to-org-table-nil-becomes-empty ()
  (let ((dg (datagrid-from-vectors ["a" nil 1])))
    (should (equal (datagrid-to-org-table dg)
                   '(("a") hline ("") (1))))))

(ert-deftest datagrid-test-to-org-table-escapes-bar-and-line-break ()
  (let ((dg (datagrid-from-vectors ["a|b" "c|d" "e\nf\r\ng\rh"])))
    (should (equal (datagrid-to-org-table dg)
                   '(("a\\vert{}b") hline ("c\\vert{}d") ("e f g h"))))))

(ert-deftest datagrid-test-to-org-table-no-rows ()
  (let ((dg (datagrid-from-vectors ["a"])))
    (should (equal (datagrid-to-org-table dg) '(("a") hline)))))

(defun datagrid-test-money-grid ()
  "Return a datagrid with a string, a count, and two money columns."
  (datagrid-from-vectors ["code" "01" "22" nil]
                         ["n" 3 1 2]
                         ["cost" 100.5 0 -3]
                         ["price" 1.005 nil 2.25]))

(ert-deftest datagrid-test-to-org-table-format-string-pads-all-numbers ()
  ;; Integers are formatted too. Strings, nil, and headings are not.
  (should (equal (datagrid-to-org-table (datagrid-test-money-grid)
                                        :format "%.2f")
                 '(("code" "n" "cost" "price") hline
                   ("01" "3.00" "100.50" "1.00")
                   ("22" "1.00" "0.00" "")
                   ("" "2.00" "-3.00" "2.25")))))

(ert-deftest datagrid-test-to-org-table-format-function-sees-numbers-only ()
  (let ((seen nil))
    (datagrid-to-org-table (datagrid-test-money-grid)
                           :format (lambda (x) (push x seen) x))
    (should (cl-every #'numberp seen))
    (should (= (length seen) 8))))

(ert-deftest datagrid-test-to-org-table-format-function-symbol ()
  (should (equal (datagrid-to-org-table (datagrid-test-org-grid)
                                        :format #'number-to-string
                                        :headings nil)
                 '(("x" "1.2345") ("y" "2")))))

(ert-deftest datagrid-test-to-org-table-format-alist-per-column ()
  ;; Columns not named are left as they are.
  (should (equal (datagrid-to-org-table
                  (datagrid-test-money-grid)
                  :headings nil
                  :format '(("n" . "%d") (("cost" 3) . "%.2f")))
                 '(("01" "3" "100.50" "1.00")
                   ("22" "1" "0.00" "")
                   ("" "2" "-3.00" "2.25"))))
  (should (equal (datagrid-to-org-table (datagrid-test-money-grid)
                                        :headings nil
                                        :format '(("cost" . "%.1f")))
                 '(("01" 3 "100.5" 1.005)
                   ("22" 1 "0.0" "")
                   ("" 2 "-3.0" 2.25)))))

(ert-deftest datagrid-test-to-org-table-format-alist-function ()
  (should (equal (cadr (datagrid-to-org-table
                        (datagrid-test-org-grid)
                        :headings nil
                        :format `(("b" . ,(lambda (x) (* 10 x))))))
                 '("y" 20))))

(ert-deftest datagrid-test-to-org-table-format-alist-follows-col-order ()
  (let ((dg (datagrid-select (datagrid-test-money-grid) "cost" "n")))
    (should (equal (car (datagrid-to-org-table dg :headings nil
                                               :format '((1 . "%03d"))))
                   '(100.5 "003")))))

(ert-deftest datagrid-test-to-org-table-format-escapes-vertical-bar ()
  (should (equal (cadr (datagrid-to-org-table
                        (datagrid-test-org-grid)
                        :headings nil
                        :format (lambda (x) (format "%s|" x))))
                 '("y" "2\\vert{}"))))

(ert-deftest datagrid-test-to-org-table-format-with-digits-errors ()
  (should-error (datagrid-to-org-table (datagrid-test-org-grid)
                                       :digits 2 :format "%.2f")))

(ert-deftest datagrid-test-to-org-table-format-bad-values-error ()
  (let ((dg (datagrid-test-money-grid)))
    ;; Not a string, function, or alist.
    (should-error (datagrid-to-org-table dg :format 5))
    ;; An entry that is not a cons, or whose FMT is not usable.
    (should-error (datagrid-to-org-table dg :format '("n")))
    (should-error (datagrid-to-org-table dg :format '(("n" . 5))))
    ;; A column that is not there.
    (should-error (datagrid-to-org-table dg :format '(("nope" . "%d"))))
    (should-error (datagrid-to-org-table dg :format '((9 . "%d"))))
    ;; The same column twice, even under two refs.
    (should-error (datagrid-to-org-table
                   dg :format '(("n" . "%d") (1 . "%.2f"))))))

(ert-deftest datagrid-test-to-org-table-format-no-rows ()
  (let ((dg (datagrid-from-vectors ["a"])))
    (should (equal (datagrid-to-org-table dg :format "%.2f")
                   '(("a") hline)))))

(ert-deftest datagrid-test-to-org-table-footer-label-and-defaults ()
  ;; Every all-number column is summed, nils skipped. The label goes
  ;; in the first column that is not summed.
  (should (equal (datagrid-to-org-table (datagrid-test-money-grid)
                                        :footer "Total")
                 '(("code" "n" "cost" "price") hline
                   ("01" 3 100.5 1.005)
                   ("22" 1 0 "")
                   ("" 2 -3 2.25)
                   hline
                   ("Total" 6 97.5 3.255)))))

(ert-deftest datagrid-test-to-org-table-footer-does-not-change-datagrid ()
  (let ((dg (datagrid-test-money-grid)))
    (datagrid-to-org-table dg :footer "Total")
    (should (equal (datagrid-dimensions dg) '(4 . 3)))))

(ert-deftest datagrid-test-to-org-table-footer-uses-format ()
  (should (equal (last (datagrid-to-org-table
                        (datagrid-test-money-grid)
                        :footer "Total"
                        :format '(("n" . "%d") (("cost" "price") . "%.2f")))
                       2)
                 '(hline ("Total" "6" "97.50" "3.25")))))

(ert-deftest datagrid-test-to-org-table-footer-uses-digits ()
  (should (equal (car (last (datagrid-to-org-table (datagrid-test-money-grid)
                                                   :footer "T" :digits 1)))
                 '("T" 6 97.5 3.3))))

(ert-deftest datagrid-test-to-org-table-footer-plist ()
  (should (equal (car (last (datagrid-to-org-table
                             (datagrid-test-money-grid)
                             :footer '(:label "Top" :fn max
                                              :cols ("cost" 1)))))
                 '("Top" 3 100.5 ""))))

(ert-deftest datagrid-test-to-org-table-footer-plist-without-label ()
  (should (equal (car (last (datagrid-to-org-table
                             (datagrid-test-money-grid)
                             :footer '(:fn min))))
                 '("" 1 -3 1.005))))

(ert-deftest datagrid-test-to-org-table-footer-explicit-cols-only ()
  ;; With :cols, other number columns are left empty.
  (should (equal (car (last (datagrid-to-org-table
                             (datagrid-test-money-grid)
                             :footer '(:label "Total" :cols ("n")))))
                 '("Total" 6 "" ""))))

(ert-deftest datagrid-test-to-org-table-footer-label-skips-summed-cols ()
  ;; The first column is summed, so the label goes in the second.
  (let ((dg (datagrid-select (datagrid-test-money-grid) "n" "code" "cost")))
    (should (equal (car (last (datagrid-to-org-table dg :footer "Total")))
                   '(6 "Total" 97.5)))))

(ert-deftest datagrid-test-to-org-table-footer-follows-row-and-col-order ()
  (let ((dg (thread-first (datagrid-test-money-grid)
                          (datagrid-filter (lambda (n) (> n 1)) "n")
                          (datagrid-select "cost" "code"))))
    (should (equal (car (last (datagrid-to-org-table dg :footer "Total")))
                   '(97.5 "Total")))))

(ert-deftest datagrid-test-to-org-table-footer-without-headings ()
  (should (equal (datagrid-to-org-table (datagrid-test-org-grid)
                                        :headings nil :footer "Total")
                 `(("x" 1.2345) ("y" 2) hline ("Total" ,(+ 1.2345 2))))))

(ert-deftest datagrid-test-to-org-table-footer-hline-nil ()
  ;; HLINE controls only the rule under the headings.
  (should (equal (datagrid-to-org-table (datagrid-test-org-grid)
                                        :hline nil :footer "Total")
                 `(("a" "b") ("x" 1.2345) ("y" 2) hline
                   ("Total" ,(+ 1.2345 2))))))

(ert-deftest datagrid-test-to-org-table-footer-no-rows ()
  ;; No doubled rule under the headings. An empty sum is 0, but a
  ;; column with no numbers is not summed by default.
  (let ((dg (datagrid-from-vectors ["a"] ["b"])))
    (should (equal (datagrid-to-org-table dg :footer "Total")
                   '(("a" "b") hline ("Total" ""))))
    (should (equal (datagrid-to-org-table
                    dg :footer '(:label "Total" :cols ("b")))
                   '(("a" "b") hline ("Total" 0))))
    (should (equal (datagrid-to-org-table
                    dg :headings nil :footer '(:label "Total" :cols ("b")))
                   '(("Total" 0))))))

(ert-deftest datagrid-test-to-org-table-footer-all-nil-column ()
  ;; A column of nils only is not a number column. Asked for, its
  ;; sum is 0, and max gives an empty cell.
  (let ((dg (datagrid-from-vectors ["a" "x" "y"] ["b" nil nil])))
    (should (equal (car (last (datagrid-to-org-table dg :footer "T")))
                   '("T" "")))
    (should (equal (car (last (datagrid-to-org-table
                               dg :footer '(:label "T" :cols ("b")))))
                   '("T" 0)))
    (should (equal (car (last (datagrid-to-org-table
                               dg :footer '(:label "T" :fn max
                                                   :cols ("b")))))
                   '("T" "")))))

(ert-deftest datagrid-test-to-org-table-footer-errors ()
  (let ((dg (datagrid-test-money-grid)))
    ;; Not a string or a plist.
    (should-error (datagrid-to-org-table dg :footer 5))
    (should-error (datagrid-to-org-table dg :footer '("Total")))
    ;; Unknown keyword, or FN not a function.
    (should-error (datagrid-to-org-table dg :footer '(:lable "Total")))
    (should-error (datagrid-to-org-table dg :footer '(:fn 5)))
    ;; A column that is not there.
    (should-error (datagrid-to-org-table dg :footer '(:cols ("nope"))))
    (should-error (datagrid-to-org-table dg :footer '(:cols (9))))
    ;; No column left for the label.
    (should-error (datagrid-to-org-table
                   (datagrid-select dg "n" "cost") :footer "Total"))))


;;;; datagrid-to-vtable

(ert-deftest datagrid-test-to-vtable-keeps-existing-buffer ()
  (skip-unless (locate-library "vtable"))
  (let (new)
    (with-temp-buffer
      (insert "my notes")
      (save-window-excursion
        (setq new (datagrid-to-vtable (datagrid-test-simple)
                                      (buffer-name) t)))
      (unwind-protect
          (progn
            (should-not (eq new (current-buffer)))
            (should (equal (buffer-string) "my notes"))
            (should (string-search "Alice" (with-current-buffer new
                                             (buffer-string)))))
        (kill-buffer new)))))

(ert-deftest datagrid-test-to-vtable ()
  ;; Regression: `make-vtable' is not autoloaded, so this failed unless
  ;; vtable was already loaded.
  (skip-unless (locate-library "vtable"))
  (let ((name (generate-new-buffer-name " *datagrid-vtable-test*")))
    (unwind-protect
        (progn
          (datagrid-to-vtable (datagrid-test-simple) name t)
          (with-current-buffer name
            (should (string-match-p "Alice" (buffer-string)))))
      (when (get-buffer name) (kill-buffer name)))))


(provide 'datagrid-io-test)
;;; datagrid-io-test.el ends here
