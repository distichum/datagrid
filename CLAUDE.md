# CLAUDE.md

## File header (line 1)
`;;; pkg-name.el --- Short noun phrase  -*- lexical-binding: t -*-`
`lexical-binding: t` is mandatory. Description is a noun phrase, no period.

## Line length
Hard limit: 79 characters — code, comments, docstrings, no exceptions.
Break long strings with concatenation or a variable.

## File layout (in order)
1. Header  2. Copyright + license  3. `;;; Commentary:`
4. `;;; Code:`  5. `require`s  6. `defgroup`/`defcustom`
7. `defvar`/`defconst`  8. functions/macros  9. mode definitions
10. `;;; pkg-name.el ends here`  — final line, no trailing newline.

## Naming
- Public: `pkg-symbol`  Internal: `pkg--symbol`
- Predicates end in `-p`. Boolean options docstring: "Non-nil means…"

## Docstrings
Required on every `defun`, `defmacro`, `defvar`, `defcustom`, `defconst`.
- First line: complete sentence, capital, period, ≤79 chars standalone.
- Functions and macros: imperative first line. "Return FOO." not
  "Returns FOO." or "This function returns FOO."
- Variables and constants: first line says what the value means, e.g.
  "Number of rows shown when a datagrid is printed."
- Args in ALL-CAPS. Cross-refs as `` `symbol' ``.
- Continuation lines are flush-left (column 0), not indented.
- Blank line before any paragraph after the first.
- Use full sentences.

## defcustom
`:type`, `:group`, and `:package-version '(pkg . "VERSION")` are mandatory.

## testing
When you create .elc files, delete them when done testing.

## Comments
`;;;;` section header (flush left) · `;;;` file sections · `;;` code
explanation · `;` end-of-line (two spaces before)

## Never
- Tabs; spaces only.
- `advice-add` without a `;;` comment stating what is advised and why.
- Commented-out code in committed files.
- Free variable references; `defvar` everything used across functions.

## Other - Prefer cl-loop to mapcar/lambda, dolist, while, and other looping structures when it is about the same length.