# AGENTS.md

Datagrid creates and manipulates tables in Emacs Lisp. It is for small
to medium sized data sets.

## Shared rules
Everything from here down is the same in all of my packages. A rule
above this heading overrides it.

## Writing style
These rules apply to all prose: READMEs, docstrings, comments, commit
messages, and replies.

- Do not break up sentences or paragraphs with semicolons, em dashes, or
  similar joining punctuation. Use a comma, or end the sentence with a
  period and start a new one.
- Never use em dashes.
- Do not use sentence fragments in the prose of READMEs and Org files.
- In code documentation written as incomplete sentences (labels, list
  items, table cells), colons are fine.

## Changing files
Ask before changing a file outside the current project.

## Emacs Lisp rules
PREFIX is the package name.

### Line length
Hard limit: 79 characters for code, comments and docstrings. Break long
strings with concatenation or a variable.

These have no limit:
- The first line of a file
- URLs and other hard-to-break literals
- Text, templates and data, such as Org files, SQL and test fixtures

### File layout
1. Header: `;;; FILE.el --- Noun phrase  -*- lexical-binding: t -*-`,
   with no period after the noun phrase
2. Copyright and license (GPL)
3. `;;; Commentary:`
4. `;;; Code:`
5. `require`s
6. `defgroup` and `defcustom`
7. `defvar` and `defconst`
8. Functions and macros
9. Mode definitions
10. `;;; FILE.el ends here`, the last line

Leave one empty line between functions, and between a function and a
heading.

### Naming
- Public symbols start with `PREFIX-`.
- Private symbols start with `PREFIX--`, never `PREFIX-FILE--`. No other
  symbol has two dashes in its name.
- Predicates end in `-p`.

### Docstrings
- Required on every function, macro, variable, constant and option.
- Complete sentences. The first line stands alone and is at most 74
  characters.
- For functions and macros, the first line is in the imperative mood:
  "Return FOO.", not "Returns FOO."
- For variables, it says what the value means. For boolean options, it
  starts with "Non-nil means".
- Arguments are in ALL CAPS. Cross-references are written `` `symbol' ``.
- Continuation lines start at column 0.

### defcustom
`:type`, `:group 'PREFIX` and `:package-version '(PREFIX . "VERSION")`
are mandatory. VERSION is the package version that added the option or
last changed its default.

### Comments
- Use `;;;` or `;;;;` only for `outline-minor-mode` headings, `;;` to
  explain code, and `;` at the end of a line.
- Never use lines of repeated characters as dividers.
- Do not leave commented-out code.

### Code
- Prefer `cl-loop` to `mapcar` with a lambda, `dolist`, `while` and
  other looping forms when it is about the same length or shorter. Use
  its keywords (`collect`, `count`, `thereis`, `append`, `do`) rather
  than outside accumulators. Prefer `while` when editing a buffer.
- In a `let`, one space between the variable and its value.
- No blank lines inside function bodies.
- Indent with spaces, never tabs.
- Functions by default. Use `defmacro` only to control evaluation or
  syntax.
- No free variables. `defvar` everything used across functions.
- No `advice-add` without a comment that says what is advised and why.
- No helpers or abstractions for one-time use.
- No error handling or validation for cases the surrounding code rules
  out.
- Do not add docstrings, comments or annotations to code you did not
  change.
- Use `with-silent-modifications` or `inhibit-read-only` for cosmetic
  buffer changes.

### Tests
- Do not number tests or headings.
- Delete the .elc files you create when done testing.

### Org files
- No blank line between a heading and its body.
