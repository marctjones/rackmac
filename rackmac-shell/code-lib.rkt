#lang racket/base
;; `(require rackmac/code)` in a part: the language of a file's name, the spans of a program's text, how a line is indented,
;; and the bracket that belongs to another. It reads a string and gives data. It does not touch the window.
(require "../rackmac-code/languages.rkt" "../rackmac-code/indent.rkt" "../rackmac-code/brackets.rkt" "late.rkt")
(require-late "../rackmac-code/main.rkt" code-spans)
(provide code-spans (except-out (all-from-out "../rackmac-code/languages.rkt" "../rackmac-code/indent.rkt" "../rackmac-code/brackets.rkt") language/c))
