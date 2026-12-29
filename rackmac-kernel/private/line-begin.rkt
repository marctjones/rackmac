#lang racket/base
;; What stands round the text of a part that is not one of Rackmac's own, so that an error while it runs names its line (line-marks.rkt). It marks the lines while the module is
;; expanded, so that compiling it expands it once more at the most, and in the same module: each new expansion of a module runs again what the macros of all the libraries
;; under it need, which takes longer than the part's own text. It grants nothing: what a mark is put round keeps the inspector that it was read under.
(require (for-syntax racket/base "line-marks.rkt") (only-in "live.rkt"))
(provide module-begin-with-lines tried-with-lines)

(define-syntax (module-begin-with-lines stx)
  (syntax-case stx ()
    [(_ form ...) (mark-lines (local-expand #'(#%plain-module-begin form ...) 'module-begin '()) file-of-part)]))
;; The same round one form that is run in a part that goes on (trying.rkt). What the form's contracts lift out of it comes before it.
(define-syntax (tried-with-lines stx)
  (syntax-case stx ()
    [(_ form) (mark-lines (local-expand/capture-lifts #'form 'top-level '()) file-of-part)]))
;; The source of what was read from a file of the part's, also from one with changed definitions, is the file's name. What a macro of the language brought has a path.
(define-for-syntax (file-of-part source) (and (string? source) source))
