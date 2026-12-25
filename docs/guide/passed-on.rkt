#lang racket/base
;; The names of Rally's that a library passes on to parts, as a block of a page. They are read from the library when the page is built,
;; so that none is missing.
(require racket/contract/base racket/list racket/runtime-path scribble/base (only-in scribble/core block?)
         (only-in "../../rackmac-elements/editor.rkt") (only-in "../../rackmac-elements/elements.rkt"))
(provide (contract-out
          [passed-on (-> string? string? block?)]          ; the library's name, and its file from this folder
          [names-of (-> string? (listof symbol?))]))       ; a file from this folder

(define-runtime-path here ".")
(define (names-of file)
  (define-values (variables syntaxes) (module->exports (simplify-path (build-path here file))))
  (sort (remove-duplicates (for*/list ([group (in-list (append variables syntaxes))] #:when (eqv? (car group) 0) [e (in-list (cdr group))]) (car e))) symbol<?))
(define (passed-on library file)
  (nested (bold library) (linebreak) (add-between (map (lambda (n) (tt (symbol->string n))) (names-of file)) " ")))
