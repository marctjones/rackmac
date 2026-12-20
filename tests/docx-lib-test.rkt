#lang racket/base
;; ext/word/docx-lib.rkt: in a checkout, the rackmac-docx it re-exports is the sibling directory's main file,
;; required by a relative path, never the installed `rackmac-docx` collection (which it falls back to only
;; when no sibling is found). The lookup walks up from the file's own directory, so this holds wherever the
;; file sits (rackmac/ before Word's move, rackmac/ext/word/ after it).
(require rackunit racket/runtime-path racket/string
         (only-in "../rackmac/ext/word/docx-lib.rkt"))   ; declared and compiled here, so module->imports can read it

(define-runtime-path docx-lib-module "../rackmac/ext/word/docx-lib.rkt")
(define-runtime-path sibling-main "../rackmac-docx/main.rkt")

;; The imports of docx-lib.rkt at phase 0, as (cons name-as-written resolved-path).
(define (phase-0-imports)
  (define here (module-path-index-join docx-lib-module #f))
  (for*/list ([phase+mpis (in-list (module->imports docx-lib-module))]
              #:when (eqv? (car phase+mpis) 0)
              [mpi (in-list (cdr phase+mpis))])
    (define-values (name _base) (module-path-index-split mpi))
    (define resolved (resolved-module-path-name (module-path-index-resolve (module-path-index-join name here))))
    (cons name resolved)))

(test-case "docx-lib.rkt requires the sibling rackmac-docx by relative path, not the collection"
  (define docx-imports
    (filter (lambda (i) (let ([n (car i)]) (or (eq? n 'rackmac-docx)
                                               (and (string? n) (string-suffix? n "rackmac-docx/main.rkt")))))
            (phase-0-imports)))
  (check-equal? (length docx-imports) 1 "exactly one rackmac-docx import")
  (define name (car (car docx-imports)))
  (check-pred string? name "a relative path, not the installed collection")
  (check-true (regexp-match? #rx"^(\\.\\./)+rackmac-docx/main\\.rkt$" name) name)
  (check-equal? (cdr (car docx-imports)) (simplify-path sibling-main) "the checkout's sibling file"))
