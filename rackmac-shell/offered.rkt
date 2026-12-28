#lang racket/base
;; What the window's program offers parts beside Rally's (rackmac-elements): `(require rackmac/shell)`, `(require rackmac/docx)`, `(require rackmac/docling)`, `(require rackmac/mail)`, `(require rackmac/old-office)`, `(require rackmac/pages)`, `(require rackmac/to-read)`, `(require rackmac/days)`, `(require rackmac/characters)`,
;; `(require rackmac/pdf)`, `(require rackmac/sheets)`, `(require rackmac/pictures)`, `(require rackmac/slides)`, `(require rackmac/drawings)` and `(require rackmac/code)`. The drawing libraries take a grant. rackmac/code reads a string and rackmac/sheets gives data, and they take none. Requiring this module offers them.
;; rackmac/markdown is offered from start.rkt: its modules need the views, which require this.
(require (for-syntax racket/base) (only-in "../rackmac-kernel/window.rkt" offer-library!) (only-in "entries.rkt") (only-in "characters.rkt") (only-in "code-lib.rkt") (only-in "days.rkt") (only-in "docling.rkt") (only-in "docx.rkt") (only-in "drawings.rkt") (only-in "mail.rkt") (only-in "old-office.rkt") (only-in "pages.rkt") (only-in "pdf.rkt") (only-in "pictures.rkt") (only-in "sheets.rkt") (only-in "slides.rkt") (only-in "to-read.rkt") (only-in "spelling.rkt"))

;; Another one whenever one of these, or this, was compiled again.
(define-syntax (mark stx) (datum->syntax #'here (format "~a-~a" (current-inexact-milliseconds) (random 1000000000))))
(define identity (mark))
(define (offer! name file #:needs [needs #f])
  (offer-library! name
                  (resolved-module-path-name
                   (module-path-index-resolve (module-path-index-join file (variable-reference->module-path-index (#%variable-reference)))))
                  (variable-reference->empty-namespace (#%variable-reference))
                  #:needs needs #:identity identity))
(offer! 'rackmac/shell "entries.rkt")
(offer! 'rackmac/code "code-lib.rkt")
(offer! 'rackmac/docx "docx.rkt")
(offer! 'rackmac/docling "docling.rkt")
(offer! 'rackmac/mail "mail.rkt")
(offer! 'rackmac/old-office "old-office.rkt")
(offer! 'rackmac/pages "pages.rkt")
(offer! 'rackmac/to-read "to-read.rkt")
(offer! 'rackmac/days "days.rkt")
(offer! 'rackmac/characters "characters.rkt")
(offer! 'rackmac/spelling "spelling.rkt" #:needs '(documents read))
(offer! 'rackmac/sheets "sheets.rkt")
(offer! 'rackmac/drawings "drawings.rkt" #:needs '(view elements))
(offer! 'rackmac/pdf "pdf.rkt" #:needs '(view elements))
(offer! 'rackmac/pictures "pictures.rkt" #:needs '(view elements))
(offer! 'rackmac/slides "slides.rkt" #:needs '(view elements))
