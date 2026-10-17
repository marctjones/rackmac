#lang racket/base
;; Markdown's ~~strikethrough~~ in the Formatted view (DESIGN.md §1, Shared foundations item 7):
;; the parser's strike runs, without their `~~` markup, fed to the shared strikethrough painter
;; (strike.rkt). md-style.rkt gives the strike role no style of its own, since style-delta% has
;; no strikethrough; this is what draws it. The Markdown Source view shows the tildes only.
(require racket/class "strike.rkt" "md-style.rkt" "md-view.rkt" "markdown-lib.rkt")
(provide markdown-strike-ranges)

(define (formatted? b)
  (and (eq? (send b get-mode) 'markdown-mode) (not (eq? (markdown-view b) 'source))))

(define (markdown-strike-ranges b from to)
  (define doc (and (formatted? b) (markdown-parser-document b)))
  (if doc
      (for/list ([r (in-list (style-runs doc #:start from #:end to))]
                 #:when (and (memq 'strike (run-roles r)) (not (memq 'markup (run-roles r)))))
        (cons (run-start r) (run-end r)))
      '()))

(add-strike-source! markdown-strike-ranges)
