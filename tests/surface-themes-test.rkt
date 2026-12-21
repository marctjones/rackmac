#lang racket/base
;; Every surface Rackmac paints follows the appearance, in light and in dark (the owner's request of
;; 2026-10-20; docs/PRODUCT.md, "Look"). One table lists each surface with the token pairs it draws
;; (foreground on background, and the contrast it needs), and every pair is checked in both
;; appearances; then the surfaces that cache styles (notes, the canvas) are checked to
;; really switch when the theme does. The .docx page has its own test (docx-theme-test.rkt).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/list
         "../rackmac/theme.rkt" (except-in "../rackmac/ext/markdown/md-engine-styles.rkt" stack->fx fx->text-style fx->mark-style) (only-in "../rackmac/ext/markdown/api.rkt" stack->fx fx->text-style fx->mark-style) "../rackmac/text-engine/view-kinds.rkt" "../rackmac/text-engine/mark-style.rkt" "../rackmac/doc-style.rkt"
         (only-in "../rackmac/ext/word/docx-theme.rkt")   ; Word, loaded: it registers the .docx page rule checked below
         "../rackmac/ui/tokens.rkt")

(define (hex-of c) (color->hex c))
(define (ratio fg bg app) (contrast-ratio (token-hex fg app) (token-hex bg app)))

;; surface -> (list (fg bg min-ratio) ...). The workbench (Library sidebar) is the same in both
;; appearances by design (the old UI design §1.2 (git history)), so its pairs are checked for readability only.
(define surfaces
  `((editor        (text surface 4.5) (text-2 surface 4.5) (accent surface 3.0))
    (notes         (heading surface 4.5) (text-2 surface 4.5) (accent surface 3.0) (text line-highlight 4.5))
    (code          (comment surface 4.5) (string surface 4.5) (keyword surface 4.5) (constant surface 4.5)
                   (face-error surface 4.5) (text line-highlight 4.5))
    (docling       (heading surface 4.5) (text-2 surface 4.5) (text-disabled surface 3.0) (warning surface 4.5)
                   (stroke surface 1.1) (text-2 line-highlight 4.5) (accent line-highlight 3.0))
    (find          (text match 4.5) (text match-current 4.5))
    (status-bar    (text status-bg 4.5) (text-2 status-bg 4.5) (info status-bg 4.5) (success status-bg 4.5)
                   (warning status-bg 4.5) (error status-bg 4.5) (accent status-bg 3.0))
    (selection     (text selection 4.5))
    (library       (bench-heading bench 4.5) (bench-text bench 4.5) (bench-heading bench-hover 4.5)
                   (bench-text bench-hover 4.5) (accent bench-hover 3.0))
    (settings-rule (stroke surface 1.1))))

(test-case "every surface's token pairs are readable in light and in dark"
  (for* ([s surfaces] [pair (cdr s)] [app '(light dark)])
    (define-values (fg bg need) (apply values pair))
    (check-true (>= (ratio fg bg app) need)
                (format "~a (~a): ~a on ~a is ~a:1, needs ~a" (car s) app fg bg
                        (real->decimal-string (ratio fg bg app) 2) need))))

(test-case "every surface that paints from the editor ground changes with the appearance"
  (for ([s surfaces] #:unless (eq? (car s) 'library))
    (for ([pair (cdr s)])
      (define-values (fg bg need) (apply values pair))
      (check-not-equal? (token-hex bg 'light) (token-hex bg 'dark) (format "~a: ~a" (car s) bg)))))

(test-case "the canvas follows the theme"
  (for ([app '(light dark)])
    (set-theme! app)
    (check-equal? (hex-of (canvas-background)) (token-hex 'surface app) (format "~a canvas" app)))
  (set-theme! 'light))

(test-case "notes: heading, link, quote and code styles are re-derived from the tokens when the theme switches"
  (for ([app '(light dark)])
    (set-theme! app)
    (define (fg roles) (token-hex (text-style-color (fx->text-style (stack->fx roles))) app))
    (define (bg roles) (token-hex (mark-style-background (fx->mark-style (stack->fx roles))) app))
    (check-equal? (fg '(heading-1)) (token-hex 'heading app) (format "~a heading" app))
    (check-equal? (fg '(link)) (token-hex 'accent app) (format "~a link" app))
    (check-equal? (fg '(quote)) (token-hex 'text-2 app) (format "~a quote" app))
    (check-equal? (bg '(code)) (token-hex 'line-highlight app) (format "~a code background" app)))
  (set-theme! 'light))

(test-case "the document style sheet names only roles that exist, and its colors are readable in both"
  (for* ([s (document-styles)] #:when (doc-style-fg s) [app '(light dark)])
    (check-not-exn (lambda () (token-hex (doc-style-fg s) app)) (format "~a" (doc-style-role s)))
    (check-true (>= (ratio (doc-style-fg s) 'surface app) 4.5)
                (format "~a (~a): ~a on the page" (doc-style-role s) app (doc-style-fg s)))))

(test-case "each page kind follows the rule: Markdown and Docling the surface; .docx white unless the setting is on"
  (for ([app '(light dark)])
    (check-eq? (page-paper 'markdown app #f) 'appearance)
    (check-eq? (page-paper 'docling app #f) 'appearance)
    (check-eq? (page-paper 'docx app #f) 'white))
  (check-eq? (page-paper 'docx 'dark #t) 'appearance)
  (check-eq? (page-paper 'docx 'light #t) 'white))
