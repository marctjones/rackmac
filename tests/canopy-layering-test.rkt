#lang racket/base
;; canopy's layers (canopy/, the widget toolkit; its design §5): the modules at its top (gfx, theme,
;; look, field-model, text-lib, main excepted) require racket/draw at most, never racket/gui; only
;; canopy/gui/ does. That nothing in canopy/ requires rackmac/ is the layer lint's rule
;; (tools/layers.rkt). Reads the sources, so it runs on every platform.
(require rackunit racket/file racket/path racket/runtime-path racket/string)
(define-runtime-path canopy "../canopy")

(define (code-of p) (regexp-replace* #px"(?m:;[^\n]*$)" (file->string p) ""))

(test-case "canopy's drawing-only modules never require racket/gui"
  (define top (for/list ([p (in-list (directory-list canopy #:build? #t))]
                         #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                         #:unless (member (path->string (file-name-from-path p)) '("main.rkt" "info.rkt")))
                p))
  (check-true (>= (length top) 4))
  (for ([p (in-list top)])
    (check-false (regexp-match? #rx"racket/gui|\"gui/" (code-of p))
                 (format "~a requires racket/gui or canopy/gui/" (file-name-from-path p)))))
