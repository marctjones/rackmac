#lang racket/base
;; THROWAWAY (GATE risk 1): a two-module folder built-in that draws, requires racket/gui/base and core modules that
;; are not doors (ui/gfx.rkt; pasteboard.rkt, outside the four doors' closure). Deleted after the bundle check.
(require racket/gui/base "../../api.rkt" "helper.rkt" "../../pasteboard.rkt")
(provide probe-drawn probe-reader)
(define probe-reader current-pasteboard-reader)
(define-command (gate-probe-draw) #:menu #f (void (draw-probe)))
