#lang racket/base
;; The code-languages extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads code-languages.
(require "colorers.rkt"
         "colors.rkt"
         "worker.rkt"
         "highlight.rkt"
         "lang-code-engine.rkt"
         "racket-editing.rkt")
;; What a loader-only test reads from this extension's own instance (eval.rkt's extension-ref; another extension
;; may require only api.rkt, so these are no one's API): tests/code-language-extensions-test.rkt.
(provide code-color-spans code-colors-idle? code-engine-language? code-colorer-registered? racket-token-key)
(module load-order racket/base (provide priority) (define priority 30))
