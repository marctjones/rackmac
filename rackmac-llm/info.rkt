#lang info
;; Asks a language model, Claude or an open-weight one (docs/ASSISTANT.md), in Racket alone. Nothing of an editor.
(define collection "rackmac-llm")
(define deps '("base"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Asks a language model, Claude or an open-weight one on this computer")
(define pkg-authors '("marctjones"))
(define license 'MIT)
