#lang racket/base
;; The word extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads word.
(require "docx-banner.rkt"
         "docx-comments.rkt"
         "docx-document.rkt"
         "docx-format.rkt"
         "docx-render.rkt"
         "docx-review.rkt"
         "docx-theme.rkt"
         "docx-view.rkt"
         "lang-docx.rkt"
         "docx-lib.rkt")
(module load-order racket/base (provide priority opens) (define priority 40) (define opens '("docx")))
