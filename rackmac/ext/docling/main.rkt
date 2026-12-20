#lang racket/base
;; The docling extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads docling.
(require "docling-document.rkt"
         "docling-edit.rkt"
         "docling-kinds.rkt"
         "docling-kv.rkt"
         "docling-open.rkt"
         "docling-page.rkt"
         "docling-picture.rkt"
         "docling-source-page.rkt"
         "docling-table.rkt"
         "docling-view.rkt"
         "lang-docling.rkt"
         "model/check.rkt"
         "model/floats.rkt"
         "model/format.rkt"
         "model/json.rkt"
         "model/markers.rkt"
         "model/model.rkt"
         "model/structure.rkt"
         "model/sync.rkt"
         "model/table.rkt")
(module load-order racket/base (provide priority) (define priority 40))
