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
         "model/sync.rkt")
;; Not "model/table.rkt": it registers the Docling table format with table/formats.rkt, which nothing in the app
;; loads at launch; whoever needs table formats requires it (today only tests). Kept out so loading Docling does
;; not pull in table/formats.rkt, delimited.rkt and markdown.rkt (Document kinds 3, Parser ruling).
(module load-order racket/base (provide priority opens) (define priority 40) (define opens '("json")))
