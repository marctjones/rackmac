#lang racket/base
;; The tables extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads tables.
(require "lang-table.rkt"
         "paste-table.rkt"
         "table-codec.rkt"
         "table-document.rkt"
         "table-view.rkt"
         "csv-structure.rkt"
         "delimited-formats.rkt")   ; CSV, TSV and semicolon join table/formats.rkt's registry
(module load-order racket/base (provide priority) (define priority 40))
