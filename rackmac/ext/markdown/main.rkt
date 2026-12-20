#lang racket/base
;; The markdown extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads markdown.
(require "md-fold.rkt"
         "md-format.rkt"
         "md-links-open.rkt"
         "md-lists.rkt"
         "md-tables.rkt"
         "md-toolbar.rkt"
         "md-view-commands.rkt"
         "md-view.rkt"
         "outline-structure.rkt"
         "lang-markdown-engine.rkt"
         "md-spell-mask.rkt"
         "md-structure.rkt"
         "md-engine-edit.rkt"
         "md-engine-folds.rkt"
         "md-engine-inline.rkt"
         "md-engine-styles.rkt"
         "md-engine-view.rkt"
         "md-doc.rkt"
         "md-outline.rkt"
         "md-table-model.rkt"
         "md-heading-state.rkt"
         "pipe-table-format.rkt")   ; the pipe-table format joins table/formats.rkt's registry
(module load-order racket/base (provide priority) (define priority 40))
