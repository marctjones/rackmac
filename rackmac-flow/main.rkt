#lang racket/base
;; rackmac-flow: the flowing-text model every flowing document shares (Word, Docling, Markdown's
;; import and export, Scribble and Pollen previews, a slide's text frames), and the lens interface its
;; formats join through. Documented in scribblings/rackmac-flow.scrbl.
;;
;;   model.rkt  the data: documents, blocks, inlines, marks, layers
;;   tree.rkt   finding nodes, locators, plain text, the outline, annotation ranges
;;   ops.rkt    operations as values that return their inverse
;;   lens.rkt   the lens interface and its capabilities
;;   plain.rkt  plain text: a reader, a writer and its lens
(require "model.rkt" "tree.rkt" "ops.rkt" "lens.rkt" "plain.rkt")
(provide (all-from-out "model.rkt" "tree.rkt" "ops.rkt" "lens.rkt" "plain.rkt"))
