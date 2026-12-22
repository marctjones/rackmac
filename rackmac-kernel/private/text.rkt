#lang racket/base
;; The kernel's one door to the text package (docs/DECISIONS.md, entry 4: it moves to Rally's repository under a
;; neutral name, and then only this file changes). Only what the kernel uses is named; the package's own editor
;; state, transactions and history stay out, because the kernel has its own for every kind of value.
;; Rally calls a text a rope; the kernel's own interface says text.
(require (rename-in "../../rally/rally-text/main.rkt"
                    [rope? text?] [string->rope string->text] [bytes->rope bytes->text] [rope->string text->string]
                    [rope->bytes text->bytes] [rope-length text-length] [rope-byte-length text-byte-length]
                    [rope-ref-string text-ref-string]))
(provide text? string->text bytes->text text->string text->bytes text-length text-byte-length text-ref-string
         changes changes-apply changes-invert changes-compose changes-map-pos changes-replacements changes-empty?
         property-set? empty-property-set property-set->list property-set-map property-set-put property-set-remove
         property-set-count
         effect-type effect-type? effect effect? effect-value effect-of? effect-map
         set-property-effect remove-property-effect
         decoration-set? decoration-set decoration-set-map decoration-set->list decorations-in
         decoration-from decoration-to decoration-spec decoration-mark
         selection? selection-map selection-main sel-range-from sel-range-to selection-cursor selection-single
         selection-ranges)
