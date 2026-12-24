#lang racket/base
;; The kernel's one door to the text package (docs/DECISIONS.md, entry 4). Only what the kernel uses is named: texts, to show a
;; value; what a change is, for the kinds that parts define; and the decorations and selections in which it looks for regions.
;; Rally calls a text a rope; the kernel's own interface says text.
(require (rename-in "../../rally/rally-text/main.rkt"
                    [rope? text?] [rope->string text->string] [rope-length text-length] [rope-ref-string text-ref-string])
         (only-in "../../rally/rally-text/document-changes.rkt" document? document-text))
(provide text? text->string text-length text-ref-string
         document? document-text
         gen:change change? change-apply change-rebase
         decoration-set? decorations-in decoration-from decoration-to decoration-spec
         selection? selection-main sel-range-from sel-range-to)
