#lang racket/base
;; The kernel's one door to the text package (docs/DECISIONS.md, entry 4). Only what the kernel uses is named: texts, to show a
;; value; what a change is, for the kinds that parts define; and the decorations and selections in which it looks for regions.
;; Rally calls a text a rope, and a text with its properties a rich text; the kernel's own interface says text and document.
(require (only-in "../../rally/text.rkt"
                  [rope? text?] [rope->string text->string] [rope-length text-length] [rope-ref-string text-ref-string]
                  [rich-text? document?] [rich-text-rope document-text]
                  gen:change change? change-apply change-rebase
                  selection? selection-main sel-range-from sel-range-to)
         ;; decorations are not in rally/text, and rally/editor, which has them, loads the text view
         (only-in "../../rally/rally-text/main.rkt" decoration-set? decorations-in decoration-from decoration-to decoration-spec))
(provide text? text->string text-length text-ref-string
         document? document-text
         gen:change change? change-apply change-rebase
         decoration-set? decorations-in decoration-from decoration-to decoration-spec
         selection? selection-main sel-range-from sel-range-to)
