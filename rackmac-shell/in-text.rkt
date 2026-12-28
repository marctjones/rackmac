#lang racket/base
;; `(require rackmac/in-text)` in a part with (view elements): for an element of the part's own that stands in a text, in place of some of its words, as an inline-view
;; of its decorations. Rally's names for what is round an element reach the whole window (docs/ELEMENTS.md), so a part has these in their place.
(require racket/contract/base racket/list
         (only-in "../rally/rally/element.rkt" element-ancestors element-data element? event-type look-properties pointer-event-button pointer-event? semantics)
         (only-in "../rally/rally/editor.rkt" text-view-select! text-view?)
         (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "note-drawings.rkt" "text-picture.rkt")
(provide look-properties                     ; what every element has, for the front of an element's own #:properties
         ;; The element of a picture that a text names, for the inputs of an inline-view: #:target as it is written, #:words. The file is found from where the document is, and nothing is fetched.
         picture-in-text-type names-local-picture?
         ;; The charts and diagrams of rackmac/markdown.
         chart-extent draw-chart! diagram-drawing diagram-scale draw-diagram!
         (contract-out
          [picture-semantics (-> string? any/c)]                       ; what #:semantics gives for an element that is a picture with this name
          [caret-after-click (-> element? any/c boolean?)]))           ; as #:on-event: a click puts the caret after it. Whether it was one

(define (picture-semantics name) (semantics #:role 'image #:name name))
(define caret-after-click
  (kernels-own
   (lambda (el e)
     (and (pointer-event? e) (eq? (event-type e) 'click) (eq? (pointer-event-button e) 'left)
          (let ([text (findf text-view? (element-ancestors el))] [range (hash-ref (element-data el) 'text-range #f)])      ; text-range: Rally's, where the text has it
            (when (and text range) (text-view-select! text (cdr range) (cdr range)))
            #t)))))
