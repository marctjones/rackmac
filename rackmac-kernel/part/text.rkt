#lang racket/base
;; Rally's text for parts, `(require rackmac/text)`: ropes, properties, a document (a text with its properties), and
;; changes of one. No name here takes a procedure or makes a struct type: `gen:change` would let a value run its part's
;; code in whoever applies it (language.rkt). A string that can change is copied, and a property's value is plain data.
;; What Rally calls a rich text is a document here.
(require racket/contract/base racket/list
         (only-in "../../rally/rally/text.rkt"
                  change? change-apply change-rebase change-empty? change-places changes changes-replacements
                  rope? empty-rope string->rope bytes->rope rope->string rope->bytes rope-length rope-line-count rope-ref-string
                  rope-offset->line rope-line->offset rope-line-end rope-line-string
                  property-set? empty-property-set property-set-put property-set-at property-set-in property-set->list property-set-count
                  property-step rich-text rich-text-change rich-text-change-text
                  text-table? text-table-at text-table-from text-table-to text-table-break text-table-properties
                  text-table-rows text-table-column-count text-table-column-widths text-table-cell-at text-table-cell-ref
                  text-table-row? text-table-row-index text-table-row-from text-table-row-to text-table-row-break text-table-row-properties text-table-row-cells
                  text-table-cell? text-table-cell-row text-table-cell-column text-table-cell-row-span text-table-cell-column-span
                  text-table-cell-from text-table-cell-to text-table-cell-break text-table-cell-properties
                  [rich-text? document?] [rich-text-rope document-text] [rich-text-properties document-properties]
                  [rich-text-change? document-change?]))

;; What can be neither changed nor called.
(define (plain-data? v)
  (cond
    [(pair? v) (and (plain-data? (car v)) (plain-data? (cdr v)))]
    [(or (string? v) (bytes? v)) (immutable? v)]
    [(vector? v) (and (immutable? v) (for/and ([x (in-vector v)]) (plain-data? x)))]
    [(hash? v) (and (immutable? v) (for/and ([(k x) (in-hash v)]) (and (plain-data? k) (plain-data? x))))]
    [else (or (null? v) (boolean? v) (number? v) (symbol? v) (char? v) (keyword? v) (void? v))]))

(define position/c exact-nonnegative-integer?)
(define edit/c (list/c position/c position/c string?))              ; from to new-text
(define setting/c (list/c position/c position/c plain-data? plain-data?))   ; from to key value
(define removal/c (list/c position/c position/c plain-data?))       ; from to key

(provide
 change? change-apply change-rebase change-empty?
 rope? empty-rope string->rope bytes->rope rope->string rope->bytes rope-length rope-line-count rope-ref-string
 rope-offset->line rope-line->offset rope-line-end rope-line-string
 property-set? empty-property-set property-set-at property-set-in property-set->list property-set-count
 document? document-text document-properties document-change?
 text-table? text-table-at text-table-from text-table-to text-table-break text-table-properties
 text-table-rows text-table-column-count text-table-column-widths text-table-cell-at text-table-cell-ref
 text-table-row? text-table-row-index text-table-row-from text-table-row-to text-table-row-break text-table-row-properties text-table-row-cells
 text-table-cell? text-table-cell-row text-table-cell-column text-table-cell-row-span text-table-cell-column-span
 text-table-cell-from text-table-cell-to text-table-cell-break text-table-cell-properties
 (contract-out
  [plain-data? (-> any/c boolean?)]
  [make-document (->* (rope?) ((listof setting/c)) document?)]
  [text-change (->* (document? (listof edit/c)) (#:set (listof setting/c) #:remove (listof removal/c)) document-change?)]
  [document-change-edits (-> document-change? (listof edit/c))]
  [change-places (-> document-change? (listof (cons/c position/c position/c)))]))

(define (make-document text [settings '()])
  (rich-text text (for/fold ([ps empty-property-set]) ([s (in-list settings)]) (apply property-set-put ps s))))

;; edits: in the positions of the document as it is, none overlapping. set and remove: in those of the text they give.
(define (text-change d edits #:set [set '()] #:remove [remove '()])
  (rich-text-change (changes (rope-length (document-text d))
                             (for/list ([e (in-list edits)]) (list (first e) (second e) (string->immutable-string (third e)))))
                    (append (for/list ([r (in-list remove)]) (property-step (first r) (second r) (third r) #f #f))
                            (for/list ([s (in-list set)]) (property-step (first s) (second s) (third s) (fourth s))))))
(define (document-change-edits c) (changes-replacements (rich-text-change-text c)))
