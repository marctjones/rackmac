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
                  property-step property-step-from property-step-key property-step-put? property-step-to property-step-value rich-text rich-text-change rich-text-change-steps rich-text-change-text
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
  [same-value? (-> any/c any/c boolean?)]
  [make-document (->* (rope?) ((listof setting/c)) document?)]
  [text-change (->* (document? (listof edit/c)) (#:set (listof setting/c) #:remove (listof removal/c)) document-change?)]
  [document-change-with (->* (document-change?) (#:set (listof setting/c) #:remove (listof removal/c)) document-change?)]
  [document-difference (-> document? document? document-change?)]
  [document-change-edits (-> document-change? (listof edit/c))]
  [document-change-sets (-> document-change? (listof setting/c))]
  [document-change-removals (-> document-change? (listof removal/c))]
  [change-places (-> document-change? (listof (cons/c position/c position/c)))]))

;; Whether two values of a document are the same content, also when it was changed and changed back.
(define (same-value? a b)
  (or (eq? a b)
      (if (and (document? a) (document? b))
          (and (= (rope-length (document-text a)) (rope-length (document-text b)))
               (equal? (property-set->list (document-properties a)) (property-set->list (document-properties b)))
               (equal? (rope->bytes (document-text a)) (rope->bytes (document-text b))))
          (equal? a b))))

(define (make-document text [settings '()])
  (rich-text text (for/fold ([ps empty-property-set]) ([s (in-list settings)]) (apply property-set-put ps s))))

;; edits: in the positions of the document as it is, none overlapping. set and remove: in those of the text they give.
(define (text-change d edits #:set [set '()] #:remove [remove '()])
  (rich-text-change (changes (rope-length (document-text d))
                             (for/list ([e (in-list edits)]) (list (first e) (second e) (string->immutable-string (third e)))))
                    (steps-of set remove)))
(define (steps-of set remove)
  (append (for/list ([r (in-list remove)]) (property-step (first r) (second r) (third r) #f #f))
          (for/list ([s (in-list set)]) (property-step (first s) (second s) (third s) (fourth s)))))
;; The change, and after it these, in the positions of the text that it gives.
(define (document-change-with c #:set [set '()] #:remove [remove '()])
  (if (and (null? set) (null? remove)) c (rich-text-change (rich-text-change-text c) (append (rich-text-change-steps c) (steps-of set remove)))))
;; What makes the second document of the first. Only the text between the same beginning and the same end is put in anew, so that carets and scrolled places stay.
(define (document-difference from to)
  (define-values (a b) (values (rope->string (document-text from)) (rope->string (document-text to))))
  (define shorter (min (string-length a) (string-length b)))
  (define start (or (for/first ([i (in-range shorter)] #:unless (char=? (string-ref a i) (string-ref b i))) i) shorter))
  (define end (or (for/first ([i (in-range (- shorter start))]
                              #:unless (char=? (string-ref a (- (string-length a) i 1)) (string-ref b (- (string-length b) i 1)))) i)
                  (- shorter start)))
  (define keys (remove-duplicates (map third (property-set->list (document-properties from)))))
  (text-change from
               (if (string=? a b) '() (list (list start (- (string-length a) end) (substring b start (- (string-length b) end)))))
               #:set (property-set->list (document-properties to)) #:remove (for/list ([key (in-list keys)]) (list 0 (string-length b) key))))
(define (document-change-edits c) (changes-replacements (rich-text-change-text c)))
(define (document-change-sets c)
  (for/list ([s (in-list (rich-text-change-steps c))] #:when (property-step-put? s)) (list (property-step-from s) (property-step-to s) (property-step-key s) (property-step-value s))))
(define (document-change-removals c)
  (for/list ([s (in-list (rich-text-change-steps c))] #:unless (property-step-put? s)) (list (property-step-from s) (property-step-to s) (property-step-key s))))
