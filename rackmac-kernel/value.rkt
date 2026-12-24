#lang racket/base
;; Value: documents, their kinds, the workspace, and the one kind the kernel ships, text (docs/KERNEL.md §3).
(require racket/contract/base racket/treelist
         "private/ambient.rkt" "private/history.rkt" "private/value.rkt" "private/text.rkt" "private/text-kind.rkt")

(define decoder/c (->* (bytes?) (#:source (or/c #f path?)) any/c))
(define count/c exact-nonnegative-integer?)
(define edit/c (list/c count/c count/c string?))

(provide
 gen:document
 ;; Bare: measured on the typing path, where a contract cost 11 to 25 % (docs/KERNEL.md §12.5).
 text-value-length text-value-ref
 (contract-out
  [docref? (-> any/c boolean?)]
  [root? (-> any/c boolean?)]
  [settings-docref docref?]
  [document? (-> any/c boolean?)]
  [document-encode (-> document? bytes?)]
  [document-summary (-> document? string?)]
  [struct document-kind
    ([name symbol?] [parent (or/c #f symbol?)] [value/c flat-contract?] [decode procedure?] [empty (-> any/c)]
     [files (listof string?)] [examples (non-empty-listof any/c)] [doc string?] [round-trip (or/c 'exact 'lossy)]
     [type (or/c #f symbol?)] [generator any/c] [place-message (or/c #f procedure?)] [methods (or/c #f hash?)])
    #:omit-constructor]
  [make-document-kind
   (->* (symbol? #:value/c flat-contract? #:decode decoder/c #:empty (-> any/c) #:examples (non-empty-listof any/c) #:doc string?)
        (#:parent (or/c #f symbol?) #:files (listof string?) #:round-trip (or/c 'exact 'lossy) #:type (or/c #f symbol?)
         #:generator any/c #:place-message (or/c #f (-> any/c any/c)))
        document-kind?)]
  [struct document-record
    ([ref docref?] [kind symbol?] [value any/c] [source (or/c #f path?)] [version count/c] [content-version count/c]
     [saved-version (or/c #f count/c)] [modes (listof symbol?)] [history history?])
    #:omit-constructor]
  [document-modified? (-> document-record? boolean?)]
  [struct workspace
    ([documents hash?] [order treelist?] [layout any/c] [focus (or/c #f view-id?)] [views hash?] [messages treelist?]
     [version count/c] [history history?] [next count/c])
    #:omit-constructor]
  [workspace-document (-> workspace? docref? (or/c #f document-record?))]
  [workspace-ref (-> workspace? root? any/c)]
  [workspace-next-docref (-> workspace? docref?)]
  [struct view-state
    ([ref docref?] [presentation symbol?] [selection any/c] [scroll any/c] [modes (listof symbol?)])
    #:omit-constructor]
  [make-view-state (->* (docref?) (#:presentation symbol? #:selection any/c #:scroll any/c #:modes (listof symbol?)) view-state?)]
  [view-id? (-> any/c boolean?)]
  [struct message ([text string?] [level (or/c 'info 'warning 'error)] [owner owner?]) #:omit-constructor]
  [make-message (->* (string?) (#:level (or/c 'info 'warning 'error)) message?)]
  [text-kind document-kind?]
  [struct text-value ([text text?] [properties property-set?] [fields (and/c hash? immutable?)]) #:omit-constructor]
  [make-text-value (->* ((or/c string? bytes? text?)) (#:properties property-set? #:fields (and/c hash? immutable?)) text-value?)]
  [text-value-string (-> text-value? string?)]
  [text-value-field (-> text-value? symbol? any/c)]
  [text-change (->* ((listof edit/c)) (#:effects (listof effect?)) text-change?)]
  [text-change? (-> any/c boolean?)]
  [text-change-edits (-> text-change? (listof edit/c))]
  [text-change-effects (-> text-change? (listof effect?))]
  [set-field (-> symbol? any/c effect?)]
  [remove-field (-> symbol? effect?)]))
