#lang racket/base
;; Value: kinds of document, and the workspace, which is what is open and how it is arranged (docs/KERNEL.md §3).
(require racket/contract/base racket/treelist
         "private/ambient.rkt" "private/document-files.rkt" "private/value.rkt" "private/workspace.rkt")

(define decoder/c (->* (bytes?) (#:source (or/c #f path?)) any/c))
(define count/c exact-nonnegative-integer?)

(provide
 same-value?                      ; of documents
 (contract-out
  [document-number? (-> any/c boolean?)]
  [root? (-> any/c boolean?)]
  [struct document-kind
    ([name symbol?] [parent (or/c #f symbol?)] [value/c flat-contract?] [decode procedure?] [encode procedure?] [empty (-> any/c)]
     [files (listof string?)] [examples (non-empty-listof any/c)] [doc string?] [round-trip (or/c 'exact 'lossy)] [methods (or/c #f hash?)]
     [keeps-file? boolean?] [read-only? boolean?])
    #:omit-constructor]
  [make-document-kind
   (->* (symbol? #:value/c flat-contract? #:decode decoder/c #:encode procedure? #:empty (-> any/c) #:examples (non-empty-listof any/c) #:doc string?)
        (#:parent (or/c #f symbol?) #:files (listof string?) #:round-trip (or/c 'exact 'lossy) #:keeps-file? boolean? #:read-only? boolean?)
        document-kind?)]
  [struct document-record
    ([ref document-number?] [kind symbol?] [value any/c] [version count/c] [source (or/c #f path?)] [content-version count/c]
     [saved-version (or/c #f count/c)] [modes (listof symbol?)] [derived (and/c hash? immutable?)] [origin (or/c #f origin?)])]
  [struct origin ([bytes bytes?] [value any/c])]
  ;; From a file and to one. What is read is refused, with words for the person, when its kind says why it cannot be shown.
  [read-document (-> document-kind? bytes? (or/c #f path?) (values any/c (or/c #f origin?)))]
  [document->bytes (-> document-kind? any/c (or/c #f origin?) bytes?)]
  [new-document-record (->* (document-number? symbol? any/c (or/c #f path?)) (#:version count/c #:origin (or/c #f origin?)) document-record?)]
  [document-modified? (-> document-record? boolean?)]
  [struct workspace
    ([documents (and/c hash? immutable?)] [order treelist?] [layout any/c] [focus (or/c #f view-id?)] [views (and/c hash? immutable?)]
     [messages treelist?] [version count/c])]
  [empty-workspace workspace?]
  [workspace-document (-> workspace? document-number? (or/c #f document-record?))]
  [workspace-ref (-> workspace? root? any/c)]
  [current-workspace (-> workspace?)]
  [open-documents (-> (and/c hash? immutable?))]
  [struct view-state
    ([ref document-number?] [presentation symbol?] [selection any/c] [scroll any/c] [modes (listof symbol?)] [folds list?])
    #:omit-constructor]
  [make-view-state (->* (document-number?) (#:presentation symbol? #:selection any/c #:scroll any/c #:modes (listof symbol?) #:folds list?) view-state?)]
  [view-id? (-> any/c boolean?)]
  [struct message ([text string?] [level (or/c 'info 'warning 'error)] [owner owner?]) #:omit-constructor]
  [make-message (->* (string?) (#:level (or/c 'info 'warning 'error)) message?)]
  [message-limit count/c]))
