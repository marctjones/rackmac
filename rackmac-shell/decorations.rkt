#lang racket/base
;; How a kind of document looks in a text view: what the registry's text-decorations entries give for its record.
;;
;;   (register! 'text-decorations 'markdown (lambda (record) (list (decoration-set ...))) #:scope (in-kind 'markdown))
;;
;; The procedure is asked again whenever the document or the view's modes change, so on every key: what it needs from a parse
;; is computed in the background (derived.rkt), and it reads that. Of entries with one name, the one in the nearest scope counts, so a
;; mode can give a kind another look.
(require racket/contract/base racket/list (only-in "../rally/rally/editor.rkt" decoration-source/c) "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide text-decorations-kind
         (contract-out
          [decorations-for (-> document-record? workspace? view-id? (listof decoration-source/c))]
          [view-modes (-> workspace? view-id? list?)]))

(define-registry-kind text-decorations
  #:key symbol? #:value (-> document-record? (listof decoration-source/c)) #:combine 'all #:access '(documents read)
  #:doc "Decorations that a text view shows for a document: styles, folds, marks in the gutter.")

;; Those of every name that applies in the view. One that fails gives none, and leaves the text and the others' to be seen; the
;; kernel has reported the failure to the extension it is from.
(define (decorations-for record w view)
  (for*/list ([e (in-list (remove-duplicates (resolve-every 'text-decorations (scope-chain w (current-registry) view)) eq? #:key entry-key))]
              [source (in-list (with-handlers ([exn:fail? (lambda (_e) '())]) ((entry-value e) record)))])
    source))

;; The modes that are on for what the view shows: its document's and its own.
(define (view-modes w view)
  (define v (view-of w view))
  (define record (view-record w view))
  (append (if v (view-state-modes v) '()) (if record (document-record-modes record) '())))
