#lang racket/base
;; How a kind of document looks in a text view: what the registry's text-decorations entries give for its value.
;;
;;   (register! 'text-decorations 'markdown (lambda (value) (list (decoration-set ...))) #:scope (in-kind 'markdown))
;;
;; The procedure is asked again whenever the value or the view's modes change, so on every key: what it needs from a parse
;; belongs in a derived field of the value, which it reads. Of entries with one name, the one in the nearest scope counts, so a
;; mode can give a kind another look.
(require racket/contract/base racket/list (only-in "../rally/editor.rkt" decoration-source/c) "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide text-decorations-kind
         (contract-out
          [decorations-for (-> text-value? workspace? view-id? (listof decoration-source/c))]
          [view-modes (-> workspace? view-id? list?)]))

(define-registry-kind text-decorations
  #:key symbol? #:value (-> text-value? (listof decoration-source/c)) #:combine 'all
  #:doc "Decorations that a text view shows for a document's value: styles, folds, marks in the gutter.")

;; Those of every name that applies in the view. One that fails gives none, and leaves the text and the others' to be seen; the
;; kernel has reported the failure to the extension it is from.
(define (decorations-for value w view)
  (for*/list ([e (in-list (remove-duplicates (resolve-every 'text-decorations (scope-chain w (current-registry) view)) eq? #:key entry-key))]
              [source (in-list (with-handlers ([exn:fail? (lambda (_e) '())]) ((entry-value e) value)))])
    source))

;; The modes that are on for what the view shows: its document's and its own.
(define (view-modes w view)
  (define v (view-of w view))
  (define record (view-record w view))
  (append (if v (view-state-modes v) '()) (if record (document-record-modes record) '())))
