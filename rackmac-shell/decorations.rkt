#lang racket/base
;; How a kind of document looks in a text view: what the registry's text-decorations entries give for its record.
;;
;;   (register! 'text-decorations 'markdown (lambda (record) (list (decoration-set ...))) #:scope (in-kind 'markdown))
;;
;; The procedure is asked again whenever the document or the view's modes change, so on every key: what it needs from a parse
;; is computed in the background (derived.rkt), and it reads that. Of entries with one name, the one in the nearest scope counts, so a
;; mode can give a kind another look.
;;
;; Those of selection-decorations are also given what is selected in the view, or #f, and are asked again when that moves: so they should be
;; quick, and give the same set as before while nothing about it is another. They are not on paper (printing.rkt), so what is only for whoever writes the text is
;; one of them too, such as the mark under a misspelled word or one with a comment.
;;
;; Those of page-decorations are also given whether the view shows the document on its pages (paper.rkt), for what only one of the two needs, such as a mark for
;; where a page ends.
(require racket/contract/base racket/list (only-in "../rally/rally/editor.rkt" decoration-source/c) "../rackmac-kernel/main.rkt" "paper.rkt" "workspace.rkt")
(provide text-decorations-kind
         (contract-out
          [decorations-for (->* (document-record? workspace? view-id?) (#:pages? boolean?) (listof decoration-source/c))]      ; pages?: as the view has it, unless it is given
          [selection-decorations-for (-> document-record? workspace? view-id? any/c (listof decoration-source/c))]     ; of those that are given the selection
          [view-modes (-> workspace? view-id? list?)]))

(define-registry-kind text-decorations
  #:key symbol? #:value (-> document-record? (listof decoration-source/c)) #:combine 'all #:access '(documents read)
  #:doc "Decorations that a text view shows for a document: styles, folds, marks in the gutter.")
(define-registry-kind page-decorations
  #:key symbol? #:value (-> document-record? boolean? (listof decoration-source/c)) #:combine 'all #:access '(documents read)
  #:doc "Decorations that are others when a text view shows the document on its pages.")
(define-registry-kind selection-decorations
  #:key symbol? #:value (-> document-record? any/c (listof decoration-source/c)) #:combine 'all #:access '(documents read)
  #:doc "Decorations that follow what is selected too, or where the caret is.")

;; Those of every name that applies in the view. One that fails gives none, and leaves the text and the others' to be seen; the
;; kernel has reported the failure to the extension it is from.
(define (decorations-for record w view #:pages? [pages? (and (paper-in record w view) #t)])
  (append (given 'text-decorations w view record) (given 'page-decorations w view record pages?)))
(define (selection-decorations-for record w view selection) (given 'selection-decorations w view record selection))
(define (given kind w view . arguments)
  (for*/list ([e (in-list (remove-duplicates (resolve-every kind (scope-chain w (current-registry) view)) eq? #:key entry-key))]
              [source (in-list (with-handlers ([exn:fail? (lambda (_e) '())]) (apply (entry-value e) arguments)))])
    source))

;; The modes that are on for what the view shows: its document's and its own.
(define (view-modes w view)
  (define v (view-of w view))
  (define record (view-record w view))
  (append (if v (view-state-modes v) '()) (if record (document-record-modes record) '())))
