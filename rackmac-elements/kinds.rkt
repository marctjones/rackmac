#lang racket/base
;; The views of parts (docs/ELEMENTS.md, docs/REDESIGN.md §3.9), and the parts that hear the keys. A view is a value: described
;; as data, which every part may do, or made of elements, for which it takes the grant (view elements). It is shown where a part
;; registers it, as a panel, or where a service asked for it. Nothing here requires Rally.
;;
;; That a procedure takes what it is called with is checked when it is given, and no contract goes round it: that would be code of
;; one side running in calls of the other.
(require racket/contract/base "../rackmac-kernel/registry.rkt" "../rackmac-kernel/window.rkt")
(provide
 (contract-out
  [struct described ([title string?] [describe (procedure-arity-includes/c 0)] [on-event (procedure-arity-includes/c 1)] [bell semaphore?])]
  [make-element-view (-> string? (procedure-arity-includes/c 0) element-view?)]
  [make-apart-view (-> string? (procedure-arity-includes/c 0) apart-view?)]     ; for the window's program alone (rackmac-shell/apart/stand-in.rkt)
  [apart-view? (-> any/c boolean?)]
  [apart-view-build (-> apart-view? (procedure-arity-includes/c 0))]
  [view? (-> any/c boolean?)]
  [element-view? (-> any/c boolean?)]
  [element-view-build (-> element-view? (procedure-arity-includes/c 0))]
  [view-title (-> view? string?)]
  [struct key-press ([type (or/c 'key-down 'key-up)] [key (or/c char? symbol?)] [mods (listof symbol?)])]))

;; describe: gives the view as data (rackmac/views). on-event: takes what a person did in it, a view-event. Both run as any call of
;; a part's does, with its deadline, and not on the window's thread. bell: posted when it is to be described again.
(struct described (title describe on-event bell) #:transparent)
;; build: a procedure that was handed over, which gives the element. Opaque, so that the registry leaves it as it is.
(struct elements (title build) #:authentic)
(define (make-element-view title build) (elements title build))
(define (element-view? v) (elements? v))
;; What a part in a program of its own describes there (docs/PARTS-APART.md): build is the window's, and gives the element in which Rally shows it.
(struct apart-view (title build) #:authentic)
(define (make-apart-view title build) (apart-view title build))
(define (view? v) (or (described? v) (elements? v) (apart-view? v)))
(define (element-view-build v) (elements-build v))
(define (view-title v) (cond [(described? v) (described-title v)] [(elements? v) (elements-title v)] [else (apart-view-title v)]))

;; type: 'key-down or 'key-up. key: a character or a symbol, such as #\a or 'return. mods: a list of 'shift 'control 'alt 'meta.
(struct key-press (type key mods) #:prefab)
(define-registry-kind input-observer
  #:key symbol? #:value (-> key-press? any) #:combine 'all #:access '(observe-input)
  #:doc "Is told of each key pressed in the window, after it was pressed, and cannot take it or change it.")
