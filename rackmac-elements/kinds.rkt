#lang racket/base
;; The views that parts register (docs/ELEMENTS.md, docs/REDESIGN.md §3.9), and those that hear the keys. A view is a value: described
;; as data, which every part may do, or made of elements, for which it takes the grant (view elements). Nothing here requires Rally.
(require racket/contract/base "../rackmac-kernel/registry.rkt" "../rackmac-kernel/window.rkt")
(provide (struct-out described) make-element-view view? element-view? element-view-build view-title (struct-out key-press))

;; describe: gives the view as data (rackmac/views). on-event: takes what a person did in it, a view-event. Both run as any call of
;; a part's does, with its deadline, and not on the window's thread. bell: posted when it is to be described again.
(struct described (title describe on-event bell) #:transparent)
;; build: a procedure that was handed over, which gives the element. Opaque, so that the registry leaves it as it is.
(struct elements (title build) #:authentic)
(define (make-element-view title build) (elements title build))
(define (element-view? v) (elements? v))
(define (view? v) (or (described? v) (elements? v)))
(define (element-view-build v) (elements-build v))
(define (view-title v) (if (described? v) (described-title v) (elements-title v)))

(define-registry-kind view
  #:key symbol?
  #:value (or/c (struct/c described string? (-> any) (-> any/c any) semaphore?) elements?)
  #:access (lambda (_r e) (if (elements? (entry-value e)) '(view elements) '(view data)))
  #:doc "A view of a part's own, described as data or made of elements, that the window shows in a place of its own.")

;; type: 'key-down or 'key-up. key: a character or a symbol, such as #\a or 'return. mods: a list of 'shift 'control 'alt 'meta.
(struct key-press (type key mods) #:prefab)
(define-registry-kind input-observer
  #:key symbol? #:value (-> key-press? any) #:combine 'all #:access '(observe-input)
  #:doc "Is told of each key pressed in the window, after it was pressed, and cannot take it or change it.")
