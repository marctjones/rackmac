#lang racket/base
;; Every shared document still reachable (view.rkt's make-shared-doc registers each), for what a change
;; outside any one document must reach: a style sheet or a setting that changes how notes parse or look
;; (md-engine-styles.rkt). Pure: no GUI, so a GUI-free feature module can use it.
;;
;;   (register-live-doc! d get-state dispatch!)   d: a shared document, held weakly (a closed tab's
;;                     goes with it); get-state: () -> its state now; dispatch!: transaction -> any
;;   (set-live-doc-runner! d runner)   runner: (thunk -> any), how work on d is run: at once, or held
;;                     until an edit group in progress ends (text-engine/document.rkt), since a
;;                     transaction dispatched mid-group would come between the group's start and its
;;                     one transaction
;;   (each-live-doc! f)   for every live document, through its runner: (f state dispatch!), the state
;;                     read when f runs
(provide register-live-doc! set-live-doc-runner! each-live-doc!)

;; An ephemeron table: the entry's procedures close over d, which a weak table would keep alive.
(define docs (make-ephemeron-hasheq))      ; d -> (vector get-state dispatch! runner)

(define (register-live-doc! d get-state dispatch!)
  (hash-set! docs d (vector get-state dispatch! #f)))

(define (set-live-doc-runner! d runner)
  (define e (hash-ref docs d #f))
  (when e (vector-set! e 2 runner)))

(define (each-live-doc! f)
  (for ([e (in-list (hash-values docs))])
    (define get-state (vector-ref e 0))
    (define dispatch! (vector-ref e 1))
    (define work (lambda () (f (get-state) dispatch!)))
    (define runner (vector-ref e 2))
    (if runner (runner work) (work))))
