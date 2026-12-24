#lang racket/base
;; The views that parts register (docs/ELEMENTS.md), each in a place of its own that clips it, and what the parts that watch the
;; keyboard are told. Requiring this offers parts the libraries they draw with.
(require racket/async-channel racket/contract/base racket/match
         (only-in "../rally/main.rkt" computed element? signal signal-post! signal-ref signal-view stack text while-attached!)
         (only-in "../rally/element.rkt" element-root-of element-semantics root-add-key-hook! root-focused root-remove-key-hook! semantics-states)
         (only-in "../rally/description.rkt" column/data description-view)
         "../rackmac-elements/main.rkt" "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" call-view) "registry-changes.rkt")
(provide
 (contract-out
  [view-pane (-> symbol? element?)]
  [view-name (-> symbol? (or/c #f string?))]
  [tell-input-observers! (-> element? element?)]))

(define (view-named name) (let ([e (registry-lookup 'view name)]) (and e (entry-value e))))
;; Its title, or #f when no part that is loaded has registered it.
(define (view-name name) (let ([v (view-named name)]) (and v (view-title v))))

;; ---- a part's view --------------------------------------------------------------------------------

;; The element that shows the view of that name, and another one when a part registers it anew or is ended. A described view is to be
;; shown in one place at a time: what tells that it changed is heard once.
(define (view-pane name)
  (define changes (registry-signal))
  (define now (computed (lambda () (signal-ref changes) (view-named name)) #:equal? eq?))
  (define (show v)
    (stack #:grow 1 #:clip-children? #t
           (cond [(not v) (text "The part that shows this is not loaded.")]
                 [(described? v) (described-element v)]
                 [else (built-element v)])))
  (signal-view #:grow 1 now show))

;; What went wrong is reported by the kernel, with the part's name.
(define (built-element v)
  (define el (with-handlers ([exn:fail? (lambda (_) #f)]) (call-view (element-view-build v))))
  (if (element? el) el (text (format "\u201c~a\u201d could not be shown." (view-title v)))))

;; The part is asked, and told of events, by a thread of the view's, one call after another, so that the window waits for neither.
(define (described-element v)
  (match-define (described _ describe on-event bell) v)
  (define shown (signal (column/data)))
  (define events (make-async-channel))
  (define el (description-view #:on-event (lambda (e) (async-channel-put events e)) shown))
  ;; Whether the part is still there. One that failed is reported, and the view stays as it was.
  (define (call-part-with proc . args)
    (with-handlers ([exn:fail:kernel:refused? (lambda (_) #f)]
                    [exn:fail? (lambda (_) #t)])
      (apply proc args)
      #t))
  (define (describe!) (call-part-with (lambda () (signal-post! shown (describe)))))
  (define (follow stop)
    (let loop ()
      (when (describe!)
        (match (sync (wrap-evt stop (lambda (_) 'stop)) (wrap-evt bell (lambda (_) 'changed)) events)
          ['stop (void)]
          ['changed
           (sleep least-pause)
           (let drain () (when (semaphore-try-wait? bell) (drain)))
           (loop)]
          [event (when (call-part-with on-event event) (loop))]))))
  (while-attached! el
    (lambda ()
      (define stop (make-semaphore))
      (thread (lambda () (follow (semaphore-peek-evt stop))))
      (lambda () (semaphore-post stop)))))
;; Seconds between two descriptions that the part asks for: about a frame.
(define least-pause 1/60)

;; ---- the keys -------------------------------------------------------------------------------------

;; el: an element of the window. While it is in one, the parts that watch the keyboard are told of each key pressed there, but not of
;; those typed into a field that hides what is typed. When they are slow, keys are left out and not kept waiting.
(define (tell-input-observers! el)
  (while-attached! el
    (lambda ()
      (define root (element-root-of el))
      (define presses (make-async-channel most-waiting))
      (define (hear type key mods)
        (when (and (memq type '(key-down key-up)) (pair? (registry-entries 'input-observer)) (not (hidden-field? (root-focused root))))
          (sync/timeout 0 (async-channel-put-evt presses (key-press type key mods))))
        #f)   ; the key goes on
      (define teller
        (thread (lambda ()
                  (let loop ()
                    (define press (async-channel-get presses))
                    (for ([e (in-list (registry-entries 'input-observer))])
                      (with-handlers ([exn:fail? void]) ((entry-value e) press)))   ; reported by the kernel
                    (loop)))))
      (root-add-key-hook! root hear)
      (lambda ()
        (root-remove-key-hook! root hear)
        (kill-thread teller)))))
(define most-waiting 200)
(define (hidden-field? el) (and el (memq 'protected (semantics-states (element-semantics el))) #t))
