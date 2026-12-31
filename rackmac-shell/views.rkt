#lang racket/base
;; The views of parts (docs/ELEMENTS.md), each in a place of its own that clips it, and what the parts that watch the
;; keyboard are told. Requiring this offers parts the libraries they draw with.
(require racket/async-channel racket/contract/base racket/match
         (only-in "../rally/rally/main.rkt" call-soon element? signal signal-observe! signal-post! signal-view-child stack text)
         (only-in "../rally/rally/owners.rkt" owned-view)
         (only-in "../rally/rally/element.rkt" element-descendants element-owner element-root-of element-semantics root-add-key-hook! root-focused root-remove-key-hook! semantics-states)
         (only-in "../rally/rally/description.rkt" column/data description-view)
         "../rackmac-elements/main.rkt" "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" call-view handed-over?) (only-in "offered.rkt") (only-in "../rackmac-elements/owners.rkt" element-after-layout! while-attached!))
(provide
 (contract-out
  [view-element (->* (view?) (#:on-described (-> element? any)) element?)]
  [tell-input-observers! (-> element? element?)]))


;; ---- a part's view --------------------------------------------------------------------------------

;; The element for a view that a part gave, clipped to its own place. A described view is empty until the part has described it: then
;; on-described is given the element, laid out with what is in it. One is to be shown in one place at a time: what tells that it changed is
;; heard once.
(define (view-element v #:on-described [on-described void])
  (cond [(described? v) (in-its-place (described-element v on-described))]
        [(apart-view? v) (in-its-place ((apart-view-build v)))]
        [else (built-element v)]))
(define (in-its-place el) (stack #:grow 1 #:clip-children? #t el))

;; What went wrong is reported by the kernel, with the part's name. A view of the window's own, as in month-panel.rkt, is made without it.
(define (built-element v)
  (define build (element-view-build v))
  (define el (if (handed-over? build) (with-handlers ([exn:fail? (lambda (_) #f)]) (call-view build)) (build)))
  (cond [(not (element? el)) (in-its-place (text (format "\u201c~a\u201d could not be shown." (view-title v))))]
        ;; Rally keeps what the part's code finds in the window to this view, and clips it.
        [(element-owner el) => (lambda (its) (owned-view #:grow 1 its (lambda () el)))]
        [else (in-its-place el)]))

;; The part is asked, and told of events, by a thread of the view's, one call after another, so that the window waits for neither.
(define (described-element v on-described)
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
      (define unobserve
        (signal-observe! shown (lambda (_)
                                 (unobserve)
                                 ;; At the loop's next turn, since this may be inside a frame whose layout did not see it yet.
                                 (call-soon (lambda ()
                                              (if (pair? (element-descendants (signal-view-child el)))
                                                  (on-described el)
                                                  (element-after-layout! el (lambda () (on-described el)))))))))
      (thread (lambda () (follow (semaphore-peek-evt stop))))
      (lambda ()
        (unobserve)
        (semaphore-post stop))))
  el)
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
      (define gone (make-semaphore))
      (void
        (thread (lambda ()
                  (let loop ()
                    (define press (sync presses (wrap-evt gone (lambda (_) #f))))
                    (when press
                      (for ([e (in-list (registry-entries 'input-observer))])
                        (with-handlers ([exn:fail? void]) ((entry-value e) press)))   ; reported by the kernel
                      (loop))))))
      (root-add-key-hook! root hear)
      (lambda ()
        (root-remove-key-hook! root hear)
        ;; not kill-thread: the window may be closed by a command, whose custodian is not the one this began in
        (semaphore-post gone)))))
(define most-waiting 200)
(define (hidden-field? el) (and el (memq 'protected (semantics-states (element-semantics el))) #t))
