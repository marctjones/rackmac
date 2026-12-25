#lang racket/base
;; When the part that writes a kind of file is off, because it failed too often, was turned off or its approval was withdrawn, what is open and unsaved
;; of that kind cannot be saved, nor have a recovery copy (#942). The window says so at once, and turns the part on again.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" action call-soon computed document-set-ids document-set-ref document-title document-unsaved element? signal-map signal-peek signal-ref window?)
         (only-in "../rally/rally-kit/info-bar.rkt" info-bar)
         "../rackmac-kernel/main.rkt" "approvals.rkt" "files.rkt" "part-name.rkt" "parts.rkt" "workspace.rkt")
(provide
 (contract-out
  ; Shown while a document has unsaved work and its part is off. The first gives the window, for its questions. The second is called when the part is
  ; on again: the button with the keyboard goes.
  [part-off-bar (-> (-> window?) (-> any) element?)]))

;; (cons view part) for the first such document, or #f
(define stranded
  (computed (lambda ()
              (for*/first ([view (in-list (signal-ref (document-set-ids files)))]
                           [d (in-value (document-set-ref files view))]
                           #:when (and d (signal-ref (document-unsaved d)))
                           [part (in-value (part-missing view))]
                           #:when part)
                (cons view part)))
            #:equal? equal?))
(define message
  (computed (lambda ()
              (define s (signal-ref stranded))
              (define d (and s (document-set-ref files (car s))))
              (if d
                  (format "\u201C~a\u201D cannot be saved while the part \u201C~a\u201D is off. Your changes are only in this window." (signal-ref (document-title d)) (part-name (cdr s)))
                  ""))))

(define (part-off-bar window on-again)
  (info-bar message #:kind 'caution #:visible? (signal-map (lambda (s) (and s #t)) stranded)
            #:action (action 'turn-on-missing-part "Turn On Part"
                             #:run (lambda ()
                                     (define s (signal-peek stranded))
                                     (when s (turn-on! s window on-again))))))

;; One of the person's is loaded as from the Parts window, which asks when what is in it was changed. Rackmac's own is loaded beside the window, since a large one takes a while.
(define coming #f)      ; the thread that loads one of Rackmac's own: another press while it does starts no second one
(define (turn-on! s window on-again)
  (define id (cdr s))
  (define own (findf (lambda (p) (eq? (own-part-id p) id)) (own-parts)))
  (define shipped (registry-lookup 'shipped-part id))
  (cond
    [own (load-with-approval! (own-part-path own) #:owner (window) #:on-allowed (lambda (_id) (on-again)))]
    [(and coming (not (thread-dead? coming))) (void)]
    [shipped
     (set! coming
      (thread
       (lambda ()
         (with-handlers ([exn:fail? (lambda (e) (say! (format "The part \u201C~a\u201D could not be turned on. ~a" (part-name id) (exn-message e))))])
           ((entry-value shipped))
           (call-soon on-again)))))]
    [else (void (run-from-window! (car s) 'show-parts))]))
(define (say! words) (call-soon (lambda () (change-workspace! (message-change (make-message words #:level 'warning))))))
