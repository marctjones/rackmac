#lang racket/base
;; The row under the toolbar for what needs an answer (rackmac #966, #259): a part that was turned off because it kept failing, or one of the person's that
;; did not start. One at a time, the oldest first, with what can be done, what happened, and a way to put it aside. News goes to the status line.
(require racket/contract/base racket/list racket/path
         (only-in "../rally/rally/main.rkt" action button call-soon computed element? row signal signal-map signal-observe! signal-peek signal-ref signal-set! window?)
         (only-in "../rally/rally-kit/info-bar.rkt" info-bar)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/owner.rkt" loaded-owners) "panel.rkt" "part-off.rkt" "registry-changes.rkt" "workspace.rkt")
(provide
 (contract-out
  [needs-answer! (-> report? (or/c #f string?) void?)]      ; words: what the person is told of it, or #f. From any thread
  ;; on-gone: called when a button of it had the keyboard, and it goes.
  [trouble-bar (-> (-> window?) (-> any) element?)]))

;; part: its id. source: where it was loaded from. owner: what was loaded and turned off, or #f when it did not start. words: a sentence or two.
(struct trouble (part source owner words))
(define (trouble-stopped? t) (and (trouble-owner t) #t))
(define troubles (signal '()))    ; only the interface thread changes it

;; Whether it was loaded again, whoever did that. The one that was turned off can still be on its way out; and when the person's copy of one of Rackmac's
;; own is off, Rackmac's comes in its place under the same id.
(define (over? t)
  (for/or ([o (in-list (loaded-owners))]) (and (equal? (owner-source o) (trouble-source t)) (not (eq? o (trouble-owner t))))))

(define (needs-answer! r words)
  (define o (report-owner r))
  (define subject (report-subject r))
  (define new
    (cond [(not words) #f]
          [(eq? (report-detail r) 'turned-off) (trouble (owner-id o) (owner-source o) o words)]
          [(and (eq? (report-level r) 'load-failed) (path-string? subject)) (trouble (string->symbol (path->string (file-name-from-path subject))) subject #f words)]
          [else #f]))
  (when new
    (call-soon (lambda () (unless (over? new) (signal-set! troubles (append (without (trouble-part new)) (list new)))))))
  (void))
(define (without part) (filter-not (lambda (t) (eq? (trouble-part t) part)) (signal-peek troubles)))
(define (forget! part) (void (signal-set! troubles (without part))))

(define (look-again!)
  (define all (signal-peek troubles))
  (when (ormap over? all) (void (signal-set! troubles (filter-not over? all)))))
(void (signal-observe! (registry-signal) (lambda (_) (call-soon look-again!))))

;; The bar about a document that cannot be saved (part-off.rkt) says it already for that one's part.
(define shown (computed (lambda () (findf (lambda (t) (not (eq? (trouble-part t) (stranded-part)))) (signal-ref troubles)))))

(define (trouble-bar window on-gone)
  (define (doing do!) (lambda () (let ([t (signal-peek shown)]) (when t (do! t)))))
  (define (front) (active-view (signal-peek workspace-signal)))
  (define (answer! t)
    (if (trouble-stopped? t)
        (turn-part-on! (trouble-part t) (front) window on-gone)
        (void (run-from-window! (front) 'show-parts))))
  (define (details! _t)
    (unless (panel-in-front? (shown-layout (signal-peek workspace-signal)) 'activity) (void (run-from-window! (front) 'show-panel 'activity))))
  (define (put-aside! t) (forget! (trouble-part t)) (on-gone))
  (define stopped? (signal-map (lambda (t) (and t (trouble-stopped? t))) shown))
  (row #:gap 8 #:align 'center #:visible? (signal-map (lambda (t) (and t #t)) shown)
       (info-bar (signal-map (lambda (t) (if t (trouble-words t) "")) shown) #:kind 'caution #:grow 1 #:on-dismiss (doing put-aside!)
                 #:action (action 'answer-trouble "Details" #:run (doing details!)))
       (button "Turn On Part" #:visible? stopped? #:action (doing answer!))
       (button "Show Parts" #:visible? (signal-map (lambda (t) (and t (not (trouble-stopped? t)))) shown) #:action (doing answer!))))
