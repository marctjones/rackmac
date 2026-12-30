#lang racket/base
;; What a part shows on whole displays, such as a talk and its notes (docs/SLIDES.md). A part opens no windows, so this does, by the libraries that name it. The person can
;; close each, Stop works in each, and Rally closes them when the part that opened them ends, since they are its custodian's. The displays stay on meanwhile.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" element? focus! host-screen-work open-window screens window-close! window-closed? window-set-fullscreen! window?)
         (only-in "../rally/rally/draw.rkt" rect-h rect-w) (only-in "../rally/rally/system.rkt" keep-awake! let-sleep!)
         "look.rkt" "stop.rkt")
(provide
 (contract-out
  [display-count (-> exact-positive-integer?)]
  ;; Each page: its title, what it shows, on which display, from 0, which is the main one, and what there gets the keyboard. The first covers its display, and has the keyboard
  ;; at last. on-close: called once, when one of them is closed; the others are closed then too.
  [open-full-screen! (-> (non-empty-listof (list/c string? element? exact-nonnegative-integer? element?)) #:on-close (-> any) full-screen?)]
  [full-screen? (-> any/c boolean?)]
  [close-full-screen! (-> full-screen? void?)]
  ;; for tests
  [full-screen-windows (-> full-screen? (listof window?))]
  [full-screens (-> (listof full-screen?))]))                             ; that are open, the last one first

(struct full-screen ([windows #:mutable] [open? #:mutable] on-close awake))
(define all '())
(define (full-screens) (filter (lambda (its) (not (andmap window-closed? (full-screen-windows its)))) all))
(define (display-count) (length (screens)))

(define (open-full-screen! pages #:on-close on-close)
  (define its (full-screen '() #t on-close (keep-awake! #:reason "Showing slides")))
  (define (open-page page)
    (define-values (title shows display) (values (first page) (second page) (third page)))
    (define work (host-screen-work (list-ref (screens) display)))
    (define w
      (open-window (hear-stop! shows) #:title title #:screen display #:x 0 #:y 0 #:width (rect-w work) #:height (rect-h work) #:menu-bar? #f #:follow-appearance window-theme
                    #:on-close (lambda () (end! its w))))
    w)
  ;; the first comes last, so that it is in front
  (define windows (reverse (map open-page (reverse pages))))
  (set-full-screen-windows! its windows)
  (set! all (cons its all))
  (for ([page (in-list (reverse pages))] [w (in-list (reverse windows))]) (focus! (fourth page) w))
  (window-set-fullscreen! (first windows) #t #:screen (third (first pages)))
  its)
(define (close-full-screen! its) (end! its))

(define (end! its [closing #f])
  (when (full-screen-open? its)
    (set-full-screen-open?! its #f)
    (set! all (remq its all))
    (let-sleep! (full-screen-awake its))
    (for ([w (in-list (full-screen-windows its))]) (unless (or (eq? w closing) (window-closed? w)) (window-close! w)))
    (void ((full-screen-on-close its)))))
