#lang racket/base
;; The Recover Documents dialog (#77), on Rally: one row per backup left behind, a Restore checkbox
;; on by default, and one OK button that applies every row's choice. Return and Escape answer as OK
;; does, wherever the keyboard is, and so does closing the window: nothing is discarded unless its
;; box was turned off. Nothing has the keyboard when the window opens, so a stray Space turns no
;; document's Restore off.
;;
;; The view is a function of the rows (`recovery-view`), so tests drive it headless, by keys and
;; clicks; `recovery-dialog` opens it in a window of its own on Rally's host and waits for the
;; answer (host.rkt's wait-for-answer), as a modal dialog does.
(require racket/contract/base
         "../../rally/signal.rkt" "../../rally/layout.rkt" "../../rally/controls/simple.rkt"
         "../../rally/element.rkt" "../../rally/theme/default.rkt"
         (only-in "../../rally/host/window.rkt" open-window window-close! window-closed?)
         (only-in "../host.rkt" wait-for-answer system-appearance))
(define row/c (list/c string? string?))   ; (list backup-id label)
(define decisions/c (listof (cons/c string? (or/c 'restore 'discard))))
(provide
 (contract-out
  [recovery-view (-> (listof row/c) #:done (-> decisions/c any) element?)]
  [recovery-dialog (-> (listof row/c) decisions/c)]))

(define (recovery-view rows #:done done)
  (define choices (for/list ([r (in-list rows)]) (cons (car r) (signal #t))))
  (define (answer)
    (done (for/list ([c (in-list choices)]) (cons (car c) (if (signal-ref (cdr c)) 'restore 'discard)))))
  (define ok (button "OK" #:style-class 'accent #:key 'ok #:action answer))
  (apply column #:padding 16 #:gap 10
         #:keys (hash 'enter answer 'escape answer)
         (text (if (= (length rows) 1)
                   "Rackmac closed before this document was saved:"
                   "Rackmac closed before these documents were saved:"))
         (append
          (for/list ([r (in-list rows)] [c (in-list choices)])
            (row #:gap 12 #:align 'center
                 (text (cadr r) #:grow 1)
                 (checkbox "Restore" #:checked? (signal-ref (cdr c)) #:key (string->symbol (car r))
                           #:on-change (lambda (on?) (signal-set! (cdr c) on?)))))
          (list (row #:gap 8 #:align 'center (column #:grow 1) ok)))))

(define (theme-for mode) (if (eq? mode 'dark) dark-theme light-theme))

(define (recovery-dialog rows)
  (wait-for-answer
   (lambda (done)
     (define w #f)
     (define answered? #f)
     (define (finish d)
       (unless answered?
         (set! answered? #t)
         (when (and w (not (window-closed? w))) (window-close! w))
         (done d)))
     (define view (recovery-view rows #:done finish))
     (set! w (open-window view #:title "Recover Documents" #:menu-bar? #f #:width 460 #:height (+ 120 (* 32 (length rows)))
                          #:theme (theme-for (system-appearance)) #:follow-appearance theme-for
                          #:on-close (lambda ()
                                       (finish (for/list ([r (in-list rows)]) (cons (car r) 'restore)))))))))
