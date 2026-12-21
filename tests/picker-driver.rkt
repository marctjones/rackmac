#lang racket/base
;; Drives the real picker (rackmac/picker.rkt), a Rally window (tests run it on the headless host:
;; require headless-host.rkt first): polls on the host's timers until a picker is open, hands its
;; session (a picker-session%) to the script, and has a watchdog that presses Escape in any picker
;; still open, so a regression fails instead of hanging. No fixed sleeps.
;;
;; The polls and the watchdog go on Rally's own loop (rally/host/window.rkt's call-after), the loop
;; the picker waits in (wait-for-answer), never through rackmac/host.rkt: when a test loads the
;; racket/gui shell, gui-host.rkt routes host.rkt's call-after to racket/gui's timer% (set-event-loop!,
;; rackmac#792), whose events never run while the picker's wait turns Rally's loop, so neither the
;; script nor the watchdog would ever run (rackmac#824).
;;
;;   (run-picker thunk script)          script: session -> any, run once, on the first picker
;;   (run-picker-stages thunk scripts)  each script runs when the picker's field label changes
(require racket/class "../rackmac/picker.rkt" (only-in "../rally/host/window.rkt" call-after))
(provide run-picker run-picker-stages)

(define (run-picker thunk script #:watchdog-ms [ms 8000])
  (run-picker-stages thunk (list script) #:watchdog-ms ms #:by-label? #f))

(define (run-picker-stages thunk scripts #:watchdog-ms [ms 8000] #:by-label? [by-label? #t])
  (define left scripts)
  (define last-label (gensym))
  (define over? #f)
  (define (poll)
    (unless over?
      (define p (current-picker))
      (when (and p (pair? left))
        (define label (send p get-field-label))
        (unless (and by-label? (equal? label last-label))
          (set! last-label label)
          (define script (car left))
          (set! left (cdr left))
          (script p)))
      (call-after 30 poll)))
  ;; repeats, so a picker that comes back is closed too if a regression stops the scripts
  (define (watch)
    (unless over?
      (define p (current-picker))
      (when p (send p key! 'escape))
      (set! cancel-watchdog (call-after ms watch))))
  (define cancel-watchdog (call-after ms watch))
  (call-after 30 poll)
  (dynamic-wind void thunk (lambda () (set! over? #t) (cancel-watchdog))))
