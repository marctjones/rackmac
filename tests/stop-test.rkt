#lang racket/base
;; Stop (A3, #615): a command that runs too long gets a Stop window with its own event loop; Stop breaks the
;; command, and the document it started in goes back to how it was before it ran (rackmac/stop.rkt,
;; command.rkt's request-stop!).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file (only-in racket/gui/base queue-callback current-eventspace make-eventspace)
         "../rackmac/command.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/hook.rkt"
         "../rackmac/lang-plain-text.rkt" "../rackmac/stop.rkt" (submod "../rackmac/stop.rkt" for-tests)
         "../rackmac/text-engine/document.rkt" (only-in "../rackmac-text/state.rkt" editor-state-string))

(define f (make-main-frame))                ; hidden: show is never called
(define dir (make-temporary-file "stop-~a" 'directory))
(define p (build-path dir "letter.txt"))
(display-to-file "Dear Sir,\n" p #:exists 'truncate)
(define b (open-file! p))
(set-current-buffer! b)
(define d (engine-document-of b))
(define (text) (editor-state-string (send d current-state)))

(define said '())
(add-hook! 'echo (lambda (s) (set! said (cons s said))))

;; Commits one edit, opens a group and edits in it, then never returns.
(register-command! 'st-loop
                   (lambda ()
                     (send d insert "Committed. " 0)
                     (send d begin-edit-sequence)
                     (send d insert "In a group. " 0)
                     (let loop ([n 0]) (loop (add1 n)))))

(test-case "a command that never returns is stopped, and its document is as it was"
  (set-stop-after-ms! 100)
  (check-equal? (text) "Dear Sir,\n")
  (define seen-window #f)
  (define stopper
    (thread (lambda ()
              (let wait ([n 0])
                (unless (or (stop-window-shown?) (> n 100)) (sleep 0.05) (wait (add1 n))))
              (set! seen-window (stop-window-shown?))
              (check-eq? (running-command) 'st-loop "the command is the one running")
              (check-true (request-stop!) "a stop was requested")
              (check-false (request-stop!) "a second request while it stops does nothing"))))
  (run-command 'st-loop)                     ; returns once stopped
  (thread-wait stopper)
  (check-true seen-window "the Stop window showed while it ran")
  (check-false (running-command) "nothing is running")
  (check-equal? (text) "Dear Sir,\n" "the group was dropped and the committed edit undone")
  (check-false (send d in-edit-group?) "no group is left open")
  (check-true (send d can-redo?) "what it undid can be redone")
  (check-regexp-match #rx"^Stopped St Loop; the document is as it was before it ran" (car said))
  (let wait ([n 0]) (when (and (stop-window-shown?) (< n 40)) (sleep 0.05) (wait (add1 n))))
  (check-false (stop-window-shown?) "the window goes when the command ends"))

(test-case "a quick command never sees the window, and request-stop! with nothing running is #f"
  (register-command! 'st-quick (lambda () (send d insert "x" 0)))
  (run-command 'st-quick)
  (check-false (stop-window-shown?))
  (check-false (request-stop!))
  (check-equal? (text) "xDear Sir,\n"))


(test-case "a command the window's own event loop runs (a key, a menu) is stopped the same way"
  ;; an eventspace of its own: this test's main thread is the first eventspace's handler, which runs a callback
  ;; only when it yields
  (define done (make-semaphore 0))
  (parameterize ([current-eventspace (make-eventspace)])
    (queue-callback (lambda () (run-command 'st-loop) (semaphore-post done))))
  (let wait ([n 0]) (unless (or (running-command) (> n 100)) (sleep 0.02) (wait (add1 n))))
  (sleep 0.2)
  (check-true (request-stop!))
  (check-not-false (sync/timeout 5 done) "the event loop is free again")
  (check-equal? (text) "xDear Sir,\n"))

(delete-directory/files dir)
