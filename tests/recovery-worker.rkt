#lang racket/base
;; Headless subprocess core for #78 (the crash-and-kill test): no window, not even
;; app.rkt's make-main-frame -- just the editor model plus recovery.rkt's hooks. This is the
;; "headless core entry point" DEVELOPMENT.md asks for, so an automated agent never has to
;; launch the real GUI (even backgrounded) to prove a crash recovers unsaved text. Driven only
;; from tests/crash-test.rkt, as a subprocess with RACKMAC_HOME already set in its environment. A test driver, so it
;; lives in tests/, not in the core (fast path decisions §7, §10):
;;
;;   racket tests/recovery-worker.rkt edit <path> <text> <interval-seconds>
;;     Opens <path> (creating it if it doesn't exist yet), inserts <text>, waits for the
;;     autosave timer to write a snapshot, prints "autosaved <kind>" and blocks -- so the test can
;;     send SIGKILL to this very process mid-block, exactly like a real crash. <kind> is "engine"
;;     for a tab whose document is text in the engine, else "text".
;;   racket tests/recovery-worker.rkt recover
;;     Restores every snapshot found under RACKMAC_HOME's recovery/ directory (as the real
;;     launch dialog would with every document checked) and prints each restored document's
;;     text, framed by markers that survive an embedded newline, after a line naming its kind.
;;
;; The engine's Language (lang-plain-text.rkt) is loaded, as app.rkt loads it, so a plain-text file
;; opens in the engine here too; text goes in and comes out through the document.
(require "no-front.rkt")   ; first: this process must never take keyboard focus either

(module+ main
  (require racket/class racket/gui/base "../rackmac/gui-host.rkt"   ; racket/gui's loop runs the autosave timer
           "../rackmac/editor.rkt" "../rackmac/recovery.rkt" "../rackmac/settings.rkt"
           "../rackmac/lang-plain-text.rkt"
           (only-in "../rackmac/buffer-caret.rkt" buffer-text text-model-document))
  (define (kind b) (if (text-model-document b) "engine" "text"))

  (define (recover-all snaps) (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))

  (define args (current-command-line-arguments))
  (case (vector-ref args 0)
    [("edit")
     (define path (vector-ref args 1))
     (define text (vector-ref args 2))
     (define interval (string->number (vector-ref args 3)))
     (enable-autosave-recovery!)
     (setting-set! 'autosave-interval interval)
     (define b (open-file! path))
     (define d (text-model-document b))
     (send d insert text)
     (let wait-for-autosave ()
       (unless (buffer-recovery-id b) (sleep/yield 0.05) (wait-for-autosave)))
     (printf "autosaved ~a\n" (kind b))
     (flush-output)
     (let block-until-killed () (sleep/yield 1) (block-until-killed))]
    [("recover")
     (parameterize ([recovery-decide! recover-all]) (recover-on-launch!))
     (for ([b (in-list (all-buffers))] #:when (send b is-modified?))
       (printf "---RECOVERED---\n~a\n~a\n---END---\n" (kind b) (buffer-text b)))
     (flush-output)]
    [else (eprintf "usage: recovery-worker.rkt (edit <path> <text> <interval>) | recover\n") (exit 1)]))
