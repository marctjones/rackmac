#lang racket/base
;; Headless subprocess core for #78 (the crash-and-kill test): no window, not even
;; app.rkt's make-main-frame -- just the editor model plus recovery.rkt's hooks. This is the
;; "headless core entry point" DEVELOPMENT.md asks for, so an automated agent never has to
;; launch the real GUI (even backgrounded) to prove a crash recovers unsaved text. Driven only
;; from tests/crash-test.rkt, as a subprocess with RACKMAC_HOME already set in its environment:
;;
;;   racket rackmac/recovery-worker.rkt edit <path> <text> <interval-seconds>
;;     Opens <path> (creating it if it doesn't exist yet), inserts <text>, waits for the
;;     autosave timer to write a snapshot, prints "autosaved <kind>" and blocks -- so the test can
;;     send SIGKILL to this very process mid-block, exactly like a real crash. <kind> is "engine"
;;     for a tab in the new text engine (a plain-text file, the default; RACKMAC_TEXT_ENGINE=0 turns it off), else "text".
;;   racket rackmac/recovery-worker.rkt recover
;;     Restores every snapshot found under RACKMAC_HOME's recovery/ directory (as the real
;;     launch dialog would with every document checked) and prints each restored document's
;;     text, framed by markers that survive an embedded newline, after a line naming its kind.
;;
;; The engine's Language (lang-plain-text.rkt) is loaded, as app.rkt loads it, so with
;; the engine on (the default) a plain-text file opens in the new engine here too; text goes in and comes
;; out through the document, never the tab's (empty, locked) text%.
(require "no-front.rkt")
;; `void`d because a script run directly by `racket file.rkt` (unlike a required module)
;; prints every non-void top-level result, and register-process-global returns one.
(void (enable-no-front!))   ; belt and braces: this process must never take keyboard focus either

(module+ main
  (require racket/class racket/gui/base "editor.rkt" "recovery.rkt" "settings.rkt"
           "lang-plain-text.rkt"
           (only-in "buffer-caret.rkt" buffer-text text-model-document))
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
     (if d (send d insert text) (send b insert text))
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
