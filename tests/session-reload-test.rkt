#lang racket/base
;; A reload of session-and-file-changes after the real launch does not restore the last session a second time.
;; The loader re-runs a reloaded extension's functions for the launch points already passed (hook.rkt's
;; run-passed-launch-points!), so restore-session-on-launch! runs again; it must find launch-finished? and only turn
;; saving on (ext/session-and-file-changes/session.rkt, its guard). Loader only (rule 6): the extension is never
;; required by path here.
(require "no-front.rkt")        ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))
(require rackunit racket/file racket/class
         "../rackmac/eval.rkt" "../rackmac/owner.rkt" "../rackmac/editor.rkt" "../rackmac/store.rkt"
         "../rackmac/platform.rkt"
         (only-in "../rackmac/hook.rkt" run-launch-point! set-launch-finished! launch-finished?)
         (only-in (submod "../rackmac/hook.rkt" for-tests) forget-launch!))

(define dir (make-temporary-directory "rackmac-session-reload~a"))
(define note (build-path dir "note.md"))
(display-to-file "# A note\n\nfrom the last session\n" note)

;; The session file as save-session! writes it: one document, front, no Library folders.
(define (write-session!)
  (store-set! (build-path (config-dir) "session.rktd") 'session
              (list (list (list (path->string note) 0)) (path->string note) '())))
(define (note-open?)
  (for/or ([b (in-list (visible-buffers))]) (equal? (send b get-path) note)))
(define (close-all!) (for ([b (in-list (visible-buffers))]) (send b set-modified #f) (kill-buffer! b)))
(define (loaded-sfc) (for/first ([e (in-list (loaded-extensions))] #:when (equal? (extension-name e) "session-and-file-changes")) e))

(test-case "a reload after launch runs the launch functions again but does not restore the session twice"
  (forget-launch!)
  (close-all!)
  (check-equal? (map extension-name (load-builtin-extensions! #:only '(session-and-file-changes)))
                '("session-and-file-changes"))
  (dynamic-wind
   void
   (lambda ()
     ;; the real launch: the documents point passes (recorded), the session is restored, then launch is finished
     (write-session!)
     (run-launch-point! 'launch-documents-opened '())
     (check-true (note-open?) "the launch restored the session (else this test proves nothing)")
     (set-launch-finished!)
     ;; closing the note saves an empty session (saving is on now): put the note back in it, as if the app had
     ;; been quit with it open, so a second restore would reopen it
     (close-all!)
     (write-session!)
     (check-false (note-open?))
     ;; Reload: the loader re-runs launch-documents-opened for the new instance
     (define again (reload-extension! (loaded-sfc)))
     (check-equal? (map extension-name again) '("session-and-file-changes") "the reload loaded it again")
     (check-true (launch-finished?))
     (check-false (note-open?) "the reload did not restore the session a second time"))
   (lambda ()
     (define e (loaded-sfc))
     (when e (unload-extension! e))
     (close-all!)
     (forget-launch!))))
