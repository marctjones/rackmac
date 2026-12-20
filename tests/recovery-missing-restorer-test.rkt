#lang racket/base
;; A backup whose Language cannot restore it (its extension failed or was left out), by launch (Session and file
;; changes lane, step 2). On a launch where some built-in failed or was left out (RACKMAC_BUILTINS): the backup is not
;; offered and stays on disk, and a restore that raises keeps its file. On every other launch today's behaviour stands:
;; a missing Language falls back to plain text, and a restore that raises moves the backup aside.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))
(require rackunit racket/file racket/class racket/list racket/gui/base
         "../rackmac/recovery.rkt" "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/owner.rkt"
         "../rackmac/backup-restorers.rkt" "../rackmac/platform.rkt"
         (only-in "../rackmac/buffer-api.rkt" buffer-substring buffer-length)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

(define dir (make-temporary-file "rackmac-missing-restorer~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string (build-path dir "config"))))
(define (clear-recovery!) (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s))))
(define (snapshot-for id) (findf (lambda (s) (equal? (snapshot-id s) id)) (list-snapshots)))
(define (corrupt-files)
  (filter (lambda (p) (regexp-match? #rx"[.]corrupt-" (path->string p))) (directory-list (recovery-dir))))

;; The Language of an extension that may be loaded or not: its mode and its backup restorer go when it unloads.
(define text-restorer (backup-restorer-ref 'text-mode))
(define (load-language! restore)
  (define e (make-extension 'sfc-lang))
  (parameterize ([current-extension e])
    (register-mode! 'sfc-ext-mode #:parent 'text-mode #:label "Ext (test)")
    (register-backup-restorer! 'sfc-ext-mode restore))
  e)
(define (backed-up-tab-in-ext-mode! text)
  (define e (load-language! text-restorer))
  (define b (new-buffer! "ext-note" #:mode 'sfc-ext-mode))
  (send (engine-document-of b) insert text)
  (snapshot-buffer! b)
  (define id (buffer-recovery-id b))
  (kill-buffer! b)
  (unload-extension! e)                       ; its extension is gone now
  id)
(define (recover! answer)
  (define offered '())
  (parameterize ([recovery-decide! (lambda (snaps)
                                     (set! offered (map snapshot-id snaps))
                                     (for/list ([s snaps]) (cons (snapshot-id s) answer)))])
    (recover-on-launch!))
  offered)
(define (tab-with-text t) (for/or ([b (in-list (visible-buffers))])
                            (and (equal? (buffer-substring 0 (buffer-length b) b) t) b)))
(define (close-all!) (for ([b (in-list (visible-buffers))]) (send b set-modified #f) (kill-buffer! b)))

(define (launch-with-all-built-ins!) (putenv "RACKMAC_BUILTINS" ""))
(define (launch-with-one-left-out!) (putenv "RACKMAC_BUILTINS" "-sfc-lang"))

(test-case "a built-in left out, its Language missing: the backup is not offered, stays on disk, opens no tab"
  (clear-recovery!)
  (define id (backed-up-tab-in-ext-mode! "ext words"))
  (launch-with-one-left-out!)
  (define tabs (length (visible-buffers)))
  (check-equal? (recover! 'restore) '() "not offered")
  (check-not-false (snapshot-for id) "still on disk")
  (check-equal? (length (visible-buffers)) tabs "no tab opened for it"))

(test-case "every built-in loaded, the Language missing: today's fallback offers it as plain text"
  (launch-with-all-built-ins!)
  (define id (snapshot-id (car (list-snapshots))))
  (check-equal? (recover! 'restore) (list id) "offered")
  (check-not-false (tab-with-text "ext words") "it came back as text")
  (check-not-false (snapshot-for id) "the file stays until the restored document is saved or discarded")
  (close-all!)
  (clear-recovery!))

(test-case "offered once the extension loads"
  (clear-recovery!)
  (define id (backed-up-tab-in-ext-mode! "back again"))
  (launch-with-one-left-out!)
  (check-equal? (recover! 'restore) '() "not offered while it is missing")
  (define e (load-language! text-restorer))      ; the extension starts, as on the next good launch
  (check-equal? (recover! 'restore) (list id) "offered now")
  (define b (tab-with-text "back again"))
  (check-not-false b)
  (check-eq? (send b get-mode) 'sfc-ext-mode "in its own Language")
  (close-all!)
  (unload-extension! e)
  (clear-recovery!))

(test-case "a restore that raises on a launch with a built-in left out keeps its file"
  (clear-recovery!)
  (define e (load-language! (lambda args (error 'restore "no way back"))))
  (define b (new-buffer! "ext-note" #:mode 'sfc-ext-mode))
  (send (engine-document-of b) insert "keep me")
  (snapshot-buffer! b)
  (define id (buffer-recovery-id b))
  (kill-buffer! b)
  (launch-with-one-left-out!)
  (check-equal? (recover! 'restore) (list id) "its Language is there, so it is offered")
  (check-not-false (snapshot-for id) "the file is kept")
  (check-equal? (corrupt-files) '() "and not moved aside")
  ;; the half-made tab does not own it: closing it must not delete the file
  (enable-autosave-recovery!)
  (close-all!)
  (check-not-false (snapshot-for id) "closing the leftover tab did not delete it")
  (unload-extension! e)
  (clear-recovery!))

(test-case "a restore that raises on a launch with every built-in loaded moves the backup aside"
  (clear-recovery!)
  (for ([f (corrupt-files)]) (delete-file (build-path (recovery-dir) f)))
  (define e (load-language! (lambda args (error 'restore "no way back"))))
  (define b (new-buffer! "ext-note" #:mode 'sfc-ext-mode))
  (send (engine-document-of b) insert "move me")
  (snapshot-buffer! b)
  (define id (buffer-recovery-id b))
  (kill-buffer! b)
  (launch-with-all-built-ins!)
  (check-equal? (recover! 'restore) (list id))
  (check-false (snapshot-for id) "no longer in the offer")
  (check-equal? (length (corrupt-files)) 1 "moved aside, as today")
  (close-all!)
  (unload-extension! e))
