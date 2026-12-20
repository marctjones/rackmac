#lang racket/base
;; The launch functions of crash recovery (core) and of the session and file-change extension (Feature moves, Session
;; and file changes lane): all-or-nothing enables, recover before restore, a launch function that raises is recorded,
;; and a re-run of the launch does not restore the session twice.
;; Tests run no launch point, so each is run by hand.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))
(require rackunit racket/file racket/class racket/list racket/gui/base
         "../rackmac/recovery.rkt" "../rackmac/ext/session-and-file-changes/session.rkt"
         "../rackmac/editor.rkt" "../rackmac/hook.rkt" "../rackmac/settings.rkt" "../rackmac/platform.rkt"
         "../rackmac/ext/library/folders.rkt"                   ; defines the library-folders setting session.rkt reads
         (only-in "../rackmac/buffer-api.rkt" insert-text))

(define dir (make-temporary-file "rackmac-session-launch~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string (build-path dir "config"))))
(define (clear-recovery!) (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s))))
(define (close-all!) (for ([b (in-list (visible-buffers))]) (send b set-modified #f) (kill-buffer! b)))

(test-case "add-hooks-or-none! takes back what it added when a later one raises, and raises on"
  (define n 0)
  (define (bump . _) (set! n (add1 n)))
  (check-exn exn:fail? (lambda () (add-hooks-or-none! (list (list 'sfc-test-hook bump) '()))))
  (run-hook 'sfc-test-hook)
  (check-equal? n 0 "the first hook was not left running"))

(test-case "a launch function whose enable raises part-way is recorded and leaves no hook behind"
  (define n 0)
  (define (bump . _) (set! n (add1 n)))
  (define (broken-enable!) (add-hooks-or-none! (list (list 'sfc-test-hook-2 bump) '())))
  (define before (length (failed-launch-handlers)))
  (add-hook! 'launch-enable broken-enable!)
  (run-hook 'launch-enable)                       ; the real enables run too (they only add hooks)
  (remove-hook! 'launch-enable broken-enable!)
  (run-hook 'sfc-test-hook-2)
  (check-equal? n 0)
  (check-equal? (length (failed-launch-handlers)) (add1 before) "the failure is recorded, launch went on"))

(test-case "launch-documents-opened runs recover, then restore"
  (clear-recovery!)
  (define lib (build-path dir "notes"))
  (make-directory* lib)
  (define p (build-path lib "kept.txt"))
  (display-to-file "kept" p #:exists 'truncate)
  (setting-set! 'library-folders (list (path->string lib)))
  (close-all!)
  (define opened (open-file! p))
  (save-session!)
  (kill-buffer! opened)
  (define u (new-buffer! "untitled"))
  (insert-text "unsaved words" u)
  (snapshot-buffer! u)
  (kill-buffer! u)
  (define log '())
  (define (note! x) (set! log (append log (list x))))
  (define spy (lambda (b) (note! 'restore)))
  (add-hook! 'after-open-file spy)
  (parameterize ([recovery-decide! (lambda (snaps) (note! 'recover) (for/list ([s snaps]) (cons (snapshot-id s) 'discard)))])
    (run-hook 'launch-documents-opened '()))
  (remove-hook! 'after-open-file spy)
  (check-equal? log '(recover restore))
  (close-all!))

;; Last: the launch is finished from here on (stub: hook.rkt's launch-finished?; GATE part 2's replaces it).
(test-case "after the launch has finished, the restore function does not restore the session again"
  (define lib (build-path dir "notes"))
  (define p (build-path lib "kept.txt"))
  (close-all!)
  (define b (open-file! p))
  (save-session!)
  ;; closing the tab would save an empty session over it (the enables ran above): put the saved one back after
  (define session-file (build-path (config-dir) "session.rktd"))
  (define saved (file->bytes session-file))
  (kill-buffer! b)
  (call-with-output-file session-file #:exists 'truncate (lambda (o) (write-bytes saved o)))
  (setting-set! 'restore-session #t)
  (restore-session-on-launch! '())
  (check-equal? (length (visible-buffers)) 1 "before the launch is finished it restores")
  (close-all!)
  (call-with-output-file session-file #:exists 'truncate (lambda (o) (write-bytes saved o)))
  (set-launch-finished!)
  (restore-session-on-launch! '())
  (check-equal? (visible-buffers) '() "a re-run (reload, a late load) restores nothing"))
