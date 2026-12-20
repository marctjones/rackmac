#lang racket/base
;; Library's launch function on 'launch-documents-opened (4b, Library's move), with Session and Library loaded as the
;; app loads them (the loader: real ranks, crash recovery core first, Session 20, Library 30). A test runs no launch
;; point, so the point is run by hand with run-hook, which keeps the launch order.
;; - With a saved session and "skip the start screen" on: recover, then restore, then the skip, which finds the
;;   restored note open and opens nothing (the skip first would open the recent note as well).
;; - With no session: the skip opens the most recent note.
;; - After the launch has finished (a reload's re-run): neither restores nor skips.
;; - The heading-keyword setting, in Library's namespace, sets the Markdown library's keywords, and unloading Library
;;   puts the default back.
;; Loader only (rule 6): no Library or Session module is required here; their files are written through store.rkt.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/path
         "with-builtin-extensions.rkt"
         (only-in "../rackmac/recovery.rkt" recovery-decide! list-snapshots delete-snapshot! snapshot-id snapshot-buffer!)
         (only-in "../rackmac/hook.rkt" add-hook! remove-hook! run-hook set-launch-finished!)
         (only-in (submod "../rackmac/hook.rkt" for-tests) forget-launch!)
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/platform.rkt" config-dir)
         (only-in "../rackmac/store.rkt" store-set!)
         (only-in "../rackmac/editor.rkt" open-file! kill-buffer! visible-buffers new-buffer!)
         (only-in "../rackmac/buffer-api.rkt" insert-text)
         (only-in "../rackmac-markdown/ast.rkt" heading-keywords default-heading-keywords))

(define dir (make-temporary-directory "rackmac-lib-launch-order~a"))
(define a (build-path dir "Session note.md"))
(define b (build-path dir "Recent note.md"))
(display-to-file "# A\n" a)
(display-to-file "# B\n" b)
(define (str p) (path->string p))

;; Before the extensions load: the last session holds A, and B is the most recent note.
(define (write-session! paths)
  (store-set! (build-path (config-dir) "session.rktd") 'session
              (list (for/list ([p paths]) (list (str p) 0)) (and (pair? paths) (str (car paths))) (list (str dir)))))
(write-session! (list a))
(store-set! (build-path (config-dir) "recents.rktd") 'recents (list (list (str b) 1 0 #f)))

(define (close-all!) (for ([x (in-list (visible-buffers))]) (send x set-modified #f) (kill-buffer! x)))
(define (open-names) (sort (for/list ([x (in-list (visible-buffers))] #:when (send x get-path))
                             (path->string (file-name-from-path (send x get-path))))
                           string<?))

;; One run of the launch point; the log has 'recover when recovery asked, then the name of each file opened.
(define (launch!)
  (define log '())
  (define (note! x) (set! log (append log (list x))))
  (define spy (lambda (buf) (when (send buf get-path) (note! (path->string (file-name-from-path (send buf get-path)))))))
  (add-hook! 'after-open-file spy)
  (parameterize ([recovery-decide! (lambda (snaps) (note! 'recover) (for/list ([s snaps]) (cons (snapshot-id s) 'discard)))])
    (run-hook 'launch-documents-opened '()))
  (remove-hook! 'after-open-file spy)
  log)

(with-builtin-extensions '(session-and-file-changes library)
  (setting-set! 'library-folders (list (str dir)))
  (setting-set! 'restore-session #t)
  (setting-set! 'skip-start-screen #t)

  (test-case "recover, then the session's restore, then the skip, which finds a note open"
    (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))
    (close-all!)
    (define u (new-buffer! "untitled"))
    (insert-text "unsaved words" u)
    (snapshot-buffer! u)
    (kill-buffer! u)
    (check-equal? (launch!) '(recover "Session note.md") "the skip did not open the recent note")
    (check-equal? (open-names) '("Session note.md"))
    (close-all!))

  (test-case "with no session to restore, the skip opens the most recent note"
    (write-session! '())
    (check-equal? (launch!) '("Recent note.md"))
    (check-equal? (open-names) '("Recent note.md"))
    (close-all!))

  (test-case "after the launch has finished (a reload's re-run), nothing is restored or skipped"
    (write-session! (list a))
    (set-launch-finished!)
    (check-equal? (launch!) '())
    (check-equal? (open-names) '())
    (forget-launch!))

  (test-case "the heading-keyword setting, in Library's namespace, sets the Markdown library's keywords"
    (setting-set! 'heading-state-keywords "NOW LATER")
    (check-equal? (heading-keywords) '("NOW" "LATER"))))

(test-case "unloading Library puts the Markdown library's default keywords back"
  (check-equal? (heading-keywords) default-heading-keywords))
