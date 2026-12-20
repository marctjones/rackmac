#lang racket/base
;; Session restore (#89): a real save, a simulated restart (every document closed, the store
;; read again from disk), then restore. Covers cursors, tab order, the front tab, a file that
;; disappeared meanwhile, a changed Library folder, the off switch, and files named on launch.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/file racket/class racket/list racket/path
         "../rackmac/ext/session-and-file-changes/session.rkt" "../rackmac/editor.rkt" "../rackmac/hook.rkt" "../rackmac/settings.rkt"
         "../rackmac/ext/library/folders.rkt"   ; defines the library-folders setting
         (only-in "../rackmac/buffer-api.rkt" set-buffer-selection! buffer-selection-start))

(define dir (make-temporary-file "rackmac-session~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string (build-path dir "config"))))
(define lib1 (build-path dir "lib1"))
(define lib2 (build-path dir "lib2"))
(make-directory* lib1) (make-directory* lib2)
(define (mk! d name text) (let ([p (build-path d name)]) (display-to-file text p #:exists 'truncate) p))
(define (names) (map (lambda (b) (send b get-name)) (visible-buffers)))
(define (close-all!) (for ([b (in-list (visible-buffers))]) (kill-buffer! b)))

(define a (mk! lib1 "a.md" "alpha alpha alpha"))
(define b (mk! lib1 "b.md" "bravo bravo bravo"))
(define c (mk! lib2 "c.txt" "charlie charlie"))
(setting-set! 'library-folders (list (path->string lib1)))

(define (open-three!)
  (define ba (open-file! a)) (define bb (open-file! b)) (define bc (open-file! c))
  (set-buffer-selection! 6 6 ba) (set-buffer-selection! 12 12 bb) (set-buffer-selection! 3 3 bc)
  (set-current-buffer! bb)
  (list ba bb bc))

(test-case "saving then restoring brings back the tabs in order, the cursors and the front tab"
  (close-all!)
  (open-three!)
  (save-session!)
  (close-all!)
  (check-equal? (names) '())
  (define r (restore-session!))
  (check-equal? (names) '("a.md" "b.md" "c.txt"))
  (check-equal? (map (lambda (x) (buffer-selection-start x)) (visible-buffers)) '(6 12 3))
  (check-equal? (send (current-buffer) get-name) "b.md")
  (check-equal? (restored-missing r) '())
  (check-false (restored-folders-changed? r)))

(test-case "the saved file really is on disk and an unreadable one means no session, not a crash"
  (check-true (file-exists? (build-path dir "config" "session.rktd")))
  (define-values (es act fs) (load-session))
  (check-equal? (length es) 3)
  (display-to-file "garbage ((" (build-path dir "config" "session.rktd") #:exists 'truncate)
  (define-values (es2 act2 fs2) (load-session))
  (check-equal? es2 '()))

(test-case "a file that vanished is skipped, said once, and the rest still come back"
  (close-all!)
  (open-three!)
  (save-session!)
  (close-all!)
  (delete-file b)
  (define r (restore-session!))
  (check-equal? (names) '("a.md" "c.txt"))
  (check-equal? (map (lambda (p) (path->string (file-name-from-path (string->path p)))) (restored-missing r))
                '("b.md"))
  (check-equal? (send (current-buffer) get-name) "c.txt" "front tab was missing: the last one opened")
  (set! b (mk! lib1 "b.md" "bravo bravo bravo")))

;; K2 review, finding 2: open-file! gave back the current tab (here the unnamed placeholder, with no
;; path) for a file it opened no tab for, and the front-tab search raised on its #f path.
(test-case "a file that became binary opens no tab, and the rest of the session still comes back"
  (close-all!)
  (open-three!)
  (save-session!)
  (close-all!)
  (call-with-output-file a #:exists 'truncate (lambda (o) (write-bytes #"\0\1\2blob" o)))
  (define r (restore-session!))
  (check-equal? (names) '("b.md" "c.txt"))
  (check-equal? (map (lambda (x) (send x get-name)) (restored-opened r)) '("b.md" "c.txt")
                "only the tabs it made")
  (check-equal? (send (current-buffer) get-name) "b.md" "the front tab is still the front tab")
  (set! a (mk! lib1 "a.md" "alpha alpha alpha")))

(test-case "a Library folder that changed does not stop files that still exist from reopening"
  (close-all!)
  (open-three!)
  (save-session!)
  (close-all!)
  (setting-set! 'library-folders (list (path->string lib2)))   ; lib1 left the Library, lib2 joined
  (define r (restore-session!))
  (check-equal? (names) '("a.md" "b.md" "c.txt"))
  (check-true (restored-folders-changed? r))
  (setting-set! 'library-folders (list (path->string lib1))))

(test-case "a whole Library folder moved away: its files are reported missing, others reopen"
  (close-all!)
  (open-three!)
  (save-session!)
  (close-all!)
  (define moved (build-path dir "lib1-moved"))
  (rename-file-or-directory lib1 moved)
  (setting-set! 'library-folders (list (path->string moved)))
  (define r (restore-session!))
  (check-equal? (names) '("c.txt"))
  (check-equal? (length (restored-missing r)) 2)
  (check-true (restored-folders-changed? r))
  (rename-file-or-directory moved lib1)
  (setting-set! 'library-folders (list (path->string lib1))))

(test-case "a cursor beyond the end of a shortened file is clamped"
  (close-all!)
  (define ba (open-file! a))
  (set-buffer-selection! 17 17 ba)
  (save-session!)
  (close-all!)
  (display-to-file "short" a #:exists 'truncate)
  (restore-session!)
  (check-equal? (buffer-selection-start (current-buffer)) 5))

(test-case "unsaved new documents are not part of the session"
  (close-all!)
  (new-buffer! "untitled")
  (open-file! c)
  (save-session!)
  (define-values (es act fs) (load-session))
  (check-equal? (length es) 1))

(test-case "the setting turns restore off, and files named on launch replace the session"
  (close-all!)
  (open-file! c)
  (save-session!)
  (close-all!)
  (setting-set! 'restore-session #f)
  (restore-session-on-launch! '())
  (check-equal? (names) '() "off: nothing reopens")
  (setting-set! 'restore-session #t)
  (restore-session-on-launch! (list "x"))
  (check-equal? (names) '() "files named on the command line: the session is not added to them")
  (restore-session-on-launch! '())
  (check-equal? (names) '("c.txt") "on, and nothing named: it reopens"))

(test-case "after launch, tab changes keep the session file current; before it, nothing is written"
  (enable-session-saving!)
  (close-all!)
  (open-file! a)
  (define-values (es act fs) (load-session))
  (check-true (for/or ([e es]) (regexp-match? #rx"a[.]md$" (car e))))
  (close-all!)
  (define-values (es2 act2 fs2) (load-session))
  (check-equal? es2 '() "closing the last tab is saved as an empty session"))
