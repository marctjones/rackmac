#lang racket/base
;; #525: a launch with no files shows the start screen and creates nothing, even when the Library's
;; first folder is gone. (Launching the built app this way on 2026-10-21 created no note and showed
;; no error; this keeps it so.)
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/file
         "../rackmac/ext/library/folders.rkt" "../rackmac/ext/library/new-note.rkt"
         "../rackmac/ext/library/start-screen.rkt"
         "../rackmac/settings.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt")

(define dir (make-temporary-file "rackmac-launch~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define gone (build-path dir "gone"))
(define lib (build-path dir "Notes"))
(make-directory* lib)
(setting-set! 'library-folders (list (path->string gone) (path->string lib)))

(test-case "a launch with a missing first Library folder creates nothing and shows the start screen"
  (define f (make-main-frame))                ; hidden, as app.rkt's main builds it before showing
  (maybe-skip-start-screen!)
  (for ([i 20]) (sleep/yield 0.01))           ; let anything the window queued run
  (check-true (no-document-open?) "no note was opened")
  (check-equal? (directory-list lib) '() "no note was created")
  (check-false (directory-exists? gone))
  (check-false (regexp-match? #rx"Could not create"
                              (buffer-string (messages-buffer)))))
