#lang racket/base
;; Wiki links in the whole app (the `[[` test ENGINE-CUT owed, Library's cut 4d): nothing in the core requires
;; library/wiki-ui.rkt (Markdown asks the core's link openers), so the app loads it only through Library's main.rkt
;; (since Library's move). This file requires app.rkt and tests/builtins.rkt, every built-in as the app has them, and never
;; wiki-ui.rkt, so it fails if Library's main.rkt stops loading it: typing `[[` offers the Library's notes and ⌘-click
;; on [[Title]] opens the note. The picker's parameter is reached with dynamic-require, which returns the instance
;; builtins.rkt already made (checked first, through the core's opener list).
(require "headless-host.rkt")  ; first: the Library posts to Rally's host (call-soon), headless here
(require "no-front.rkt")       ; GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/file racket/runtime-path
         "../rackmac/app.rkt" "builtins.rkt"     ; the core as the app has it, then every built-in (no loader: rule 6)
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/editor.rkt" new-buffer! set-current-buffer! current-buffer)
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/ext/library/index.rkt" enable-library-index! library-index-wait! disable-library-index!
                  index-note-title)
         (only-in "../rackmac/buffer-api.rkt" insert-text replace-range! set-buffer-selection!)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/text-engine/link-openers.rkt" link-opener-names)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/ext/markdown/md-engine-inline.rkt" engine-follow-link!)
         (only-in "../rally/host/window.rkt" run-host-step!))

(define-runtime-path wiki-ui "../rackmac/ext/library/wiki-ui.rkt")

;; Waits run both loops: the frame's (racket/gui, until #795 ports this test to Rally's host) and
;; Rally's, where the Library's call-soon runs.
(define f (make-main-frame))
(send f reflow-container)

(define dir (make-temporary-directory "rackmac-wiki-app~a"))
(display-to-file "---\ntitle: Engagement letter\n---\ntext\n" (build-path dir "Engagement Letter.md"))
(display-to-file "# Budget\n" (build-path dir "Memo.md"))
(setting-set! 'library-folders (list (path->string dir)))
(enable-library-index! #:file 'memory)
(check-true (library-index-wait!))

(define (note-with text)
  (define b (new-buffer! "t.md" #:mode 'markdown-mode))
  (insert-text text b)
  (send b set-path! (build-path dir "t.md"))
  (set-current-buffer! b)
  b)

(test-case "the app loads the Library's wiki links: its opener is registered with the core"
  (check-not-false (memq 'library-wiki (link-opener-names)) "app.rkt's closure registered 'library-wiki"))

(test-case "typing [ after [ in a note offers the Library's notes and puts the choice between the brackets"
  (define choose-wiki-completion (dynamic-require wiki-ui 'choose-wiki-completion))
  (define offered #f)
  (parameterize ([choose-wiki-completion
                  (lambda (ns) (set! offered (map index-note-title ns))
                    (findf (lambda (n) (equal? (index-note-title n) "Engagement letter")) ns))])
    (define b (note-with "See ["))
    (replace-range! 5 5 "[" b)                   ; typed: one character after a [
    (set-buffer-selection! 6 6 b)
    (let loop ([n 0]) (when (and (not offered) (< n 100)) (yield (alarm-evt (+ (current-inexact-milliseconds) 20))) (run-host-step! #:timeout 0) (loop (add1 n))))
    (check-equal? (sort offered string<?) '("Budget" "Engagement letter"))
    (check-equal? (buffer-text b) "See [[Engagement letter]]")))

(test-case "⌘-click on [[Title]] opens the note it names"
  (define b (note-with "[[Engagement letter]]"))
  (engine-follow-link! (send (engine-document-of b) current-view) 3)
  (check-true (regexp-match? #rx"Engagement Letter[.]md$" (path->string (send (current-buffer) get-path)))))

(disable-library-index!)
