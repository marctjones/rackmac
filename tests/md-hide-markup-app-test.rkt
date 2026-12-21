#lang racket/base
;; Formatted hides Markdown's markup (UI-DESIGN §5.3): Find, Replace, Copy, Paste and spelling in the app, on
;; a note opened from a .md file in the engine. Find matches what shows ("bold text" across `**bold** text`)
;; and Replace keeps the markup valid; Copy puts what shows on the system clipboard and pastes Markdown back
;; into a note; spelling sets aside words in hidden markup. The view-level rules are md-hide-markup-test.rkt.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/gui/base
         (only-in "../rackmac/buffer-api.rkt" buffer-selection buffer-substring buffer-length set-buffer-selection!)
         (only-in "../rackmac/editor.rkt" current-document set-current-buffer! open-file!)
         (only-in "../rackmac/ext/base/commands.rkt")
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/window-bars.rkt" set-current-bars-window! make-bars-window)
         (only-in "../rackmac/ext/find/find-bar.rkt" find-bar-session)
         (only-in "../rackmac/ext/find/find-session.rkt" find-session-match-count)
         (only-in "../rackmac/ext/find/find-bar.rkt" show-find-bar! hide-find-bar! set-find-options!
                  find! replace-all! replace-current! main-find-bar)
         (only-in "../rackmac/ext/markdown/md-view.rkt" set-markdown-view!)
         "../rackmac/ext/markdown/lang-markdown-engine.rkt"
         (only-in "../rackmac/ext/find/find-highlight.rkt" find-highlight-ranges)
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt"
         (only-in "../rackmac/ext/markdown/md-engine-edit.rkt" md-copy-text md-visible-text)
         "../rackmac-text/main.rkt")

(define f (make-main-frame))                ; hidden: show is never called
;; the find bar lives in the window bars (window-bars.rkt), drawn on Rally; here only its state
(set-current-bars-window! (make-bars-window))
(define dir (make-temporary-file "md-hide-app-~a" 'directory))
(define counter 0)
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))

(define (note s)
  (set! counter (add1 counter))
  (define p (build-path dir (format "note-~a.md" counter)))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (check-true (and (engine-document-of b) #t) "the note is in the engine")
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (doc b) (engine-document-of b))
(define (count) (find-session-match-count (find-bar-session (main-find-bar))))
(define (ranges) (find-highlight-ranges (current-document)))

;; ---- Find ----------------------------------------------------------------------------------------

(test-case "Find matches what shows: across hidden markup, not inside it"
  (define b (note "Some **bold** text and a [link](https://example.com/bold).\n"))
  (show-find-bar!)
  (set-find-options! "bold text")
  (check-equal? (count) 1 "found across the hidden `**`")
  (check-equal? (ranges) '((7 . 18)) "the match covers the source, its markup inside it")
  (set-find-options! "example")
  (check-equal? (count) 0 "a link's hidden address is not searched")
  (set-find-options! "bold")
  (check-equal? (count) 1 "only the shown word, not the one in the URL")
  (set-markdown-view! b 'source)
  (set-find-options! "example")
  (check-equal? (count) 1 "in Markdown Source everything is searched")
  (hide-find-bar!))

(test-case "Replace and Replace All keep the markup valid, one undo step"
  (define b (note "A **big** dog, a big cat and *big* ideas.\n"))
  (show-find-bar! #t)
  (set-find-options! "big" #:replace "small")
  (check-equal? (count) 3)
  (replace-all!)
  (check-equal? (text b) "A **small** dog, a small cat and *small* ideas.\n" "the spans keep their markup")
  (send (doc b) undo)
  (check-equal? (text b) "A **big** dog, a big cat and *big* ideas.\n" "one undo step")
  ;; across a span's edge: the delimiters stay whole
  (set-find-options! "big dog" #:replace "dog")
  (replace-all!)
  (check-equal? (text b) "A **dog**, a big cat and *big* ideas.\n" "the replacement goes where the first shown character was")
  (send (doc b) undo)
  ;; one at a time: the current match, then on to the next
  (set-find-options! "big" #:replace "tiny")
  (find! 'forward #:from-start? #t)
  (replace-current!)
  (check-equal? (text b) "A **tiny** dog, a big cat and *big* ideas.\n")
  (hide-find-bar!))

(test-case "Replace with nothing deletes a span whole, never leaving its delimiters"
  (define b (note "x **ab** y\n\n**big**\n"))
  (show-find-bar! #t)
  (set-find-options! "ab" #:replace "")
  (find! 'forward #:from-start? #t)
  (replace-current!)
  (check-equal? (text b) "x  y\n\n**big**\n" "no `****` left")
  (set-find-options! "big" #:replace "")
  (replace-all!)
  (check-equal? (text b) "x  y\n\n\n" "a `****` alone on a line would be a rule")
  (hide-find-bar!))

(test-case "Replace All of the spaces between bold words makes one bold word (HM2-review.md 1)"
  (define b (note "**a** **b** **c**\n"))
  (show-find-bar! #t)
  (set-find-options! " " #:replace "")
  (replace-all!)
  (check-equal? (text b) "**abc**\n")
  (hide-find-bar!))

;; ---- Copy and Paste ---------------------------------------------------------------------------------

(test-case "Copy: what shows goes to the clipboard; the Markdown comes back on Paste into a note"
  (define clip (box ""))
  (parameterize ([view-clipboard-writer (lambda (s time) (set-box! clip s))]
                 [view-clipboard-reader (lambda () (unbox clip))])
    (define b (note "Some **bold words** here.\n\nNext.\n"))
    (set-buffer-selection! 7 11 b)                      ; "bold" inside the span
    (send (doc b) copy)
    (check-equal? (unbox clip) "bold" "the clipboard has the words")
    (set-buffer-selection! (buffer-length b) (buffer-length b) b)
    (send (doc b) paste)
    (check-equal? (text b) "Some **bold words** here.\n\nNext.\n**bold**" "a note gets the Markdown, the span closed again")
    ;; a copy whose clipboard text was replaced by another app's: the plain text is pasted
    (set-box! clip "from elsewhere")
    (send (doc b) paste)
    (check-equal? (substring (text b) (- (buffer-length b) 14)) "from elsewhere")))

(test-case "the copied Markdown: spans cut by the selection are closed; a multi-line selection takes its first prefix"
  (define (st str)
    (define b (note str))
    (shared-doc-state (send (doc b) get-shared-doc)))
  (define s1 (st "Some **bold *and* more** text\n"))
  (check-equal? (md-copy-text s1 7 16) (cons "bold and" "**bold *and***"))
  (define s2 (st "- one **two**\n- three\n"))
  (check-equal? (md-copy-text s2 2 21) (cons "one two\nthree" "- one **two**\n- three"))
  (check-equal? (md-copy-text s2 2 5) (cons "one" "one") "one line: no prefix")
  (check-equal? (md-copy-text (st "[the docs](https://x.org) end\n") 1 4) (cons "the" "[the](https://x.org)")))
