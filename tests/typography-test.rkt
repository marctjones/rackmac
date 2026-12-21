#lang racket/base
;; Typography (docs/PRODUCT.md, "Look" and the old UI design §1.4 (git history)): notes are set in the prose face, code in the mono
;; face, both from the Skeptical Engineering type system with installed fallbacks; restyling
;; never counts as an edit; zoom scales both; prose sits centered at its measure.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class racket/draw
         "../rackmac/editor.rkt" "../rackmac/theme.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/ui/layout.rkt"
         "../rackmac/settings.rkt"
         (only-in "../rackmac/lang-plain-text.rkt" text-mode-name)
         (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt")
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/text-engine/layout.rkt" lay-line-h)
         (only-in "../rackmac/command.rkt" run-command))


;; A tab's face and size are its engine view's font (the marks' faces: tests/text-engine-f1-styles-test.rkt).
(define (pump [n 5]) (for ([i n]) (pump-for! 0.01)))
(define f (open-test-window!))                  ; hidden: show is never called
(define (fresh mode text)
  (define b (new-buffer! "typo" #:mode mode #:text text))
  (set-current-buffer! b)
  (pump)
  (unless (engine-document-of b) (error 'fresh "~a did not open in the engine" mode))
  b)
(define (view-font b) (send (send (engine-document-of b) current-view) get-font))
(define (face-of b) (send (view-font b) get-face))
(define (size-of b) (send (view-font b) get-size))

(test-case "faces resolve to the first installed candidate, Plex first"
  (check-equal? (resolve-face '("IBM Plex Serif" "Georgia") '("Georgia" "IBM Plex Serif")) "IBM Plex Serif")
  (check-equal? (resolve-face '("IBM Plex Serif" "Charter" "Georgia") '("Georgia" "Charter")) "Charter")
  (check-false (resolve-face '("IBM Plex Sans") '("Helvetica")))
  (check-equal? (car prose-faces) "IBM Plex Serif")
  (check-equal? (car mono-faces) "IBM Plex Mono")
  (check-not-false (member prose-face prose-faces))
  (check-not-false (member mono-face mono-faces)))

(test-case "chrome text uses the ui face at the control font's size, or the control font itself"
  (define control (make-font #:family 'system #:size 11 #:size-in-pixels? #t))   ; a host's control font
  (check-eq? (ui-font control #f) control "no Plex Sans: the control font")
  (define installed (car (get-face-list)))      ; stands in for IBM Plex Sans
  (define f (ui-font control installed))
  (check-equal? (send f get-face) installed)
  (check-equal? (send f get-size) (send control get-size))
  (check-equal? (send f get-size-in-pixels) (send control get-size-in-pixels)))

(define racket-engine 'racket-mode)

(test-case "a note is set in the prose face; code in the mono face"
  (check-not-false (find-mode 'markdown-mode) "markdown-mode is registered: its Language is required above")
  (check-equal? (face-of (fresh 'markdown-mode "Plain words.\n")) prose-face)
  (check-equal? (face-of (fresh text-mode-name "Plain words.\n")) prose-face)
  (check-equal? (face-of (fresh racket-engine "(define x 1)\n")) mono-face))

(define-syntax-rule (gap-test-case name gap body ...)
  (begin (void (lambda () body ...))
         (eprintf "SKIPPED (engine gap: ~a): ~a\n" gap name)))

(test-case "changing the Language to a code Language restyles the document without making it an edit"
  (define b (fresh text-mode-name "(define x 1)\n"))
  (send b set-mode! racket-engine)
  (pump)
  (check-equal? (face-of b) mono-face)
  (check-false (send b is-modified?) "restyling is not an edit"))

;; The tab keeps its one engine document, re-pointed to plain text (engine-document%'s set-kind!).
(test-case "changing the Language back to plain text sets the prose face again"
  (define b (fresh text-mode-name "(define x 1)\n"))
  (send b set-mode! racket-engine)
  (pump)
  (send b set-mode! text-mode-name)
  (pump)
  (check-equal? (face-of b) prose-face)
  (check-false (send b is-modified?)))

(test-case "prose is one point larger than code, and zoom scales both"
  (define note (fresh text-mode-name "words\n"))
  (define code (fresh racket-engine "(x)\n"))
  (check-= (size-of note) (add1 (size-of code)) 0)
  (check-= (size-of note) (+ font-size 1) 0))

(test-case "zoom scales both: a code tab and a note change size together, by the same steps"
  (define note (fresh text-mode-name "words\n"))
  (define code (fresh racket-engine "(x)\n"))
  (define n0 (size-of note)) (define c0 (size-of code))
  (set-current-buffer! code)
  (run-command 'zoom-in) (run-command 'zoom-in)
  (check-= (size-of code) (+ c0 2) 0 "the code tab, two steps larger")
  (set-current-buffer! note)
  (pump)
  (check-= (size-of note) (+ n0 2) 0 "the note too: zoom is the app's text size")
  (check-= (- (size-of note) (size-of code)) (- n0 c0) 0 "still one point apart")
  (run-command 'zoom-reset)
  (check-= (size-of note) n0 0)
  (set-current-buffer! code)
  (pump)
  (check-= (size-of code) c0 0))

;; Was an engine gap: prose gets 4 px of line spacing and code 1 (view.rkt's prose-line-spacing and
;; code-line-spacing, given by text-engine/document.rkt), as the earlier editor's styles had them.
(test-case "prose uses extra line spacing; code does not"
  (define note (fresh text-mode-name "a\nb\n"))
  (define code (fresh racket-engine "a\nb\n"))
  (define (row-ratio b)
    (/ (lay-line-h (send (send (engine-document-of b) current-view) current-layout)) (size-of b)))
  (check-true (> (row-ratio note) (+ (row-ratio code) 0.05)) "prose rows carry more space per point than code rows"))

(test-case "the measure is centered in wide windows and never squeezes narrow ones"
  (check-equal? (centered-inset 1000 600) 200)
  (check-equal? (centered-inset 1001 600.4) 200 "rounds the measure up, the inset down")
  (check-equal? (centered-inset 500 600) editor-inset-x "narrower than the measure: normal inset")
  (check-equal? (centered-inset 1000 #f) editor-inset-x "code: normal inset"))
