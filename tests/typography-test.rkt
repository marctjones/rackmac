#lang racket/base
;; Typography (docs/UI-DESIGN.md 1.3, 1.4): notes are set in the prose face, code in the mono
;; face, both from the Skeptical Engineering type system with installed fallbacks; restyling
;; never counts as an edit; zoom scales both; prose sits centered at its measure.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class racket/gui/base
         "../rackmac/editor.rkt" "../rackmac/theme.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/ui/layout.rkt"
         "../rackmac/frame.rkt" "../rackmac/settings.rkt"
         (only-in "../rackmac/lang-plain-text.rkt" text-mode-name)
         (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt")
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/text-engine/layout.rkt" lay-line-h)
         (only-in "../rackmac/command.rkt" run-command))


;; A tab's face and size are its engine view's font (the marks' faces: tests/text-engine-f1-styles-test.rkt).
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define f (make-main-frame))                  ; hidden: show is never called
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
  (check-eq? (ui-font normal-control-font #f) normal-control-font "no Plex Sans: the control font")
  (define installed (car (get-face-list)))      ; stands in for IBM Plex Sans
  (define f (ui-font small-control-font installed))
  (check-equal? (send f get-face) installed)
  (check-equal? (send f get-size) (send small-control-font get-size))
  (check-equal? (send f get-size-in-pixels) (send small-control-font get-size-in-pixels)))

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
