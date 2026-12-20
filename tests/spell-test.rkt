#lang racket/base
;; Spell checking in notes (#351), what the engine's tests do not already check: what is never flagged
;; (code, link targets, URLs, wiki links, tags, HTML and front matter; code Languages), the setting and Edit >
;; Spelling, the wavy line, and the macOS checker. Notes are engine tabs. The engine's field, worker, menus,
;; Learn and Ignore, and the typing rules are tests/text-engine-spell-test.rkt. Every test but the macOS ones
;; runs a fake checker.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/list racket/string racket/file racket/lazy-require
         "../rackmac/ext/spelling/spell.rkt" "../rackmac/ext/spelling/spell-engine.rkt"
         "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/ext/base/commands.rkt"
         "../rackmac/hook.rkt" "../rackmac/settings.rkt" "../rackmac/platform.rkt"
         "../rackmac/frame.rkt" "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ui/context-menu.rkt"
         "../rackmac/ui/tokens.rkt" "../rackmac/theme.rkt"
         (only-in "../rackmac/lang-plain-text.rkt" text-mode-name)
         (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt")
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/ext/spelling/spell-marks.rkt" state-spell-ranges)
         "ui-harness.rkt" "../rackmac-markdown/tests/notes-gen.rkt")

;; Loaded only when the macOS test runs: spell-mac.rkt cannot be instantiated elsewhere.
(lazy-require ["../rackmac/ext/spelling/spell-mac.rkt"
               (mac-spell-available? mac-misspellings mac-guesses mac-learn-word! mac-unlearn-word!
                mac-has-learned-word?)])

(define home (make-temporary-file "rackmac-spell~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))   ; the setting persists here, not in the real file

;; ---- a fake checker: flags the words in `bad` ---------------------------------------------------

(define bad (make-hash '(("wrng" . #t) ("speling" . #t) ("meetting" . #t))))
(define guesses (hash "wrng" '("wrong" "wing") "speling" '("spelling")))
(define fake
  (spell-checker
   (lambda (s)
     (for/list ([m (in-list (regexp-match-positions* #px"[[:alpha:]']+" s))]
                #:when (hash-ref bad (substring s (car m) (cdr m)) #f))
       m))
   (lambda (w) (hash-ref guesses w '()))
   (lambda (w) (hash-remove! bad w))))
(current-spell-checker fake)
(define f (make-main-frame))                ; hidden: show is never called

;; An engine tab holding text, in the Language named, with its caret at the end (no word is held for it).
(define counter 0)
(define (doc text [mode text-mode-name])
  (set! counter (add1 counter))
  (define b (new-buffer! (format "spell-~a" counter) #:mode (if (eq? mode 'markdown) 'markdown-mode mode) #:text text))
  (set-current-buffer! b)
  (sleep/yield 0.01)
  (unless (engine-document-of b) (error 'doc "not opened in the engine"))
  (send (engine-document-of b) set-position (string-length text))
  b)
(define (text-of b) (send (engine-document-of b) document-text))
;; Until nothing is in flight or left to check (the worker's batches arrive through the event queue).
(define (settle! b [timeout 5])
  (define t0 (current-inexact-milliseconds))
  (let loop ()
    (engine-spell-request! b)
    (sleep/yield 0.01)
    (unless (or (engine-spell-idle? b) (> (- (current-inexact-milliseconds) t0) (* 1000 timeout)))
      (loop)))
  (check-true (engine-spell-idle? b) "the check settled"))
(define (flagged b)
  (settle! b)
  (for/list ([r (spell-misspellings b)]) (send (engine-document-of b) document-text (car r) (cdr r))))
(define (ranges b) (settle! b) (spell-misspellings b))

;; ---- what is never checked ------------------------------------------------------------------

(define skipped-note
  (string-append
   "---\ntitle: wrng\n---\n"
   "Prose wrng with `wrng` and [wrng](https://wrng.example/wrng) and <https://wrng.org/wrng>.\n\n"
   "See [[wrng]] and #wrng and https://www.wrng.net/wrng or wrng@wrng.com today.\n\n"
   "```wrng\nwrng in code\n```\n\n"
   "    indented wrng code\n\n"
   "<div>\nwrng\n</div>\n"))

(test-case "code, link targets, URLs, wiki links, tags, HTML and front matter are never flagged"
  (define b (doc skipped-note 'markdown))
  ;; the prose word and the link's text, nothing else
  (define prose (caar (regexp-match-positions #rx"Prose wrng" skipped-note)))
  (define link-text (caar (regexp-match-positions #rx"\\[wrng\\]\\(" skipped-note)))
  (check-equal? (ranges b) (list (cons (+ prose 6) (+ prose 10)) (cons (+ link-text 1) (+ link-text 5)))))

(test-case "the Markdown Source view skips the same things"
  (define b (doc skipped-note 'markdown))
  (define formatted (ranges b))
  (set-markdown-view! b 'source)
  (send (engine-document-of b) insert "\nAlso `wrng` wrng.\n" (string-length skipped-note))
  (check-equal? (flagged b) '("wrng" "wrng" "wrng"))
  (check-equal? (take (ranges b) 2) formatted "the same words as the Formatted view"))

(test-case "URLs and email addresses are skipped in Plain Text too; the mask keeps every offset"
  (define b (doc "wrng https://wrng.com/x wrng@wrng.org wrng\n"))
  (check-equal? (flagged b) '("wrng" "wrng"))
  (define masked (check-text-mask "a 😀 b https://x.y c" 0 #f))
  (check-equal? (string-length masked) (string-length "a 😀 b https://x.y c"))
  (check-equal? masked "a   b             c" "emoji (UTF-16 surrogates to the system checker) and URLs blanked"))

(test-case "the Activity log is never checked"
  (log-message "Loading wrng.rkt failed")
  (check-false (engine-spell-checkable? (messages-buffer)))
  (check-equal? (spell-misspellings (messages-buffer)) '()))

(test-case "code Languages are not checked"
  (define b (doc "(define wrng 1) ; wrng\n" 'racket-mode))
  (check-false (engine-spell-checkable? b))
  (check-equal? (spell-misspellings b) '()))

(test-case "code Languages are not checked, and the same text is checked once the tab is plain text"
  (define b (doc "(define wrng 1) ; wrng\n" 'racket-mode))
  (send b set-mode! text-mode-name)
  (sleep/yield 0.01)
  (check-equal? (flagged b) '("wrng" "wrng") "the same text as Plain Text is")
  (send b set-mode! 'racket-mode)
  (sleep/yield 0.01)
  (check-equal? (spell-misspellings b) '() "and the underlines go when it becomes code again")
  ;; the tab keeps its one document (lang-plain-text.rkt's kind hook): what it draws is checked too
  (check-equal? (state-spell-ranges (send (engine-document-of b) get-state)) '() "nothing is drawn"))

(test-case "Plain Text changed to Markdown checks again, with Markdown's code masked"
  (define b (doc "Prose wrng and `wrng`.\n"))
  (check-equal? (flagged b) '("wrng" "wrng"))
  (send b set-mode! 'markdown-mode)
  (sleep/yield 0.01)
  (check-equal? (flagged b) '("wrng") "the code span is no longer flagged"))

(test-case "a word with no guesses says so, disabled"
  (define b (doc "A meetting.\n"))
  (settle! b)
  (send (engine-document-of b) set-position 5)
  (define menu (build-popup-menu (spell-context-groups b)))
  (define first-item (car (send menu get-items)))
  (check-equal? (send first-item get-label) "No Guesses Found")
  (check-false (send first-item is-enabled?)))

(test-case "Check Spelling While Typing is a checkable command backed by a persisted setting"
  (define c (find-command 'check-spelling-while-typing))
  (check-true (command-checked? c))
  (define b (doc "A wrng word.\n"))
  (run-command 'check-spelling-while-typing)
  (check-false (setting-ref 'check-spelling-while-typing))
  (check-false (command-checked? c))
  (check-true (file-exists? (settings-file-path)) "written to settings.rktd")
  (check-regexp-match #rx"check-spelling-while-typing" (file->string (settings-file-path)))
  (check-equal? (spell-context-groups b) '() "off: nothing is offered")
  (run-command 'check-spelling-while-typing)
  (check-true (setting-ref 'check-spelling-while-typing)))

(test-case "Check Document Now is not offered for code"
  (set-current-buffer! (doc "(wrng)\n" 'racket-mode))
  (check-false (command-enabled? (find-command 'check-document-now)) "not for code"))

(test-case "Edit > Spelling holds the checkable toggle and Check Document Now"
  (set-current-buffer! (doc "Text.\n"))
  (define m (menu-for-title "Spelling"))
  (check-not-false m)
  (send m on-demand)
  (define items (send m get-items))
  (check-equal? (map (lambda (i) (regexp-replace #px"(\t.*|  .*)$" (send i get-label) "")) items)
                '("Check Spelling While Typing" "Check Document Now"))
  (check-true (is-a? (car items) checkable-menu-item%))
  (check-true (send (car items) is-checked?))
  (check-true (send (cadr items) is-enabled?)))

(test-case "the wavy line is a pure drawing on any dc"
  (define bm (render-bitmap 40 10 (lambda (dc) (paint-wavy-line! dc 2 30 6 (token 'error)))
                            #:background (token 'surface)))
  (check-equal? (bitmap-pixel-hex bm 2 6) (token-hex 'error))
  (check-equal? (bitmap-pixel-hex bm 20 1) (token-hex 'surface) "and stays near its line"))

;; ---- the real system checker (macOS only) ---------------------------------------------------

(test-case "macOS's NSSpellChecker: flags, guesses and learns (skipped on other systems)"
  (cond
    [(not (and (mac?) (mac-spell-available?))) (printf "spell: NSSpellChecker test skipped (not macOS)\n")]
    [else
     (check-equal? (mac-misspellings "This is wrng.") '((8 . 12)))
     (check-not-false (member "wrong" (mac-guesses "wrng")))
     (check-equal? (mac-misspellings "") '())
     ;; learn and unlearn a word no one has taught this Mac (never unlearn a word the user taught)
     (define w "Zqxrackmacspelltest")
     (unless (mac-has-learned-word? w)
       (dynamic-wind
        (lambda () (mac-learn-word! w))
        (lambda ()
          (check-true (mac-has-learned-word? w))
          (check-equal? (mac-misspellings w) '()))
        (lambda () (mac-unlearn-word! w)))
       (check-false (mac-has-learned-word? w)))
     ;; through the editor, with the real checker as the parameter
     (parameterize ([current-spell-checker
                     (spell-checker mac-misspellings mac-guesses mac-learn-word!)])
       (define b (doc "Notes on the meetting with `wrng` code.\n" 'markdown))
       (check-equal? (flagged b) '("meetting")))]))

(define (thread-with-result thunk)
  (define result #f)
  (define th (thread (lambda () (set! result (thunk)))))
  (lambda () (thread-wait th) result))

;; The real checker survives concurrent Racket threads: several threads call it at once and yield
;; between calls, as the GUI's timers and key handlers do, and every answer matches the
;; single-threaded one. A guard, not a reproduction: the live app once aborted with objc `badPop`
;; (2026-12-12, one crash report) and the pools are now made and drained atomically, but this test
;; also passes without that change, so it does not prove the cause.
(test-case "the macOS checker's pools hold up under concurrent threads (no badPop abort)"
  (cond
    [(not (and (mac?) (mac-spell-available?))) (printf "spell: pool stress test skipped (not macOS)\n")]
    [else
     (define text "This is wrng and meetting here.")
     (define expected (mac-misspellings text))          ; the single-threaded answer
     (check-true (pair? expected))
     (define results
       (for/list ([t (in-range 4)])
         (thread-with-result
          (lambda ()
            (for/and ([i (in-range 150)])
              (sleep 0)
              (and (equal? (mac-misspellings text) expected)
                   (begin (sleep 0) (pair? (mac-guesses "wrng")))))))))
     (check-true (andmap (lambda (r) (r)) results))]))
