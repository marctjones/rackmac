#lang racket/base
;; Spelling checked as you type in notes (#351): misspelled words get a wavy underline in the
;; `error` color, drawn by the text engine's view. Prose Languages only (Plain Text, Markdown and
;; other children of text-mode); code Languages are never checked. In a note, code spans and
;; blocks, link targets, bare URLs, [[wiki links]], #tags, raw HTML and front matter are skipped
;; (Markdown's `spell-mask` local, md-spell-mask.rkt); in any document, URLs and email addresses are.
;;
;; A tab is checked on a worker thread and its misspellings drawn by the engine's view
;; (spell-engine.rkt, docs/TEXT-ENGINE-DESIGN.md §8 Phase 3, step 4). This module holds what the
;; app sees of it: the system checker, the setting, the suggestions, Learn, Ignore and Check
;; Document Now, and the Edit > Spelling menu. (The old editor's idle-timer path is gone.)
;;
;; The checker is a parameter (`current-spell-checker`, spell-checker.rkt), so tests run with a
;; fake one and no OS service. It finds nothing until the app turns on the system checker
;; (`enable-spell-checking!`, on the launch-enable launch point; macOS's NSSpellChecker, spell-mac.rkt).
;; Tests run no launch point, so they never start it.
(require racket/class racket/gui/base racket/list racket/lazy-require racket/runtime-path
         "../../command.rkt" "../../editor.rkt" "../../hook.rkt" "../../settings.rkt" "../../platform.rkt"
         "../../context-menu.rkt" "../../frame.rkt" "../../document-kind.rkt"
         (only-in "../../smoke-registry.rkt" register-smoke-check!)
         "spell-checker.rkt" "spell-engine.rkt")
(provide (struct-out spell-checker) null-spell-checker current-spell-checker
         enable-spell-checking! spell-misspellings
         misspelling-at-selection replace-misspelling! learn-spelling!
         ignore-spelling! spell-context-groups check-text-mask paint-wavy-line! spelling-menu-items
         spell-mac-loaded?)

(lazy-require ["spell-mac.rkt" (mac-spell-available? mac-misspellings mac-guesses mac-learn-word!)])
;; Whether the lazy require above has loaded spell-mac.rkt in this instance's namespace (declared there only by that
;; load): tests/spell-fallback-test.rkt checks Windows and Linux never do.
(define-runtime-module-path-index spell-mac-mpi "spell-mac.rkt")
(define this-namespace (variable-reference->namespace (#%variable-reference)))
(define (spell-mac-loaded?)
  (parameterize ([current-namespace this-namespace])
    (module-declared? (module-path-index-resolve spell-mac-mpi) #f)))

;; ---- the checker ----------------------------------------------------------------------------

(define (enable-spell-checking!)
  (when (and (mac?) (mac-spell-available?))
    (current-spell-checker (spell-checker mac-misspellings mac-guesses mac-learn-word!))
    (engine-spell-reset-all!)))
;; Before the window (fast-path rule 5): main runs launch-enable; tests run no launch point.
(add-hook! 'launch-enable enable-spell-checking!)

;; The startup smoke's "spelling" line (smoke-registry.rkt). On macOS it fails unless the system checker flags a made-up
;; word ("zqxva", as tests/text-engine-spell-test.rkt uses; a real misspelling such as "teh" may be in the person's
;; learned words): only the lazy require above loads spell-mac.rkt, so in Rackmac.app this proves that load end to end.
;; Once launch-enable has run (main runs it before the smoke) the system checker must also be the current one; a smoke
;; run with no launch point (tests/smoke-test.rkt) says so instead. Elsewhere it names the checker there is. There is
;; none yet for Windows or Linux (still to come), and the line says so rather than passing with nothing to say.
(register-smoke-check!
 "spelling"
 (lambda ()
   (define c (current-spell-checker))
   (define enabled? (and (memq 'launch-enable (launch-points-passed)) #t))
   (cond
     [(mac?)
      (cond
        [(not (mac-spell-available?)) (list #f "macOS: spell-mac.rkt loaded, but NSSpellChecker is not available")]
        [(null? (mac-misspellings "zqxva")) (list #f "macOS: the system checker (NSSpellChecker) does not flag \"zqxva\"")]
        [(eq? (spell-checker-misspellings c) mac-misspellings)
         (list #t "macOS: the system checker (NSSpellChecker) is current and flags \"zqxva\"")]
        [enabled? (list #f "macOS: launch-enable ran, but the system checker (NSSpellChecker) is not the current checker")]
        [else (list #t (string-append "macOS: the system checker (NSSpellChecker) loads and flags \"zqxva\"; "
                                      "not made current, since launch-enable has not run"))])]
     [(eq? c null-spell-checker) (list #t "no checker: no word is marked")]
     [else (list #t (format "checker: ~a" (or (object-name (spell-checker-misspellings c)) "unnamed")))])))

(define-setting check-spelling-while-typing
  #:contract boolean?
  #:default #t
  #:category "Notes"
  #:doc "Underline misspelled words in notes as you type.")

(define (typing-check?) (setting-ref 'check-spelling-while-typing))

;; The misspellings found so far in tab b: sorted disjoint (start . end), '() for none.
(define (spell-misspellings b) (engine-misspellings b))

;; A wavy line from x0 to x1 whose troughs sit on y, two pixels high, in `color`; unsmoothed,
;; so it is the token's exact color.
(define (paint-wavy-line! dc x0 x1 y color)
  (define old-pen (send dc get-pen))
  (define old-smoothing (send dc get-smoothing))
  (send dc set-pen color 1 'solid)
  (send dc set-smoothing 'unsmoothed)
  (define pts (for/list ([x (in-range x0 (+ x1 0.01) 2)] [i (in-naturals)])
                (cons (min x x1) (if (even? i) y (- y 2)))))
  (when (>= (length pts) 2) (send dc draw-lines pts))
  (send dc set-smoothing old-smoothing)
  (send dc set-pen old-pen))

;; ---- suggestions, Learn, Ignore -------------------------------------------------------------

;; The flagged range the selection is on (the caret inside or at the end of a flagged word, or
;; the word selected), or #f.
(define (misspelling-at-selection b) (engine-misspelling-at-selection b))

(define (range-text b r) (engine-range-text b r))

;; Replace a misspelling with `word`: one transaction (one undo step), the caret after it.
(define (replace-misspelling! b r word) (engine-replace-misspelling! b r word))

(define (drop-word! b word) (engine-drop-word! b word))

;; Learn: correct from now on everywhere (the system checker keeps it in the user's dictionary).
(define (learn-spelling! b r)
  (define word (range-text b r))
  ((spell-checker-learn! (current-spell-checker)) word)
  (engine-note-learned! word)
  (for ([d (in-list (all-buffers))]) (drop-word! d word)))

;; Ignore: correct in this document, for as long as it is open.
(define (ignore-spelling! b r)
  (engine-ignore-word! b (range-text b r)))

(define max-guesses 6)

;; The context menu's first groups on a flagged word: the guesses (each replaces the word), then
;; Learn Spelling and Ignore Spelling.
(define (spell-context-groups b)
  (define r (misspelling-at-selection b))
  (cond
    [(not r) '()]
    [else
     (define guesses ((spell-checker-guesses (current-spell-checker)) (range-text b r)))
     (list (if (null? guesses)
               (list (cons "No Guesses Found" #f))
               (for/list ([g (in-list (take guesses (min max-guesses (length guesses))))])
                 (cons g (lambda () (replace-misspelling! b r g)))))
           (list 'learn-spelling 'ignore-spelling))]))

(add-context-provider! spell-context-groups)

;; ---- commands and Edit > Spelling -----------------------------------------------------------

(define (flagged-now) (misspelling-at-selection (current-buffer)))

(define-command (check-spelling-while-typing)
  #:title "Check Spelling While Typing"
  #:aliases ("spelling" "spell check" "spellcheck" "underline misspelled words" "typos")
  #:help "Turn underlining of misspelled words in notes on or off."
  #:checked (lambda () (typing-check?))
  (setting-set! 'check-spelling-while-typing (not (typing-check?))))

(define-command (check-document-now)
  #:title "Check Document Now"
  #:aliases ("spelling" "spell check" "check spelling" "find misspelled words" "typos")
  #:help "Check the spelling of the whole document and select the next misspelled word."
  #:when (lambda () (and (document-open?) (engine-spell-checkable? (current-buffer))))
  (define b (current-buffer))
  (define target (engine-spell-doc b))   ; the engine's document holds the tab's text
  (define ranges (engine-check-document! b))
  (define caret (send target get-end-position))
  (define next (or (for/first ([r (in-list ranges)] #:when (>= (car r) caret)) r)
                   (and (pair? ranges) (car ranges))))
  (when next (send target set-position (car next) (cdr next)))
  (run-hook 'echo (case (length ranges)
                    [(0) "No spelling mistakes found."]
                    [(1) "1 possible spelling mistake."]
                    [else (format "~a possible spelling mistakes." (length ranges))])))

(define-command (learn-spelling)
  #:title "Learn Spelling"
  #:aliases ("add to dictionary" "learn word" "spelling")
  #:help "Add the underlined word to your dictionary, so it is never flagged again."
  #:when flagged-now
  (define r (flagged-now))
  (when r (learn-spelling! (current-buffer) r)))

(define-command (ignore-spelling)
  #:title "Ignore Spelling"
  #:aliases ("ignore word" "ignore all" "spelling")
  #:help "Stop flagging the underlined word in this document."
  #:when flagged-now
  (define r (flagged-now))
  (when r (ignore-spelling! (current-buffer) r)))

;; Edit > Spelling ▸ Check Spelling While Typing (checked while on), Check Document Now.
(define (spelling-menu-items) '(check-spelling-while-typing check-document-now))
(define (populate! m)
  (for ([name (in-list (spelling-menu-items))])
    (define c (find-command name))
    (define item
      (if (command-checked c)
          (new checkable-menu-item% [label (command-menu-label name)] [parent m]
               [checked (command-checked? c)] [callback (lambda (i e) (run-command/safe name))])
          (new menu-item% [label (command-menu-label name)] [parent m]
               [callback (lambda (i e) (run-command/safe name))])))
    (send item enable (command-enabled? c))))

;; Menu-order 40: its own group right after Find, where the HIG's Edit menu puts Spelling and
;; Grammar (the code editor's line commands follow at 80+, commands.rkt).
(register-submenu! "Spelling" #:menu "Edit" #:menu-order 40 populate!)
