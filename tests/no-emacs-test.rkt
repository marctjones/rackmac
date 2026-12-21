#lang racket/base
;; Guard: the default product is completely free of Emacs vocabulary (docs/DEVELOPMENT.md
;; "A native app, not Emacs."; the old re-plan §8 "default-no-emacs"). No Emacs preset ships
;; (dropped 2026-10-10); this file makes sure nothing in the default registry leaks Emacs names.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/list racket/string racket/file racket/runtime-path racket/port
         "../rackmac/command.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/mode.rkt")

(define-runtime-path rackmac-dir "../rackmac")

;; Word-boundary patterns so "bookmark", "Markdown" and "remark" pass, but the real Emacs
;; names and vocabulary fail. Matched case-insensitively.
(define emacs-patterns
  (list #px"(?i:\\bemacs\\b)"
        #px"(?i:\\bbuffers?\\b)"
        #px"(?i:\\byank\\b)"
        #px"(?i:\\bkill-)"
        #px"(?i:\\bm-x\\b)"
        #px"(?i:\\bc-x\\b)"
        #px"(?i:\\bminibuffer\\b)"
        #px"(?i:\\bmode line\\b)"
        #px"(?i:\\bmajor mode\\b)"
        #px"(?i:\\bminor mode\\b)"
        #px"(?i:\\bisearch\\b)"
        #px"[*]scratch[*]"
        #px"(?i:[*]messages[*])"
        #px"(?i:\\binit\\.el\\b)"
        #px"(?i:\\bdescribe-)"
        #px"(?i:\\bapropos\\b)"))

(define (emacs-term-in s)
  (and (string? s) (not (string=? s ""))
       (for/first ([p (in-list emacs-patterns)] #:when (regexp-match? p s)) p)))

(define (check-clean! label s)
  (define hit (emacs-term-in s))
  (check-false hit (format "~a contains Emacs vocabulary (~a): ~s" label hit s)))

(test-case "no registered command's title, help, doc, category, menu or aliases names Emacs"
  (for ([c (all-commands)])
    (define n (command-name c))
    (check-clean! (format "~a title" n) (command-title c))
    (check-clean! (format "~a help" n) (command-help c))
    (check-clean! (format "~a doc" n) (command-doc c))
    (check-clean! (format "~a category" n) (command-category c))
    (check-clean! (format "~a menu" n) (command-menu c))
    (for ([a (command-aliases c)])
      (check-clean! (format "~a alias" n) a))))

(test-case "no mode's label or doc names Emacs"
  (for ([m (append (all-modes 'major) (all-modes 'minor))])
    (check-clean! (format "~a label" (mode-name m)) (mode-label m))
    (check-clean! (format "~a doc" (mode-name m)) (mode-doc m))))

(test-case "word-boundary patterns let ordinary words through, but still catch real Emacs terms"
  (check-false (emacs-term-in "Bookmark this page"))
  (check-false (emacs-term-in "Markdown"))
  (check-false (emacs-term-in "remark"))
  (check-false (emacs-term-in "a killer feature"))
  (check-not-false (emacs-term-in "the buffer contents"))
  (check-not-false (emacs-term-in "kill-region")))

;; #264: command IDs show up in palette search and Explain a Command, so they use office words
;; too. (Renamed once, pre-release: close-buffer → close-tab, eval-selection → run-selection, …)
(test-case "no built-in command ID uses Emacs words"
  (define id-patterns (list #px"\\bbuffers?\\b" #px"major-mode" #px"minor-mode" #px"^eval-" #px"\\byank\\b"
                            #px"\\bkill-" #px"\\binit-file\\b"))
  (for ([c (all-commands)])
    (define id (symbol->string (command-name c)))
    (for ([p id-patterns])
      (check-false (regexp-match? p id) (format "command ID ~a matches ~a" id (object-name p))))))
