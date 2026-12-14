#lang racket/base
;; The spell checker and what it must not check (#351), shared by spell.rkt (text% tabs, checked on
;; an idle timer) and spell-engine.rkt (the new engine's tabs, checked on a worker thread). No GUI.
;;
;; The checker is a parameter (`current-spell-checker`), so tests run with a fake one and no OS
;; service. It finds nothing until the app turns on the system checker (spell.rkt's
;; `enable-spell-checking!`; macOS's NSSpellChecker, spell-mac.rkt).
(require (only-in "markdown-lib.rkt" style-runs run-start run-end run-roles run-node link? link-kind))
(provide (struct-out spell-checker) null-spell-checker current-spell-checker check-text-mask)

;; misspellings: string -> list of (start . end), in order, offsets into the string;
;; guesses: word -> list of replacement strings, best first; learn!: word -> void (the word is
;; correct from now on, in every document and, for the system checker, every app).
(struct spell-checker (misspellings guesses learn!))
(define null-spell-checker (spell-checker (lambda (s) '()) (lambda (w) '()) void))
(define current-spell-checker (make-parameter null-spell-checker))

;; Roles whose text is not prose: code, link targets, wiki links, tags, HTML, front matter, and
;; markup characters (fence info strings, list markers).
(define skip-roles '(code code-block link-dest wiki-link tag html front-matter markup))
(define (skip-run? r)
  (or (for/or ([role (in-list (run-roles r))]) (memq role skip-roles))
      (let ([n (run-node r)]) (and (link? n) (memq (link-kind n) '(literal autolink)) #t))))

(define url-rx #px"(?i:(?:https?|ftp|file|mailto):[^\\s<>()\\[\\]]*|www\\.[^\\s<>()\\[\\]]+|[\\w.+-]+@[\\w-]+(?:\\.[\\w-]+)+)")

;; `text` is the document's [start, end); `doc` its Markdown document or #f. Returns the text
;; with everything that must not be checked replaced by spaces (so offsets are unchanged), and
;; characters above U+FFFF replaced too, since the system checker counts in UTF-16.
(define (check-text-mask text start doc)
  (define out (string-copy text))
  (define n (string-length text))
  (define (blank! a b) (for ([i (in-range (max 0 a) (min n b))]) (string-set! out i #\space)))
  (for ([i (in-range n)] #:when (> (char->integer (string-ref text i)) #xFFFF))
    (string-set! out i #\space))
  (for ([m (in-list (regexp-match-positions* url-rx text))]) (blank! (car m) (cdr m)))
  (when doc
    (for ([r (in-list (style-runs doc #:start start #:end (+ start n)))] #:when (skip-run? r))
      (blank! (- (run-start r) start) (- (run-end r) start))))
  out)
