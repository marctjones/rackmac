#lang racket/base
;; The spell checker and what it must not check (#351), used by spell-engine.rkt (checked on a worker thread). No GUI.
;;
;; The checker is a parameter (`current-spell-checker`), so tests run with a fake one and no OS
;; service. It finds nothing until the app turns on the system checker (spell.rkt's
;; `enable-spell-checking!`; macOS's NSSpellChecker, spell-mac.rkt).
(provide (struct-out spell-checker) null-spell-checker current-spell-checker check-text-mask)

;; misspellings: string -> list of (start . end), in order, offsets into the string;
;; guesses: word -> list of replacement strings, best first; learn!: word -> void (the word is
;; correct from now on, in every document and, for the system checker, every app).
(struct spell-checker (misspellings guesses learn!))
(define null-spell-checker (spell-checker (lambda (s) '()) (lambda (w) '()) void))
(define current-spell-checker (make-parameter null-spell-checker))

(define url-rx #px"(?i:(?:https?|ftp|file|mailto):[^\\s<>()\\[\\]]*|www\\.[^\\s<>()\\[\\]]+|[\\w.+-]+@[\\w-]+(?:\\.[\\w-]+)+)")

;; `text` is the document's [start, end); `language-mask` the mask its Language names as its
;; `spell-mask` local (Markdown's skips code, link targets and the like: md-spell-mask.rkt), or #f:
;; (text start) -> list of (start . end), offsets into text. Returns the text with everything that
;; must not be checked replaced by spaces (so offsets are unchanged), and characters above U+FFFF
;; replaced too, since the system checker counts in UTF-16.
(define (check-text-mask text start language-mask)
  (define out (string-copy text))
  (define n (string-length text))
  (define (blank! a b) (for ([i (in-range (max 0 a) (min n b))]) (string-set! out i #\space)))
  (for ([i (in-range n)] #:when (> (char->integer (string-ref text i)) #xFFFF))
    (string-set! out i #\space))
  (for ([m (in-list (regexp-match-positions* url-rx text))]) (blank! (car m) (cdr m)))
  (when language-mask
    (for ([m (in-list (language-mask text start))]) (blank! (car m) (cdr m))))
  out)
