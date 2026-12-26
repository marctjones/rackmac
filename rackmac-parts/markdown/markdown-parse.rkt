#lang rackmac/part
;; The tree of a Markdown note's value. A text is parsed once: the look asks for it in the background, and a command soon after
;; finds it there. A command on a text that has just changed parses it itself.
;;
;; Only the last few trees are kept. The documents' log keeps the text before and after each of its thousands of commits, so a table from text to tree
;; would keep the tree of every text that was ever parsed, and a tree is many times as large as its text.
(require racket/list rackmac/text (prefix-in md: rackmac/markdown))
(provide parsed)

(define most-trees 4)
(define trees (box '()))    ; (cons text tree), the last one used first
(define (parsed value)
  (define text (document-text value))
  (define (its? kept) (eq? (car kept) text))
  (define now (unbox trees))
  (define found (findf its? now))
  (cond
    [(and found (eq? found (first now))) (cdr found)]
    [else
     (define new (or found (cons text (md:parse-document (rope->string text) #:extensions md:all-extensions))))
     (define others (filter (lambda (kept) (not (its? kept))) now))
     (set-box! trees (cons new (take others (min (length others) (sub1 most-trees)))))
     (cdr new)]))
