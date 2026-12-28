#lang racket/base
;; The tree of a Markdown note's value. A text is parsed once: the look and the headings ask for it in the background at about the same time, and a command soon after
;; finds it there. A command on a text that has just changed parses it itself.
;;
;; Only the last few trees are kept. The documents' log keeps the text before and after each of its thousands of commits, so a table from text to tree,
;; weak or not, would keep the tree of every text that was ever parsed, and a tree is many times as large as its text.
(require racket/contract/base racket/list "../rackmac-kernel/part/text.rkt" (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/headings.rkt" doc-heading-text document-headings))
(provide (contract-out
          [parsed (-> document? md:document?)]
          [parsed-text (-> rope? md:document?)]                        ; the same of its text
          [heading-titles (-> md:document? (listof string?))]))        ; the words of each heading, without their marks

(define most-trees 4)       ; the notes that are looked at in turn, side by side
(define trees (box '()))    ; (cons (weak-box text) tree), the last one used first. Background tasks and the window's thread both change it
(define (parsed value) (parsed-text (document-text value)))
(define (heading-titles doc) (map doc-heading-text (document-headings doc)))
(define (parsed-text text)
  (define (its? kept) (eq? (weak-box-value (car kept)) text))
  (define now (unbox trees))
  (define found (findf its? now))
  (cond
    [(and found (eq? found (first now))) (cdr found)]
    [else
     (define new (or found (cons (make-weak-box text) (md:parse-document (rope->string text) #:extensions md:all-extensions))))
     (let keep! ()
       (define old (unbox trees))
       (define others (filter (lambda (kept) (and (weak-box-value (car kept)) (not (its? kept)))) old))
       (unless (box-cas! trees old (cons new (take others (min (length others) (sub1 most-trees))))) (keep!)))
     (cdr new)]))
