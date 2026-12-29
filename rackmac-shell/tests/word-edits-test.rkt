#lang racket/base
(require rackunit racket/list "../word-edits.rkt")

(define (applied old edits) (for/fold ([s old]) ([e (in-list (reverse edits))]) (string-append (substring s 0 (first e)) (third e) (substring s (second e)))))

(test-case "the words that differ, and no more"
  (check-equal? (word-edits "Buy milk today." "Buy bread today.") '((4 8 "bread")))
  (check-equal? (word-edits "a b" "a b") '())
  (check-equal? (word-edits "" "new") '((0 0 "new")))
  (check-equal? (word-edits "one two three" "one three") '((4 8 "")))
  (check-equal? (word-edits "use two words here" "use a pair here") '((4 13 "a pair")) "the space between two changed words is in the change")
  (check-equal? (word-edits "two\nwords" "a\npair") '((0 3 "a") (4 9 "pair"))))

(test-case "what it gives makes the second text of the first"
  (define words '#("a" "bb" " " " " "\n" "." "\u00e9t\u00e9" "\U1F600"))
  (define (made n) (apply string-append (for/list ([_ (in-range n)]) (vector-ref words (random (vector-length words))))))
  (parameterize ([current-pseudo-random-generator (vector->pseudo-random-generator #(1 2 3 4 5 6))])
    (for ([_ (in-range 500)])
      (define-values (a b) (values (made (random 30)) (made (random 30))))
      (check-equal? (applied a (word-edits a b)) b)))
  (define-values (a b) (values (made 3000) (made 3000)))
  (check-equal? (applied a (word-edits a b)) b "also when they have too little in common to compare"))
