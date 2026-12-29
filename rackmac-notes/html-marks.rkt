#lang racket/base
;; <u>, <sub> and <sup> in a note's words, for what a note is exported as: Markdown has no marks of its own for them. An open one and the next that closes it, among the words of one
;; paragraph or one mark, are one thing with what is between.
(require racket/contract/base racket/list (prefix-in md: "../rackmac-markdown/main.rkt"))
(provide
 (contract-out
  [struct html-mark ([name (or/c "u" "sub" "sup")] [children list?])]
  [html-marks (-> (listof (or/c md:inline? html-mark?)) (-> md:inline? string?) (listof (or/c md:inline? html-mark?)))]))      ; written: an inline as it stands in the note

(struct html-mark (name children) #:transparent)
(define (html-marks is written)
  (define (named i rx) (and (md:raw-html? i) (cond [(regexp-match rx (written i)) => (lambda (m) (string-downcase (cadr m)))] [else #f])))
  (let loop ([is is])
    (cond
      [(null? is) '()]
      [(named (first is) open-one)
       => (lambda (name)
            (define all (rest is))
            (define end                ; of the close one that is not of another in it
              (for/fold ([deep 1] [at #f] #:result at) ([i (in-list all)] [k (in-naturals)] #:break at)
                (cond [(equal? name (named i open-one)) (values (add1 deep) #f)]
                      [(equal? name (named i close-one)) (values (sub1 deep) (and (= deep 1) k))]
                      [else (values deep #f)])))
            (if end (cons (html-mark name (loop (take all end))) (loop (drop all (add1 end)))) (cons (first is) (loop all))))]
      [else (cons (first is) (loop (rest is)))])))
(define open-one #px"^<(?i:(u|sub|sup))\\s*>$")
(define close-one #px"^</(?i:(u|sub|sup))\\s*>$")
