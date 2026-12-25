#lang racket/base
;; YAML goes by lines: what a quote or a # means depends on where in its line it stands.
(require "marks.rkt")
(provide yaml-spans)

(define value #px"^(?i:true|false|yes|no|on|off|null|~|[-+]?[0-9][0-9_]*(?:[.][0-9]+)?(?:e[-+]?[0-9]+)?|[0-9]{4}-[0-9]{2}-[0-9]{2})$")

(define (yaml-spans s)
  (define n (string-length s))
  (define (blank? i) (memv (string-ref s i) '(#\space #\tab #\return)))
  (define (skip i end) (if (and (< i end) (blank? i)) (skip (add1 i) end) i))
  (define (back i from) (if (and (> i from) (blank? (sub1 i))) (back (sub1 i) from) i))
  (define (quote-at i) (and (< i n) (memv (string-ref s i) '(#\" #\')) #t))
  (define (behind-quote i) (if (char=? (string-ref s i) #\") (after s (add1 i) "\"" #:escape #\\) (after s (add1 i) "'")))
  (define (comment-at? i from) (and (char=? (string-ref s i) #\#) (or (= i from) (blank? (sub1 i)))))
  ;; the : behind a key that starts at i, or #f; a key that is not in quotes has nothing in it that divides a list in brackets
  (define (colon i end)
    (define from (if (quote-at i) (behind-quote i) i))
    (let loop ([j from])
      (cond [(>= j end) #f]
            [(or (comment-at? j i) (memv (string-ref s j) '(#\, #\[ #\{ #\] #\}))) #f]
            [(and (char=? (string-ref s j) #\:) (or (= (add1 j) end) (blank? (add1 j)))) (and (> j i) j)]
            [else (loop (add1 j))])))
  ;; block: how far the line is in whose value is the text below it that is further in, or #f
  (let line ([i 0] [spans '()] [block #f])
    (define end (line-end s i))
    (define first (skip i end))
    (define (next spans [block #f]) (if (>= end n) (reverse spans) (line (add1 end) spans block)))
    (cond
      [(and block (or (= first end) (> (- first i) block))) (next (if (= first end) spans (cons (list first (back end first) 'string) spans)) block)]
      [(= first end) (next spans)]
      [(and (= first i) (or (at? s i "---") (at? s i "...") (char=? (string-ref s i) #\%))) (next (cons (list i (back end i) 'keyword) spans))]
      [else
       (let part ([i first] [spans spans] [key? #t])
         (define at (skip i end))
         (define its-colon (and key? (< at end) (colon at end)))
         (define (go-on from spans [key? #f])
           ;; what a quote runs over is in later lines
           (if (> from end)
               (if (>= from n) (reverse spans) (line-rest from spans))
               (part from spans key?)))
         (define (line-rest from spans)
           (define its-end (line-end s from))
           (if (>= its-end n) (reverse spans) (line (add1 its-end) spans #f)))
         (cond
           [(>= at end) (next spans)]
           [(comment-at? at i) (next (cons (list at (back end at) 'comment) spans))]
           [(and key? (memv (string-ref s at) '(#\- #\?)) (or (= (add1 at) end) (blank? (add1 at)))) (part (add1 at) spans #t)]
           [its-colon (part (add1 its-colon) (cons (list at (back its-colon at) 'name) spans) #f)]
           [(and (memv (string-ref s at) '(#\| #\>)) (regexp-match? #px"^[|>][-+0-9]*[ \t\r]*(?:#.*)?$" (substring s at end)))
            (next (cons (list at (add1 at) 'keyword) spans) (- first (let up ([k first]) (if (or (zero? k) (char=? (string-ref s (sub1 k)) #\newline)) k (up (sub1 k))))))]
           [(quote-at at) (let ([to (behind-quote at)]) (go-on to (cons (list at to 'string) spans)))]
           [(memv (string-ref s at) '(#\& #\* #\!))
            (let ([to (let loop ([j at]) (if (or (>= j end) (blank? j)) j (loop (add1 j))))]) (part to (cons (list at to 'keyword) spans) #f))]
           [(memv (string-ref s at) '(#\[ #\] #\{ #\} #\,)) (part (add1 at) spans (and (memv (string-ref s at) '(#\{ #\,)) #t))]
           [else
            ;; a plain value, to a comment or to what divides a list in brackets
            (define to (let loop ([j at]) (if (or (>= j end) (comment-at? j at) (memv (string-ref s j) '(#\, #\] #\}))) j (loop (add1 j)))))
            (define its-end (back to at))
            (go-on (max to (add1 at)) (if (regexp-match? value (substring s at its-end)) (cons (list at its-end 'constant) spans) spans))]))])))
