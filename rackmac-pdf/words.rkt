#lang racket/base
;; The letters of a PDF page and where each stands: what is under the pointer, what a selection covers, and where words are found. A place is a number of
;; letters from the start of the page's text, as in a string. A letter with no box, such as the end of a line, stands nowhere.
(require racket/contract/base racket/list racket/string "answers.rkt")
(define count/c exact-nonnegative-integer?)
(define box/c (list/c real? real? real? real?))       ; left, top, right and bottom, in points from the top left of the page
(provide
 (contract-out
  ;; The place nearest to a point, before or after the letter there; 0 on a page without letters.
  [words-place-at (-> pdf-words? real? real? count/c)]
  ;; Whether a letter is there.
  [words-at? (-> pdf-words? real? real? boolean?)]
  ;; Boxes that cover the letters from one place to another, one for each stretch of a line.
  [words-boxes (-> pdf-words? count/c count/c (listof box/c))]
  ;; The word, and the line, that a place is in, as the places where it begins and ends.
  [words-word-at (-> pdf-words? count/c (cons/c count/c count/c))]
  [words-line-at (-> pdf-words? count/c (cons/c count/c count/c))]
  ;; Where words stand in a page's text. A space in them stands for the end of a line too, and a word that is broken at the end of a line with a hyphen is found.
  [words-find (->* (string? string?) (#:case? boolean?) (listof (cons/c count/c count/c)))]))

(define (letters w) (string-length (pdf-words-text w)))
;; p: the places of a page's letters.
(define (left p i) (vector-ref p (* 4 i)))
(define (top p i) (vector-ref p (+ (* 4 i) 1)))
(define (right p i) (vector-ref p (+ (* 4 i) 2)))
(define (bottom p i) (vector-ref p (+ (* 4 i) 3)))
(define (stands? p i) (and (> (right p i) (left p i)) (> (bottom p i) (top p i))))

(define (words-place-at w x y)
  (define p (pdf-words-places w))
  (define (off v from to) (cond [(< v from) (- from v)] [(> v to) (- v to)] [else 0]))
  ;; the line counts for more than the place in it, so that a point beside a short line is at its end
  (define-values (nearest _distance)
    (for/fold ([nearest #f] [least +inf.0]) ([i (in-range (letters w))] #:when (stands? p i))
      (define far (+ (* 10 (off y (top p i) (bottom p i))) (off x (left p i) (right p i))))
      (if (< far least) (values i far) (values nearest least))))
  (cond [(not nearest) 0]
        [(> x (/ (+ (left p nearest) (right p nearest)) 2)) (add1 nearest)]
        [else nearest]))
(define (words-at? w x y)
  (define p (pdf-words-places w))
  (for/or ([i (in-range (letters w))]) (and (stands? p i) (<= (left p i) x (right p i)) (<= (top p i) y (bottom p i)))))

(define (words-boxes w from to)
  (define p (pdf-words-places w))
  (define end (min to (letters w)))
  (define-values (done now)
    (for/fold ([done '()] [now #f]) ([i (in-range (min from end) end)] #:when (stands? p i))
      (define its (list (left p i) (top p i) (right p i) (bottom p i)))
      (cond [(not now) (values done its)]
            [(goes-on? now its) (values done (list (min (first now) (first its)) (min (second now) (second its)) (max (third now) (third its)) (max (fourth now) (fourth its))))]
            [else (values (cons now done) its)])))
  (reverse (if now (cons now done) done)))
;; Whether a letter is on the line of this box and follows it, with no more than a wide space between. Letters written right to left go on at its left.
(define (goes-on? now its)
  (define high (- (fourth its) (second its)))
  (and (> (- (min (fourth now) (fourth its)) (max (second now) (second its))) (/ (min high (- (fourth now) (second now))) 2))
       (<= (- (first its) (third now)) (* 2 high))
       (<= (- (first now) (third its)) (* 2 high))))

(define (stretch w place in?)
  (define s (pdf-words-text w))
  (define n (string-length s))
  (define at (cond [(and (< place n) (in? (string-ref s place))) place] [(and (<= 1 place n) (in? (string-ref s (sub1 place)))) (sub1 place)] [else #f]))
  (if at
      (cons (let loop ([i at]) (if (and (> i 0) (in? (string-ref s (sub1 i)))) (loop (sub1 i)) i))
            (let loop ([i at]) (if (and (< i n) (in? (string-ref s i))) (loop (add1 i)) i)))
      (let ([here (min place n)]) (cons here here))))
(define (in-word? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\_ #\' #\u2019)) (memq (char-general-category c) '(mn mc me))))
(define (words-word-at w place) (stretch w place in-word?))
(define (words-line-at w place) (stretch w place (lambda (c) (not (memv c '(#\newline #\return))))))

(define hyphen-break "(?:[-\u00AD\u2010]?[\r\n]+|\u00AD)?")
(define (words-find text words #:case? [case? #f])
  (define parts (string-split (plain-letters words)))
  (cond
    [(null? parts) '()]
    [else
     (define (broken part) (string-join (for/list ([c (in-string part)]) (regexp-quote (string c))) hyphen-break))
     (regexp-match-positions* (pregexp (string-append (if case? "" "(?i:") (string-join (map broken parts) "\\s+") (if case? "" ")"))) text)]))
