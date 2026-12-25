#lang racket/base
;; The lists of OpenDocument texts and slides (part 3, 16.30 to 16.32): what stands before an item, and where the item stands.
(require racket/contract/base racket/list racket/string "../rackmac-docx/numbering.rkt" "../rackmac-docx/xml.rkt" (only-in "../rackmac-pptx/text.rkt" plain-bullet) "package.rkt" "styles.rkt")
(define level/c (integer-in 0 9))        ; from 0
(define levels/c (vectorof (or/c #f x?)))
(provide
 (contract-out
  [max-levels exact-positive-integer?]
  [new-counts (-> vector?)]
  [levels-of (-> (or/c #f x?) levels/c)]
  [count-item! (-> vector? levels/c level/c (or/c #f string?) void?)]        ; start: the number that it is given, or #f for the next one
  [label-of (-> vector? levels/c level/c string?)]                           ; "" for none
  [level-indents (-> (or/c #f x?) (cons/c real? real?))]
  [paragraphs-in (->* (list?) (real?) list?)]))

(define max-levels 10)
(define most-counted 30000)          ; the largest number that a list begins with

;; counts: of each level, the number of its last item, or #f.
(define (new-counts) (make-vector max-levels #f))
;; The levels of a list style, or of the headings: a vector of elements or #f.
(define (levels-of e)
  (define v (make-vector max-levels #f))
  (for ([k (in-list (if e (x-elements e) '()))])
    (define n (count-of (x-attr k 'text:level) 0 1000))
    (when (<= 1 n max-levels) (vector-set! v (sub1 n) k)))
  v)
;; The next item of a level (from 0) is counted.
(define (count-item! counts levels level start)
  (define first-one (count-of (let ([e (vector-ref levels level)]) (and e (x-attr e 'text:start-value))) 1 most-counted))
  (vector-set! counts level (cond [start (count-of start 1 most-counted)] [(vector-ref counts level) => add1] [else first-one]))
  (for ([i (in-range (add1 level) max-levels)]) (vector-set! counts i #f)))
(define (label-of counts levels level)
  (define e (vector-ref levels level))
  (define (number-at i)
    (define its (vector-ref levels i))
    (define kind (and its (case (x-attr its 'style:num-format) [("" #f) #f] [("i") "lowerRoman"] [("I") "upperRoman"] [("a") "lowerLetter"] [("A") "upperLetter"] [else "decimal"])))
    (define n (or (vector-ref counts i) (count-of (and its (x-attr its 'text:start-value)) 1 most-counted)))
    (and kind (or (format-number n kind) (number->string n))))
  (define (around s) (string-append (plain (x-attr e 'style:num-prefix "")) s (plain (x-attr e 'style:num-suffix ""))))
  (define label
    (case (and e (x-name e))
      [(#f) ""]
      [(text:list-level-style-bullet) (let ([c (x-attr e 'text:bullet-char "")]) (if (string=? c "") "" (around (bullet (string-ref c 0) (x-attr (or (element e 'style:text-properties) e) 'fo:font-family)))))]
      [(text:list-level-style-image) "\u2022"]
      [else
       (define shape (x-attr e 'loext:num-list-format))
       (cond [(not (number-at level)) ""]
             [(and shape (regexp-match? #rx"%[0-9]+%" shape))
              (regexp-replace* #px"%([0-9]{1,2})%" shape (lambda (_all n) (let ([i (sub1 (string->number n))]) (or (and (<= 0 i level) (number-at i)) ""))))]
             [else (define shown (count-of (x-attr e 'text:display-levels) 1 max-levels))
                   (around (string-join (filter values (for/list ([i (in-range (max 0 (- (add1 level) shown)) (add1 level))]) (number-at i))) "."))])]))
  (string->immutable-string (if (> (string-length label) 60) (substring label 0 60) label)))
;; One of a font of pictures has no meaning in another font.
(define (of-pictures? c) (memv (char-general-category c) '(co cn cc)))
(define (bullet c font) (if (of-pictures? c) (let-values ([(sign _font) (plain-bullet (string c) (and font (string-trim font "'")))]) (if (of-pictures? (string-ref sign 0)) "\u2022" sign)) (string c)))
(define (plain s) (list->string (filter (lambda (c) (not (of-pictures? c))) (string->list s))))
;; Where the items of a level stand, in points: (cons indent first-line).
(define (level-indents e)
  (define p (element e 'style:list-level-properties))
  (define aligned (element p 'style:list-level-label-alignment))
  (define (length-in x name) (or (points (and x (x-attr x name))) 0))
  (cond [(and aligned (or (x-attr aligned 'fo:margin-left) (x-attr aligned 'fo:text-indent))) (cons (length-in aligned 'fo:margin-left) (length-in aligned 'fo:text-indent))]
        [else (define label (length-in p 'text:min-label-width))
              (cons (+ (length-in p 'text:space-before) label) (- label))]))

;; The paragraphs of a part of the document, those in lists and tables too; at most so many.
(define (paragraphs-in elements [most +inf.0])
  (define found '())
  (let look ([all elements])
    (for ([e (in-list all)] #:break (>= (length-up-to found 2) most))
      (case (x-name e)
        [(text:p text:h) (set! found (cons e found))]
        [(office:change-info office:annotation) (void)]
        [else (look (x-elements e))])))
  (reverse found))
(define (length-up-to l n) (cond [(or (null? l) (zero? n)) 0] [else (add1 (length-up-to (cdr l) (sub1 n)))]))
