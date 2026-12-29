#lang racket/base
;; What the slides of an OpenDocument presentation go by, and what stands on them: for the reader (slides.rkt) and for changing them (slides-edit.rkt), which must agree.
(require racket/contract/base racket/list "../rackmac-docx/xml.rkt" "package.rkt")
(define place/c (listof exact-nonnegative-integer?))
(provide
 (contract-out
  [pages-in (-> x? (listof x?))]                         ; the slides, from the outermost element of content.xml
  ;; A name for each that stays its own wherever it is moved: the one in the file, where no other slide has it, and otherwise by its number.
  [page-keys (-> (listof x?) (listof string?))]
  ;; element -> its place on the slide, the steps down through the elements. Drawn things, what is in a group too, and the cells of tables; not a cell that stands for several.
  [element-places (-> x? (hash/c x? place/c))]
  [element-at (-> x? place/c (or/c #f x?))]
  [with-element (-> x? place/c (-> x? x?) (or/c #f x?))]       ; the slide with that element changed, or #f when nothing is there
  [things-on (-> x? (listof (cons/c exact-nonnegative-integer? (or/c #f string?))))]      ; its place among the elements of the slide, and what it goes by, or #f
  [holder-in (-> x? (or/c #f x?))]                       ; of a thing, the element that has its words in it, or #f where a person types none
  [with-holder (-> x? (-> x? x?) x?)]
  [notes-frame (-> x? (or/c #f x?))]                     ; the one on a slide that has the notes
  [to-fill-in? (-> x? boolean?)]))                       ; a title or a text that the layout asks for and nobody typed

(define (pages-in root) (let ([its (element root 'office:body 'office:presentation)]) (if its (filter (lambda (k) (eq? (x-name k) 'draw:page)) (x-elements its)) '())))
(define (page-keys pages)
  (define counts (for/fold ([h (hash)]) ([p (in-list pages)]) (hash-update h (x-attr p 'draw:name "") add1 0)))
  (for/list ([p (in-list pages)] [i (in-naturals 1)])
    (define name (x-attr p 'draw:name ""))
    (if (and (not (string=? name "")) (= (hash-ref counts name) 1)) name (format "\u0001~a" i))))

(define drawn
  '(draw:g draw:a draw:frame draw:custom-shape draw:rect draw:circle draw:ellipse draw:line draw:connector draw:measure draw:polyline draw:polygon draw:regular-polygon draw:path draw:caption
    dr3d:scene draw:control))
(define with-more-inside '(draw:g draw:a draw:frame table:table table:table-rows table:table-header-rows table:table-row-group table:table-row))
(define (once? cell) (and (eq? (x-name cell) 'table:table-cell) (member (x-attr cell 'table:number-columns-repeated "1") '("1"))))
(define (element-places page)
  (define found (make-hasheq))
  (let walk ([e page] [place '()] [once-here? #t])
    (for ([k (in-list (x-elements e))] [i (in-naturals)])
      (define its (cons i place))
      (define its-once? (and once-here? (or (not (eq? (x-name k) 'table:table-row)) (equal? (x-attr k 'table:number-rows-repeated "1") "1"))))
      (when (or (memq (x-name k) drawn) (and its-once? (once? k))) (hash-set! found k (reverse its)))
      (when (memq (x-name k) with-more-inside) (walk k its its-once?))))
  found)
(define (element-at page place)
  (for/fold ([e page]) ([i (in-list place)]) (let ([ks (if e (x-elements e) '())]) (and (< i (length ks)) (list-ref ks i)))))
(define (with-element e place change)
  (cond
    [(null? place) (change e)]
    [else
     (define-values (made found?)
       (for/fold ([made '()] [found? #f] [i 0] #:result (values (reverse made) found?)) ([k (in-list (x-kids e))])
         (cond [(not (x? k)) (values (cons k made) found? i)]
               [(= i (car place)) (let ([new (with-element k (cdr place) change)]) (values (cons new made) (and new #t) (add1 i)))]
               [else (values (cons k made) found? (add1 i))])))
     (and found? (struct-copy x e [kids made]))]))
(define (things-on page)
  (for/list ([k (in-list (x-elements page))] [i (in-naturals)] #:when (memq (x-name k) drawn))
    (cons i (or (x-attr k 'xml:id) (x-attr k 'draw:id) (x-attr k 'draw:name)))))

(define worded '(draw:custom-shape draw:rect draw:circle draw:ellipse draw:line draw:polyline draw:polygon draw:regular-polygon draw:path draw:caption table:table-cell))
(define (holder-in e) (cond [(eq? (x-name e) 'draw:frame) (element e 'draw:text-box)] [(memq (x-name e) worded) e] [else #f]))
(define (with-holder e change)
  (define its (holder-in e))
  (cond [(eq? its e) (change e)]
        [else (struct-copy x e [kids (map (lambda (k) (if (eq? k its) (change its) k)) (x-kids e))])]))
(define (notes-frame page)
  (for/first ([e (in-list (let ([n (element page 'presentation:notes)]) (if n (x-elements n) '())))] #:when (and (eq? (x-name e) 'draw:frame) (equal? (x-attr e 'presentation:class) "notes"))) e))
(define (to-fill-in? e) (and (equal? (x-attr e 'presentation:placeholder) "true") (member (x-attr e 'presentation:class) '("title" "subtitle" "outline")) (element e 'draw:text-box) #t))
