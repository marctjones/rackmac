#lang racket/base
;; Captions drawn with their table or picture (docs/DOCLING-MODE-DESIGN.md §11.3, #513). Pure.
;;
;; A table or picture names its caption items in `captions`. Converters put them in two places: the
;; PDF reader makes them children of the float, after it in reading order; the HTML reader makes them
;; items of their own just before it. The page draws a table's captions directly above its grid and a
;; picture's directly below it, as Word inserts them and docling-core's HTML places them.
;;
;; That is presentation only. The save half (sync.rkt) orders each parent's children by the page's
;; sequence, so the page must be read back in reading order: `float-reading` undoes `float-display`,
;; moving each caption back to where the document as loaded had it relative to the other blocks of
;; its float, and leaving everything else, including what the person moved, in the page's order.
;;
;; A float's group is the float, the blocks after it that are its descendants (its children, text
;; inside a picture), and the captions it names that are adjacent to those. Only a block still labelled
;; `caption` counts as one: a caption made into a heading is drawn, and moved, where it stands. Groups are contiguous in
;; both orders, so the view replaces whole groups (`float-groups`).
(require racket/list "json.rkt" "model.rkt" "structure.rkt")
(provide float-display float-reading float-groups)

(define (ref-of x) (and (jobj? x) (jref x "$ref" #f)))
(define (eref e) (block-ref (entry-block e)))
(define (float? e) (memq (block-kind (entry-block e)) '(table picture)))
(define (table? e) (eq? (block-kind (entry-block e)) 'table))

;; Whether entry `e` is one of the captions `caps` names, and still a caption.
(define (caption-of? e caps)
  (and (member (eref e) caps) (equal? (block-label (entry-block e)) "caption")))

(define (captions-of d e)
  (define it (and (string? (eref e)) (docling-item d (eref e))))
  (if it (filter values (map ref-of (jref it "captions" '()))) '()))

;; Whether `ref` is a descendant of `anc` in `d` (new blocks, whose references are not the document's, are not).
(define (descendant? d ref anc)
  (let loop ([ref ref] [n 0])
    (define it (and (string? ref) (docling-item d ref)))
    (define parent (and it (ref-of (jref it "parent" #f))))
    (cond [(or (not parent) (> n 64)) #f]
          [(equal? parent anc) #t]
          [else (loop parent (add1 n))])))

;; The groups of reading-order entries `es`, as (list float-index member-indices ...), member indices
;; in reading order: for each float with captions, itself, its descendants after it, and its captions
;; adjacent to those (one just before the float, or one just after the run).
(define (float-groups es d)
  (define v (list->vector es))
  (define n (vector-length v))
  (for/list ([i (in-range n)]
             #:when (float? (vector-ref v i))
             [caps (in-value (captions-of d (vector-ref v i)))]
             #:when (pair? caps))
    (define f (eref (vector-ref v i)))
    (define run-end (let loop ([j (add1 i)]) (if (and (< j n) (descendant? d (eref (vector-ref v j)) f)) (loop (add1 j)) j)))
    (define (cap? j) (and (<= 0 j) (< j n) (caption-of? (vector-ref v j) caps)))
    (append (if (cap? (sub1 i)) (list (sub1 i)) '())
            (range i run-end)
            (if (and (cap? run-end) (not (cap? (sub1 i)))) (list run-end) '()))))

;; The page's order of reading-order entries `es`: a table's captions just above it, a picture's just
;; below it (before the text inside it).
(define (float-display es d)
  (define v (list->vector es))
  (define groups (float-groups es d))
  (define starts (for/hash ([g (in-list groups)]) (values (car g) g)))
  (define skip (for*/hash ([g (in-list groups)] [j (in-list g)]) (values j #t)))
  (append*
   (for/list ([i (in-range (vector-length v))])
     (cond
       [(hash-ref starts i #f)
        => (lambda (g)
             (define float-i (for/first ([j (in-list g)] #:when (float? (vector-ref v j))) j))
             (define caps (captions-of d (vector-ref v float-i)))
             (define (cap? j) (caption-of? (vector-ref v j) caps))
             (define cap-is (filter cap? g))
             (define rest (filter (lambda (j) (and (not (cap? j)) (not (= j float-i)))) g))
             (map (lambda (j) (vector-ref v j))
                  (if (table? (vector-ref v float-i))
                      (append cap-is (list float-i) rest)
                      (append (list float-i) cap-is rest))))]
       [(hash-ref skip i #f) '()]
       [else (list (vector-ref v i))]))))

;; Reading order from the page's order `es` (which may have been edited): in each float's group, its
;; captions go back to where the document `d` as loaded had them among the group's other blocks; the
;; other blocks keep the page's order. `base-index` maps a reference to its place in d's reading order.
(define (float-reading es d base-index)
  (define v (list->vector es))
  (define n (vector-length v))
  (define out '())
  (let loop ([i 0])
    (when (< i n)
      (define e (vector-ref v i))
      (cond
        [(and (float? e) (pair? (captions-of d e)))
         (define caps (captions-of d e))
         (define f (eref e))
         (define (cap? x) (caption-of? x caps))
         ;; the captions just above it on the page (already output) belong to its group
         (define above (let take ([acc '()]) (if (and (pair? out) (cap? (car out))) (let ([c (car out)]) (set! out (cdr out)) (take (cons c acc))) acc)))
         (define run-end (let more ([j (add1 i)]) (if (and (< j n) (or (cap? (vector-ref v j)) (descendant? d (eref (vector-ref v j)) f))) (more (add1 j)) j)))
         (define members (append above (list e) (for/list ([j (in-range (add1 i) run-end)]) (vector-ref v j))))
         (for ([x (in-list (restore-captions members cap? base-index))]) (set! out (cons x out)))
         (loop run-end)]
        [else (set! out (cons e out)) (loop (add1 i))])))
  (reverse out))

;; `members` with each caption put after the last other member that came before it as loaded (or
;; first); members without a place as loaded keep theirs, and so does a group with a new caption.
(define (restore-captions members cap? base-index)
  (define caps (filter cap? members))
  (define others (filter (lambda (x) (not (cap? x))) members))
  (define (idx x) (hash-ref base-index (eref x) #f))
  (cond
    [(or (null? caps) (not (andmap idx caps))) members]
    [else
     (for/fold ([acc others]) ([c (in-list (sort caps < #:key idx))])
       (define after (for/last ([x (in-list acc)] [k (in-naturals)] #:when (and (idx x) (< (idx x) (idx c)) (not (cap? x)))) k))
       (define-values (a b) (split-at acc (if after (add1 after) 0)))
       ;; captions that were before this one stay before it
       (define-values (b-caps b-rest) (splitf-at b (lambda (x) (and (cap? x) (idx x) (< (idx x) (idx c))))))
       (append a b-caps (list c) b-rest))]))
