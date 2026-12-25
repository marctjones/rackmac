#lang racket/base
;; Bookmarks, and the ranges that some may edit in a protected document: each is two marks, where it begins and where it ends, which may stand in a cell or between
;; two. When cells go or are merged, one of the two can go with them, or what is between them can move away. A comment's range is not looked after here, since
;; comment-changes.rkt puts it where the text has it.
(require racket/contract/base racket/list racket/set "model.rkt" "xml.rkt")
(provide (contract-out
          ;; after: the blocks that the blocks before became. Each range in them covers what it did, as far as that is still there, and nothing else that was
          ;; there before. One that covers nothing any more is its two marks beside each other, where one of them is left.
          [with-whole-ranges (-> list? list? list?)]))

(define kinds '#hasheq((w:bookmarkStart . bookmark) (w:bookmarkEnd . bookmark) (w:permStart . perm) (w:permEnd . perm)))
(define (half? k) (and (x? k) (hash-has-key? kinds (x-name k))))
(define (begins? k) (and (memq (x-name k) '(w:bookmarkStart w:permStart)) #t))
(define (range-of k) (cons (hash-ref kinds (x-name k)) (x-attr k 'w:id)))
(define (key k) (cons (x-name k) (x-attr k 'w:id)))

(define (with-whole-ranges before after)
  (define touched (for/set ([i (in-list (items-of (filter (lambda (b) (not (memq b after))) before)))] #:when (half? i)) (range-of i)))
  (define moves (if (set-empty? touched) '() (filter values (moves-for (ranges-in (items-of before)) (items-of before) (items-of after) touched))))
  (if (null? moves) after (moved after moves)))

;; ---- what is covered ----------------------------------------------------------------------------------

;; What is in the blocks, in order: the marks, and all else that a range can cover. A paragraph with nothing in it is there by its id.
(define (items-of blocks)
  (let in ([blocks blocks] [inline? #f])
    (append*
     (for/list ([b (in-list blocks)])
       (cond
         [(para? b) (define its (in (para-kids b) #t))
                    (if (andmap half? its) (append its (list (empty-one b))) its)]
         [(or (tbl? b) (row? b) (cell? b)) (in (kids-of b) #f)]
         [(or (half? b) (run? b)) (list b)]
         [(or (rev? b) (wrap? b)) (in (kids-of b) #t)]
         [(x? b) (define its (in (x-kids b) #t))
                 (cond [(ormap half? its) its] [(or inline? (memq (x-name b) '(w:sdt w:customXml))) (list b)] [else '()])]
         [else '()])))))
(define (empty-one p) (string->symbol (format "~a" (para-id p))))

;; range -> (vector its beginning, its end, from, to), the last two as the numbers of the items that are no marks. Not one whose marks are not one pair in order, nor a
;; bookmark of a table's columns, which covers what its attributes say.
(define (ranges-in items)
  (define-values (ranges _n twice)
    (for/fold ([ranges (hash)] [n 0] [twice (set)]) ([i (in-list items)])
      (cond
        [(not (half? i)) (values ranges (add1 n) twice)]
        [else
         (define r (range-of i))
         (define it (hash-ref ranges r #f))
         (cond [(and (begins? i) (not it) (not (x-attr i 'w:colFirst))) (values (hash-set ranges r (vector i #f n #f)) n twice)]
               [(and (not (begins? i)) it (not (vector-ref it 1))) (values (hash-set ranges r (vector (vector-ref it 0) i (vector-ref it 2) n)) n twice)]
               [else (values ranges n (set-add twice r))])])))
  (for/hash ([(r it) (in-hash ranges)] #:when (and (vector-ref it 1) (not (set-member? twice r)))) (values r it)))

;; ---- what is to move ------------------------------------------------------------------------------------

;; Both marks go, and stand again before `first` and after `last`: an item each. When first is #f, both stand where the mark `last` is.
(struct move (range begins ends first last))

(define (moves-for ranges before after touched)
  (define numbers (for/hasheq ([i (in-list (filter (lambda (i) (not (half? i))) before))] [n (in-naturals)]) (values i n)))
  (define marks (for/hash ([i (in-list after)] [at (in-naturals)] #:when (half? i)) (values (key i) at)))
  (define old (for*/list ([(i at) (in-indexed after)] [n (in-value (and (not (half? i)) (hash-ref numbers i #f)))] #:when n) (vector i at n)))
  (for/list ([r (in-set touched)] #:when (hash-has-key? ranges r))
    (define-values (begins ends from to) (vector->values (hash-ref ranges r)))
    (define-values (start end) (values (hash-ref marks (key begins) #f) (hash-ref marks (key ends) #f)))
    (define its (filter (lambda (o) (< (sub1 from) (vector-ref o 2) to)) old))
    (define whole? (and start end (< start end)))
    (cond
      [(null? its) (and (not whole?) (or start end) (move r begins ends #f (if end ends begins)))]
      [(and whole? (equal? its (filter (lambda (o) (< start (vector-ref o 1) end)) old))) #f]
      [else (move r begins ends (vector-ref (first its) 0) (vector-ref (last its) 0))])))
(define (in-indexed l) (in-parallel l (in-naturals)))

(define (moved blocks moves)
  (define ranges (for/set ([m (in-list moves)]) (move-range m)))
  (define (beginnings i) (for/list ([m (in-list moves)] #:when (eq? i (move-first m))) (move-begins m)))
  (define (endings i) (for/list ([m (in-list moves)] #:when (and (move-first m) (eq? i (move-last m)))) (move-ends m)))
  (define (round i kids) (append (beginnings i) kids (endings i)))
  (let in ([kids blocks])
    (append*
     (for/list ([k (in-list kids)])
       (cond
         [(and (half? k) (set-member? ranges (range-of k)))
          (append* (for/list ([m (in-list moves)] #:when (and (not (move-first m)) (equal? (key k) (key (move-last m))))) (list (move-begins m) (move-ends m))))]
         [(half? k) (list k)]
         [(para? k) (list (with-kids k (round (empty-one k) (in (para-kids k)))))]
         [else (round k (list (with-kids k (in (kids-of k)))))])))))

(define (kids-of b)
  (cond [(para? b) (para-kids b)] [(tbl? b) (tbl-kids b)] [(row? b) (row-kids b)] [(cell? b) (cell-kids b)]
        [(rev? b) (rev-kids b)] [(wrap? b) (wrap-kids b)] [(x? b) (x-kids b)] [else '()]))
;; The very one it was when they are the same.
(define (with-kids b new)
  (define kids (kids-of b))
  (cond [(and (= (length new) (length kids)) (andmap eq? new kids)) b]
        [(para? b) (struct-copy para b [kids new])] [(tbl? b) (struct-copy tbl b [kids new])] [(row? b) (struct-copy row b [kids new])] [(cell? b) (struct-copy cell b [kids new])]
        [(rev? b) (struct-copy rev b [kids new])] [(wrap? b) (struct-copy wrap b [kids new])] [else (struct-copy x b [kids new])]))
