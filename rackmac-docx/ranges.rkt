#lang racket/base
;; Bookmarks, and the ranges that some may edit in a protected document: each is two marks, where it begins and where it ends, which may stand in a cell or between
;; two. When a row or a column takes one of the two along, the other half would be alone, and what refers to the bookmark would lead nowhere.
(require racket/contract/base racket/list racket/set "model.rkt" "xml.rkt")
(provide (contract-out
          ;; after: the blocks that the blocks before became. A half that is gone from them stands beside its other half, when that is still there,
          ;; and so does a beginning that came after its end, as when the cell with the end was merged into one of the row above.
          [with-whole-ranges (-> list? list? list?)]))

(define others '#hasheq((w:bookmarkStart . w:bookmarkEnd) (w:bookmarkEnd . w:bookmarkStart) (w:permStart . w:permEnd) (w:permEnd . w:permStart)))
(define (half? k) (and (x? k) (hash-has-key? others (x-name k))))
(define (key k) (cons (x-name k) (x-attr k 'w:id)))
(define (key-of-other k) (cons (hash-ref others (x-name k)) (x-attr k 'w:id)))
(define (begins? k) (and (memq (x-name k) '(w:bookmarkStart w:permStart)) #t))

(define (with-whole-ranges before after)
  (define changed (for/list ([b (in-list before)] #:unless (memq b after)) b))
  (define left (halves-in (filter (lambda (b) (not (memq b before))) after)))
  (define kept (list->set (map key left)))
  (define late
    (for/fold ([late (set)] [ended (set)] #:result late) ([k (in-list left)])
      (cond [(not (begins? k)) (values late (set-add ended (key k)))]
            [(set-member? ended (key-of-other k)) (values (set-add late (key k)) ended)]
            [else (values late ended)])))
  (define gone (for/hash ([k (in-list (halves-in changed))] #:when (or (set-member? late (key k)) (not (set-member? kept (key k))))) (values (key k) k)))
  (define (whole kids)
    (append* (for/list ([k (in-list kids)] #:unless (and (half? k) (set-member? late (key k))))
               (define other (and (half? k) (hash-ref gone (key-of-other k) #f)))
               (cond [(not other) (list (mapped k whole))] [(begins? k) (list k other)] [else (list other k)]))))
  (if (hash-empty? gone) after (whole after)))

(define (halves-in blocks) (append* (for/list ([b (in-list blocks)]) (if (half? b) (list b) (halves-in (kids-of b))))))
(define (kids-of b)
  (cond [(para? b) (para-kids b)] [(tbl? b) (tbl-kids b)] [(row? b) (row-kids b)] [(cell? b) (cell-kids b)]
        [(rev? b) (rev-kids b)] [(wrap? b) (wrap-kids b)] [(x? b) (x-kids b)] [else '()]))
;; The very one it was when nothing in it changes.
(define (mapped b f)
  (define kids (kids-of b))
  (define new (f kids))
  (cond [(and (= (length new) (length kids)) (andmap eq? new kids)) b]
        [(para? b) (struct-copy para b [kids new])] [(tbl? b) (struct-copy tbl b [kids new])] [(row? b) (struct-copy row b [kids new])] [(cell? b) (struct-copy cell b [kids new])]
        [(rev? b) (struct-copy rev b [kids new])] [(wrap? b) (struct-copy wrap b [kids new])] [else (struct-copy x b [kids new])]))
