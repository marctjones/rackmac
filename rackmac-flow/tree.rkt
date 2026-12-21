#lang racket/base
;; Finding and replacing nodes in a flowing-text document, locators, and the read-only views every
;; flowing-text feature shares: the plain text (find, word count), the outline, the text blocks in
;; reading order, and where an annotation's range is.
;;
;; A place in the tree is a parent and an index. The parent is #f for the body, 'notes for the notes,
;; or the id of the node whose children hold it (a blockquote, note, table, row or cell).
;;
;; A locator is (block-id . offset): a position inside a text block, from 0 to the block's length, the
;; (block-id . offset) form of rackmac/document.rkt's anchors. Atoms count one position each.
;;
;; Lookups walk the tree: O(nodes). That is fine for the documents and the operations here (one edit
;; per keystroke on documents of thousands of blocks); an index is the fix if a profile says otherwise.
(require racket/list racket/match racket/contract/base "model.rkt")

(provide
 parent?
 (contract-out
  [locator? (-> any/c boolean?)]
  [flow-ref (-> flow-doc? node-id? (or/c #f flow-node?))]
  [flow-text-block (-> flow-doc? node-id? text-block?)]
  [flow-locate (-> flow-doc? node-id? (values parent? exact-nonnegative-integer?))]
  [flow-children (-> flow-doc? parent? list?)]
  [flow-set-children (-> flow-doc? parent? list? flow-doc?)]
  [flow-update (-> flow-doc? node-id? (-> flow-node? flow-node?) flow-doc?)]
  [flow-ids (-> flow-doc? (listof node-id?))]
  [flow-fresh-id (-> flow-doc? node-id?)]
  [node-ids (-> flow-node? (listof node-id?))]
  [flow-inside? (-> flow-doc? node-id? parent? boolean?)]
  [flow-text-blocks (-> flow-doc? (listof text-block?))]
  [flow-locator-ok? (-> flow-doc? any/c boolean?)]
  [locator<? (-> flow-doc? locator? locator? boolean?)]
  [flow-block-text (-> text-block? string?)]
  [flow-text (-> flow-doc? string?)]
  [flow-outline (-> flow-doc? (listof (list/c node-id? (integer-in 1 6) string?)))]
  [flow-annotation-span (-> flow-doc? node-id? (or/c #f (cons/c locator? locator?)))]))

(define (parent? v) (or (not v) (eq? v 'notes) (node-id? v)))

(define (locator? v) (and (pair? v) (node-id? (car v)) (exact-nonnegative-integer? (cdr v))))

;; Every node in reading order, depth first: the body, then the notes.
(define (in-nodes d)
  (define acc '())
  (define (walk n) (set! acc (cons n acc)) (for-each walk (or (node-children n) '())))
  (for-each walk (flow-doc-blocks d))
  (for-each walk (flow-doc-notes d))
  (reverse acc))

(define (flow-ref d id) (for/first ([n (in-list (in-nodes d))] #:when (= (node-id n) id)) n))

(define (flow-text-block d id)
  (define n (flow-ref d id))
  (unless (text-block? n) (raise-arguments-error 'flow-text-block "no text block has this id" "id" id))
  n)

(define (node-ids n) (cons (node-id n) (append-map node-ids (or (node-children n) '()))))
(define (flow-ids d) (map node-id (in-nodes d)))
(define (flow-fresh-id d) (add1 (for/fold ([m -1]) ([id (in-list (flow-ids d))]) (max m id))))

(define (flow-children d parent)
  (match parent
    [#f (flow-doc-blocks d)]
    ['notes (flow-doc-notes d)]
    [id (define n (flow-ref d id))
        (or (and n (node-children n))
            (raise-arguments-error 'flow-children "no node with children has this id" "id" id))]))

(define (flow-locate d id)
  (define (search parent kids)
    (or (for/first ([k (in-list kids)] [i (in-naturals)] #:when (= (node-id k) id)) (cons parent i))
        (for/or ([k (in-list kids)]) (and (node-children k) (search (node-id k) (node-children k))))))
  (define hit (or (search #f (flow-doc-blocks d)) (search 'notes (flow-doc-notes d))))
  (unless hit (raise-arguments-error 'flow-locate "no node has this id" "id" id))
  (values (car hit) (cdr hit)))

;; Replaces the node with this id by (f node), rebuilding only the path to it.
(define (flow-update d id f)
  (define found? #f)
  (define (in-list* kids)
    (for/list ([k (in-list kids)])
      (cond [found? k]
            [(= (node-id k) id) (set! found? #t) (f k)]
            [(node-children k) => (lambda (cs)
                                    (define cs* (in-list* cs))
                                    (if found? (node-with-children k cs*) k))]
            [else k])))
  (define blocks (in-list* (flow-doc-blocks d)))
  (define notes (if found? (flow-doc-notes d) (in-list* (flow-doc-notes d))))
  (unless found? (raise-arguments-error 'flow-update "no node has this id" "id" id))
  (struct-copy flow-doc d [blocks blocks] [notes notes]))

(define (flow-set-children d parent kids)
  (match parent
    [#f (struct-copy flow-doc d [blocks kids])]
    ['notes (struct-copy flow-doc d [notes kids])]
    [id (flow-update d id (lambda (n) (node-with-children n kids)))]))

;; Is the node with id `inner` the parent `outer` or inside it? (#f and 'notes contain their trees.)
(define (flow-inside? d inner outer)
  (match outer
    [#f (for/or ([b (in-list (flow-doc-blocks d))]) (and (memv inner (node-ids b)) #t))]
    ['notes (for/or ([n (in-list (flow-doc-notes d))]) (and (memv inner (node-ids n)) #t))]
    [id (define n (flow-ref d id)) (and n (memv inner (node-ids n)) #t)]))

(define (flow-text-blocks d) (filter text-block? (in-nodes d)))

(define (flow-locator-ok? d loc)
  (and (locator? loc)
       (let ([b (flow-ref d (car loc))])
         (and (text-block? b) (<= (cdr loc) (inlines-length (text-block-content b)))))))

;; Reading order: the text blocks' order, then the offset.
(define (locator<? d a b)
  (define order (for/hasheqv ([t (in-list (flow-text-blocks d))] [i (in-naturals)]) (values (node-id t) i)))
  (define ia (hash-ref order (car a)))
  (define ib (hash-ref order (car b)))
  (or (< ia ib) (and (= ia ib) (< (cdr a) (cdr b)))))

;; A block's text as find and word count read it: an atom shows its text (a field's result).
(define (flow-block-text b)
  (apply string-append (for/list ([i (in-list (text-block-content b))])
                         (if (run? i) (run-text i) (atom-text i)))))

;; The document's text, one line per text block, body then notes.
(define (flow-text d)
  (let loop ([bs (flow-text-blocks d)] [acc '()])
    (if (null? bs)
        (apply string-append (reverse acc))
        (loop (cdr bs) (cons (if (null? (cdr bs)) (flow-block-text (car bs))
                                 (string-append (flow-block-text (car bs)) "\n"))
                             acc)))))

;; The body's headings in order: (id level text).
(define (flow-outline d)
  (for*/list ([b (in-list (flow-text-blocks (struct-copy flow-doc d [notes '()])))]
              #:when (para? b)
              [lvl (in-value (heading-level (para-role b)))]
              #:when lvl)
    (list (para-id b) lvl (flow-block-text b))))

;; Where an annotation's range is: from the first position whose 'comment mark holds the id to the end
;; of the last, in reading order; #f when no text carries it (a comment whose text was all deleted).
(define (flow-annotation-span d ann-id)
  (define hits
    (for*/list ([b (in-list (flow-text-blocks d))]
                [span (in-list (let loop ([is (text-block-content b)] [pos 0] [acc '()])
                                 (if (null? is) (reverse acc)
                                     (let* ([i (car is)] [end (+ pos (inline-length i))])
                                       (loop (cdr is) end
                                             (if (memv ann-id (hash-ref (inline-marks i) 'comment '()))
                                                 (cons (cons (cons (node-id b) pos) (cons (node-id b) end)) acc)
                                                 acc))))))])
      span))
  (and (pair? hits) (cons (car (first hits)) (cdr (last hits)))))

(module+ test
  (require rackunit)
  (define (p id text [role 'body]) (para id (hasheq) role (if (string=? text "") '() (list (run text no-marks)))))
  (define d (make-flow-doc (list (p 1 "Title" 'heading-1)
                                 (blockquote 2 (hasheq) (list (p 3 "quoted")))
                                 (table 4 (hasheq) (list (row 5 (hasheq) (list (cell 6 (hasheq) 1 1 (list (p 7 "cell")))))))
                                 (p 8 "end"))
                           #:notes (list (note 9 (hasheq) (list (p 10 "a note"))))))
  (check-equal? (flow-text d) "Title\nquoted\ncell\nend\na note")
  (check-equal? (flow-outline d) '((1 1 "Title")))
  (check-equal? (flow-fresh-id d) 11)
  (define-values (parent index) (flow-locate d 7))
  (check-equal? (list parent index) '(6 0))
  (check-equal? (call-with-values (lambda () (flow-locate d 10)) list) '(9 0))
  (check-true (locator<? d '(3 . 0) '(8 . 1)))
  (check-true (flow-inside? d 7 4))
  (check-false (flow-inside? d 8 4))
  (check-equal? (flow-text (flow-update d 7 (lambda (b) (text-block-with-content b (list (run "x" no-marks))))))
                "Title\nquoted\nx\nend\na note")
  (define c (hasheq 'comment '(42)))
  (define d2 (make-flow-doc (list (para 1 (hasheq) 'body (list (run "ab" no-marks) (run "cd" c)))
                                  (para 2 (hasheq) 'body (list (run "ef" c) (run "g" no-marks))))))
  (check-equal? (flow-annotation-span d2 42) '((1 . 2) . (2 . 2)))
  (check-false (flow-annotation-span d2 7)))
