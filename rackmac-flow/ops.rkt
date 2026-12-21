#lang racket/base
;; Editing a flowing-text document (rackmac#730): every edit is an operation value built against the
;; document as it is now, and applying it returns the new document and the operation that undoes it,
;; as rackmac/table/ops.rkt does for tables.
;;
;;   (define op (flow-op:insert-text doc '(3 . 5) "word"))
;;   (define-values (doc2 inverse) (apply-flow-op doc op))
;;   (define-values (doc3 again) (apply-flow-op doc2 inverse))   ; doc3 is equal? to doc; `again` redoes
;;
;; Nine primitives do all the work, and each inverse is exact, so an undo stack is a list of inverses:
;;   replace-inlines   a block's content from start to end becomes other inlines (typing, deleting,
;;                     marks: bold, links, comment ranges, revision marks)
;;   replace-node      a node becomes another with the same id (a paragraph's role, a list's level)
;;   split, join       a text block in two at an offset, and back
;;   insert-node, remove-node, move-node   blocks, notes, table rows and cells
;;   set-layer         an annotation, a revision or a metadata entry is set or removed
;;   seq               several in order, one undo step
;;
;; Builders (`flow-op:...`) refuse what cannot be done, with a reason fit to show the person: they raise
;; `exn:fail:flow-refused`, and `try-flow-op` turns that into a `flow-refusal`. Arguments that are not
;; even well formed (a locator outside its block) are the caller's bug and raise the usual errors.
(require racket/list racket/match racket/contract/base "model.rkt" "tree.rkt")

(provide
 (struct-out flow-refusal) exn:fail:flow-refused? exn:fail:flow-refused
 (contract-out
  [flow-op? (-> any/c boolean?)]
  [flow-op-empty? (-> flow-op? boolean?)]
  [apply-flow-op (-> flow-doc? flow-op? (values flow-doc? flow-op?))]
  [apply-flow-ops (-> flow-doc? (listof flow-op?) (values flow-doc? (listof flow-op?)))]
  [try-flow-op (-> (-> flow-op?) (or/c flow-op? flow-refusal?))]
  [flow-map-locator (-> flow-doc? flow-op? locator? (or/c #f locator?))]
  [flow-op:insert-text (->* (flow-doc? locator? string?) (#:marks (or/c #f marks?)) flow-op?)]
  [flow-op:insert-inlines (-> flow-doc? locator? (listof inline?) flow-op?)]
  [flow-op:delete-range (-> flow-doc? locator? locator? flow-op?)]
  [flow-op:update-marks (-> flow-doc? locator? locator? (-> marks? marks?) flow-op?)]
  [flow-op:set-marks (-> flow-doc? locator? locator? symbol? any/c flow-op?)]
  [flow-op:add-comment-range (-> flow-doc? locator? locator? node-id? flow-op?)]
  [flow-op:set-block-style (-> flow-doc? node-id? symbol? flow-op?)]
  [flow-op:replace-block (-> flow-doc? flow-node? flow-op?)]
  [flow-op:split-block (-> flow-doc? locator? flow-op?)]
  [flow-op:join-blocks (-> flow-doc? node-id? flow-op?)]
  [flow-op:insert-block (-> flow-doc? parent? exact-nonnegative-integer? flow-node? flow-op?)]
  [flow-op:remove-block (-> flow-doc? node-id? flow-op?)]
  [flow-op:move-block (-> flow-doc? node-id? parent? exact-nonnegative-integer? flow-op?)]
  [flow-op:set-annotation (-> flow-doc? flow-annotation? flow-op?)]
  [flow-op:remove-annotation (-> flow-doc? node-id? flow-op?)]
  [flow-op:set-revision (-> flow-doc? flow-revision? flow-op?)]
  [flow-op:remove-revision (-> flow-doc? node-id? flow-op?)]
  [flow-op:set-meta (-> flow-doc? symbol? any/c flow-op?)]
  [flow-op:remove-meta (-> flow-doc? symbol? flow-op?)]
  [flow-op:sequence (-> (listof flow-op?) flow-op?)]))

;; ---- refusals ---------------------------------------------------------------------------------------

(struct exn:fail:flow-refused exn:fail:user ())
(struct flow-refusal (reason) #:transparent)

(define (refuse! fmt . args)
  (raise (exn:fail:flow-refused (apply format fmt args) (current-continuation-marks))))

(define (try-flow-op thunk)
  (with-handlers ([exn:fail:flow-refused? (lambda (e) (flow-refusal (exn-message e)))]) (thunk)))

;; ---- the primitives ---------------------------------------------------------------------------------

(struct replace-inlines-op (block start end inlines) #:transparent)
(struct replace-node-op (id node) #:transparent)
(struct split-op (id offset tail) #:transparent)       ; tail: the second block's shell (no content)
(struct join-op (id) #:transparent)                    ; with the next sibling
(struct insert-node-op (parent index node) #:transparent)
(struct remove-node-op (id) #:transparent)
(struct move-node-op (id parent index) #:transparent)
(struct set-layer-op (layer key value) #:transparent)  ; value: #f removes, else (box-immutable v)
(struct seq-op (ops) #:transparent)

(define (flow-op? v)
  (or (replace-inlines-op? v) (replace-node-op? v) (split-op? v) (join-op? v) (insert-node-op? v)
      (remove-node-op? v) (move-node-op? v) (set-layer-op? v) (seq-op? v)))

(define (flow-op-empty? o) (and (seq-op? o) (andmap flow-op-empty? (seq-op-ops o))))

;; ---- applying ---------------------------------------------------------------------------------------

(define (bad who fmt . args) (raise-arguments-error who (apply format fmt args)))

;; What a parent may hold: blocks in the body and containers, notes in 'notes, rows in a table, cells
;; in a row.
(define (fits? d parent n)
  (match parent
    [#f (block? n)]
    ['notes (note? n)]
    [id (match (flow-ref d id)
          [(? table?) (row? n)]
          [(? row?) (cell? n)]
          [(? container?) (block? n)]
          [_ #f])]))

(define (insert-at xs i x) (let-values ([(a b) (split-at xs i)]) (append a (list x) b)))
(define (remove-at xs i) (let-values ([(a b) (split-at xs i)]) (append a (cdr b))))

(define (check-fresh-ids! who d n [except '()])
  (define taken (for/hasheqv ([id (in-list (flow-ids d))] #:unless (memv id except)) (values id #t)))
  (define ids (node-ids n))
  (unless (= (length ids) (length (remove-duplicates ids)))
    (bad who "the node uses an id twice"))
  (for ([id (in-list ids)] #:when (hash-ref taken id #f))
    (bad who "id ~a is already in the document" id)))

(define (apply-flow-op d o)
  (match o
    [(replace-inlines-op id start end new)
     (define b (flow-text-block d id))
     (define c (text-block-content b))
     (unless (<= 0 start end (inlines-length c)) (bad 'apply-flow-op "range ~a-~a is outside block ~a" start end id))
     (define-values (before rest) (split-inlines c start))
     (define-values (old after) (split-inlines rest (- end start)))
     (values (flow-update d id (lambda (b) (text-block-with-content b (normalize-inlines (append before new after)))))
             (replace-inlines-op id start (+ start (inlines-length new)) old))]
    [(replace-node-op id new)
     (define old (or (flow-ref d id) (bad 'apply-flow-op "no node has id ~a" id)))
     (unless (= (node-id new) id) (bad 'apply-flow-op "the new node's id is not ~a" id))
     (check-fresh-ids! 'apply-flow-op d new (node-ids old))
     (define-values (parent _) (flow-locate d id))
     (unless (fits? d parent new) (bad 'apply-flow-op "that kind of node cannot go where ~a is" id))
     (values (flow-update d id (lambda (_) new)) (replace-node-op id old))]
    [(split-op id offset tail)
     (define b (flow-text-block d id))
     (define c (text-block-content b))
     (unless (<= offset (inlines-length c)) (bad 'apply-flow-op "offset ~a is outside block ~a" offset id))
     (unless (and (text-block? tail) (null? (text-block-content tail))) (bad 'apply-flow-op "the tail is not an empty text block"))
     (check-fresh-ids! 'apply-flow-op d tail)
     (define-values (parent index) (flow-locate d id))
     (define-values (before after) (split-inlines c offset))
     (define kids (flow-children d parent))
     (define kids* (insert-at (list-set kids index (text-block-with-content b before)) (add1 index)
                              (text-block-with-content tail after)))
     (values (flow-set-children d parent kids*) (join-op id))]
    [(join-op id)
     (define b (flow-text-block d id))
     (define-values (parent index) (flow-locate d id))
     (define kids (flow-children d parent))
     (unless (and (< (add1 index) (length kids)) (text-block? (list-ref kids (add1 index))))
       (bad 'apply-flow-op "block ~a has no text block after it" id))
     (define next (list-ref kids (add1 index)))
     (define c1 (text-block-content b))
     (define joined (text-block-with-content b (normalize-inlines (append c1 (text-block-content next)))))
     (values (flow-set-children d parent (remove-at (list-set kids index joined) (add1 index)))
             (split-op id (inlines-length c1) (text-block-with-content next '())))]
    [(insert-node-op parent index n)
     (define kids (flow-children d parent))
     (unless (<= index (length kids)) (bad 'apply-flow-op "index ~a is past the end" index))
     (unless (fits? d parent n) (bad 'apply-flow-op "that kind of node cannot go there"))
     (check-fresh-ids! 'apply-flow-op d n)
     (values (flow-set-children d parent (insert-at kids index n)) (remove-node-op (node-id n)))]
    [(remove-node-op id)
     (define-values (parent index) (flow-locate d id))
     (define kids (flow-children d parent))
     (values (flow-set-children d parent (remove-at kids index)) (insert-node-op parent index (list-ref kids index)))]
    [(move-node-op id parent index)
     (define-values (p0 i0) (flow-locate d id))
     (define n (list-ref (flow-children d p0) i0))
     (when (and (node-id? parent) (memv parent (node-ids n))) (bad 'apply-flow-op "a node cannot move inside itself"))
     (define d1 (flow-set-children d p0 (remove-at (flow-children d p0) i0)))
     (define kids (flow-children d1 parent))
     (unless (<= index (length kids)) (bad 'apply-flow-op "index ~a is past the end" index))
     (unless (fits? d1 parent n) (bad 'apply-flow-op "that kind of node cannot go there"))
     (values (flow-set-children d1 parent (insert-at kids index n)) (move-node-op id p0 i0))]
    [(set-layer-op layer key value)
     (define h (layer-ref d layer))
     (define old (if (hash-has-key? h key) (box-immutable (hash-ref h key)) #f))
     (values (layer-set d layer (if value (hash-set h key (unbox value)) (hash-remove h key)))
             (set-layer-op layer key old))]
    [(seq-op ops)
     (define-values (d* inverses) (apply-flow-ops d ops))
     (values d* (seq-op (reverse inverses)))]))

;; Applies the operations in order: (values doc inverses), the inverses in the same order.
(define (apply-flow-ops d ops)
  (for/fold ([d d] [invs '()] #:result (values d (reverse invs))) ([o (in-list ops)])
    (define-values (d* inv) (apply-flow-op d o))
    (values d* (cons inv invs))))

(define (layer-ref d layer)
  (case layer
    [(annotations) (flow-doc-annotations d)]
    [(revisions) (flow-doc-revisions d)]
    [(meta) (flow-doc-meta d)]))

(define (layer-set d layer h)
  (case layer
    [(annotations) (struct-copy flow-doc d [annotations h])]
    [(revisions) (struct-copy flow-doc d [revisions h])]
    [(meta) (struct-copy flow-doc d [meta h])]))

;; ---- carrying a locator across an edit -------------------------------------------------------------

;; Where loc, a locator in d, is after o is applied to d; #f when its block went away. A caret at the
;; place text was inserted ends after the text; inside a deleted range, at the range's start; at or
;; after a split's offset, in the new block.
(define (flow-map-locator d o loc)
  (match-define (cons id off) loc)
  (match o
    [(replace-inlines-op (== id) start end new)
     (cond [(< off start) loc]
           [(>= off end) (cons id (+ (- off (- end start)) (inlines-length new)))]
           [else (cons id start)])]
    [(split-op (== id) offset tail)
     (if (>= off offset) (cons (node-id tail) (- off offset)) loc)]
    [(join-op jid)
     (define-values (parent index) (flow-locate d jid))
     (define next (list-ref (flow-children d parent) (add1 index)))
     (if (= (node-id next) id)
         (cons jid (+ off (inlines-length (text-block-content (flow-text-block d jid)))))
         loc)]
    [(remove-node-op rid) (if (memv id (node-ids (flow-ref d rid))) #f loc)]
    [(replace-node-op rid new)
     (cond [(not (memv id (node-ids (flow-ref d rid)))) loc]
           [else (define-values (d* _) (apply-flow-op d o))
                 (and (flow-locator-ok? d* loc) loc)])]
    [(seq-op ops)
     (let loop ([d d] [ops ops] [loc loc])
       (cond [(or (not loc) (null? ops)) loc]
             [else (define-values (d* _) (apply-flow-op d (car ops)))
                   (loop d* (cdr ops) (flow-map-locator d (car ops) loc))]))]
    [_ loc]))

;; ---- builders ---------------------------------------------------------------------------------------

(define (check-locator! who d loc)
  (unless (flow-locator-ok? d loc)
    (raise-arguments-error who "the locator is not a position in a text block of the document" "locator" loc)))

(define (flow-op:insert-inlines d loc inlines)
  (check-locator! 'flow-op:insert-inlines d loc)
  (replace-inlines-op (car loc) (cdr loc) (cdr loc) (normalize-inlines inlines)))

;; Text typed at loc takes the marks of the character before it, as a word processor's typing does,
;; unless #:marks says otherwise. Comment marks are not taken: typing after a comment's range does not
;; widen it.
(define (flow-op:insert-text d loc str #:marks [marks #f])
  (check-locator! 'flow-op:insert-text d loc)
  (define m (or marks (hash-remove (marks-at (text-block-content (flow-text-block d (car loc))) (cdr loc)) 'comment)))
  (flow-op:insert-inlines d loc (list (run str m))))

;; The text blocks from a's block to b's, in reading order. a must not be after b.
(define (blocks-between who d a b)
  (check-locator! who d a)
  (check-locator! who d b)
  (when (locator<? d b a) (raise-arguments-error who "the range ends before it starts" "from" a "to" b))
  (define bs (flow-text-blocks d))
  (define from (index-where bs (lambda (x) (= (node-id x) (car a)))))
  (define to (index-where bs (lambda (x) (= (node-id x) (car b)))))
  (take (drop bs from) (add1 (- to from))))

;; Deletes from a to b. Across blocks, both ends must be in the same container (the body, one quote,
;; one cell, one note): whatever lies between them goes, and the two ends' blocks join.
(define (flow-op:delete-range d a b)
  (blocks-between 'flow-op:delete-range d a b)
  (cond
    [(= (car a) (car b)) (replace-inlines-op (car a) (cdr a) (cdr b) '())]
    [else
     (define-values (pa ia) (flow-locate d (car a)))
     (define-values (pb ib) (flow-locate d (car b)))
     (unless (equal? pa pb)
       (refuse! "A deletion that starts and ends in different containers (a table cell, a quote, a note) is not supported yet."))
     (define middle (take (drop (flow-children d pa) (add1 ia)) (- ib ia 1)))
     (seq-op (append (list (replace-inlines-op (car b) 0 (cdr b) '())
                           (replace-inlines-op (car a) (cdr a) (inlines-length (text-block-content (flow-text-block d (car a)))) '()))
                     (for/list ([m (in-list middle)]) (remove-node-op (node-id m)))
                     (list (join-op (car a)))))]))

;; Applies f to the marks of everything from a to b, across any blocks.
(define (flow-op:update-marks d a b f)
  (define bs (blocks-between 'flow-op:update-marks d a b))
  (seq-op
   (for*/list ([blk (in-list bs)]
               [c (in-value (text-block-content blk))]
               [start (in-value (if (= (node-id blk) (car a)) (cdr a) 0))]
               [end (in-value (if (= (node-id blk) (car b)) (cdr b) (inlines-length c)))]
               #:when (< start end))
     (replace-inlines-op (node-id blk) start end
                         (for/list ([i (in-list (slice-inlines c start end))]) (inline-with-marks i (f (inline-marks i))))))))

;; value #f removes the mark.
(define (flow-op:set-marks d a b key value)
  (flow-op:update-marks d a b (lambda (m) (if value (hash-set m key value) (hash-remove m key)))))

;; Puts annotation id's range over a..b: the id joins each run's 'comment list.
(define (flow-op:add-comment-range d a b id)
  (flow-op:update-marks d a b (lambda (m) (hash-set m 'comment (sort (remove-duplicates (cons id (hash-ref m 'comment '()))) <)))))

(define (flow-op:set-block-style d id role)
  (unless (memq role flow-roles) (raise-arguments-error 'flow-op:set-block-style "not one of flow-roles" "role" role))
  (match (flow-ref d id)
    [(? para? p) (replace-node-op id (struct-copy para p [role role]))]
    [(? item? i) (replace-node-op id (struct-copy item i [role role]))]
    [_ (refuse! "Only a paragraph or a list item has a style.")]))

(define (flow-op:replace-block d n)
  (unless (flow-ref d (node-id n)) (raise-arguments-error 'flow-op:replace-block "no node has this id" "id" (node-id n)))
  (replace-node-op (node-id n) n))

;; Return: the block's second half becomes a new block of the same kind and style after it. A task
;; item's copy starts open.
(define (flow-op:split-block d loc)
  (check-locator! 'flow-op:split-block d loc)
  (define b (flow-text-block d (car loc)))
  (define shell (text-block-shell b (flow-fresh-id d)))
  (split-op (car loc) (cdr loc) (if (and (item? shell) (item-task shell)) (struct-copy item shell [task 'open]) shell)))

(define (flow-op:join-blocks d id)
  (unless (flow-ref d id) (raise-arguments-error 'flow-op:join-blocks "no node has this id" "id" id))
  (unless (text-block? (flow-ref d id)) (refuse! "Only a paragraph, list item or code block can be joined with the next."))
  (define-values (parent index) (flow-locate d id))
  (define kids (flow-children d parent))
  (unless (and (< (add1 index) (length kids)) (text-block? (list-ref kids (add1 index))))
    (refuse! "There is no paragraph after this one to join it with."))
  (join-op id))

(define (flow-op:insert-block d parent index n)
  (define kids (flow-children d parent))
  (unless (<= index (length kids)) (raise-arguments-error 'flow-op:insert-block "index past the end" "index" index))
  (unless (fits? d parent n) (refuse! "That kind of block cannot go there."))
  (define taken (flow-ids d))
  (when (for/or ([id (in-list (node-ids n))]) (memv id taken))
    (raise-arguments-error 'flow-op:insert-block "the block reuses an id of the document; take new ones from flow-fresh-id"))
  (insert-node-op parent index n))

(define (flow-op:remove-block d id)
  (flow-locate d id)
  (remove-node-op id))

(define (flow-op:move-block d id parent index)
  (define-values (p0 i0) (flow-locate d id))
  (define n (list-ref (flow-children d p0) i0))
  (when (and (node-id? parent) (memv parent (node-ids n))) (refuse! "A block cannot move inside itself."))
  (define d1 (flow-set-children d p0 (remove-at (flow-children d p0) i0)))
  (unless (<= index (length (flow-children d1 parent)))
    (raise-arguments-error 'flow-op:move-block "index past the end" "index" index))
  (unless (fits? d1 parent n) (refuse! "That kind of block cannot go there."))
  (move-node-op id parent index))

(define (flow-op:set-annotation d a) (set-layer-op 'annotations (flow-annotation-id a) (box-immutable a)))
(define (flow-op:remove-annotation d id) (set-layer-op 'annotations id #f))
(define (flow-op:set-revision d r) (set-layer-op 'revisions (flow-revision-id r) (box-immutable r)))
(define (flow-op:remove-revision d id) (set-layer-op 'revisions id #f))
(define (flow-op:set-meta d key v) (set-layer-op 'meta key (box-immutable v)))
(define (flow-op:remove-meta d key) (set-layer-op 'meta key #f))
(define (flow-op:sequence ops) (seq-op ops))

(module+ test
  (require rackunit)
  (define (p id text [role 'body]) (para id (hasheq) role (if (string=? text "") '() (list (run text no-marks)))))
  (define d (make-flow-doc (list (p 1 "Hello world") (p 2 "middle") (p 3 "end"))))
  (define (roundtrip o)
    (define-values (d2 inv) (apply-flow-op d o))
    (define-values (d3 again) (apply-flow-op d2 inv))
    (check-equal? d3 d "the inverse gives the document back")
    (check-equal? (call-with-values (lambda () (apply-flow-op d3 again)) (lambda (x _) x)) d2 "the inverse's inverse redoes it")
    d2)
  (check-equal? (flow-text (roundtrip (flow-op:insert-text d '(1 . 5) ","))) "Hello, world\nmiddle\nend")
  (check-equal? (flow-text (roundtrip (flow-op:delete-range d '(1 . 5) '(3 . 1)))) "Hellond")
  (check-equal? (flow-text (roundtrip (flow-op:split-block d '(1 . 5)))) "Hello\n world\nmiddle\nend")
  (check-equal? (flow-text (roundtrip (flow-op:join-blocks d 1))) "Hello worldmiddle\nend")
  (check-equal? (flow-outline (roundtrip (flow-op:set-block-style d 2 'heading-2))) '((2 2 "middle")))
  (define bolded (roundtrip (flow-op:set-marks d '(1 . 6) '(2 . 3) 'bold #t)))
  (check-equal? (para-content (flow-ref bolded 1)) (list (run "Hello " no-marks) (run "world" (hasheq 'bold #t))))
  (check-equal? (flow-text (roundtrip (flow-op:move-block d 3 #f 0))) "end\nHello world\nmiddle")
  (void (roundtrip (flow-op:set-meta d 'title "T")))
  (define commented (roundtrip (flow-op:add-comment-range d '(1 . 0) '(1 . 5) 9)))
  (check-equal? (flow-annotation-span commented 9) '((1 . 0) . (1 . 5)))
  (check-equal? (flow-text (call-with-values (lambda () (apply-flow-op commented (flow-op:insert-text commented '(1 . 5) "!"))) (lambda (x _) x)))
                "Hello! world\nmiddle\nend")
  (check-pred flow-refusal? (try-flow-op (lambda () (flow-op:join-blocks d 3))))
  (check-equal? (flow-map-locator d (flow-op:insert-text d '(1 . 2) "xx") '(1 . 4)) '(1 . 6))
  (check-equal? (flow-map-locator d (flow-op:split-block d '(1 . 5)) '(1 . 7)) '(4 . 2))
  (check-equal? (flow-map-locator d (flow-op:join-blocks d 1) '(2 . 3)) '(1 . 14))
  (check-false (flow-map-locator d (flow-op:remove-block d 2) '(2 . 0))))
