#lang racket/base
;; rackcheck generators for flowing-text documents and for operations that fit a given document. Ids
;; are numbered as the tree is built, so every generated document is good (flow-doc-problems is
;; empty); the operations are built with the package's own builders, so a refusal is a valid outcome
;; and the generator tries another kind.
(require racket/list rackcheck "../main.rkt")
(provide gen:flow-doc gen:flow-op gen:op-chain gen:marks gen:inlines)

(define gen:word (gen:map (gen:list (gen:one-of '(#\a #\b #\c #\space #\é #\🙂)) #:max-length 6) list->string))

(define gen:marks
  (gen:frequency
   `((4 . ,(gen:const no-marks))
     (2 . ,(gen:const (hasheq 'bold #t)))
     (1 . ,(gen:const (hasheq 'italic #t 'link "https://example.org")))
     (1 . ,(gen:const (hasheq 'comment '(900)))))))

(define gen:inline
  (gen:frequency
   `((6 . ,(gen:let ([t gen:word] [m gen:marks]) (run t m)))
     (1 . ,(gen:let ([m gen:marks]) (atom 'field "PAGE" "3" m)))
     (1 . ,(gen:const (atom 'break #f "" no-marks))))))

(define gen:inlines (gen:map (gen:list gen:inline #:max-length 5) normalize-inlines))

;; A shape: a tree of block kinds, ids not yet given.
(define (gen:shape depth)
  (gen:frequency
   `((6 . ,(gen:let ([c gen:inlines] [r (gen:one-of '(body heading-1 heading-2 caption))]) (list 'para r c)))
     (2 . ,(gen:let ([c gen:inlines] [k (gen:one-of '(bullet ordered))] [l (gen:integer-in 0 2)]
                     [t (gen:one-of '(#f open done))])
             (list 'item k l t c)))
     (1 . ,(gen:let ([c gen:inlines]) (list 'code c)))
     (1 . ,(gen:const '(image)))
     (1 . ,(gen:const '(page-break)))
     (1 . ,(gen:const '(island)))
     ,@(if (zero? depth) '()
           `((1 . ,(gen:map (gen:list (gen:shape (sub1 depth)) #:max-length 3) (lambda (cs) (list 'quote cs))))
             (1 . ,(gen:map (gen:list (gen:list (gen:list (gen:shape (sub1 depth)) #:max-length 2) #:max-length 2)
                                      #:max-length 2)
                            (lambda (rows) (list 'table rows)))))))))

;; Gives ids in order from a counter.
(define (build shape next!)
  (define id (next!))
  (case (car shape)
    [(para) (para id (hasheq) (cadr shape) (caddr shape))]
    [(item) (apply (lambda (k l t c) (item id (hasheq) 'body k l t c)) (cdr shape))]
    [(code) (code id (hasheq) "racket" (cadr shape))]
    [(image) (image id (hasheq) 'ref "a picture" "")]
    [(page-break) (page-break id (hasheq) 'page)]
    [(island) (island id (hasheq 'kind 'sdt) 'content-control "A content control." '(w:sdt))]
    [(quote) (blockquote id (hasheq) (for/list ([s (in-list (cadr shape))]) (build s next!)))]
    [(table) (table id (hasheq)
                    (for/list ([r (in-list (cadr shape))])
                      (row (next!) (hasheq)
                           (for/list ([c (in-list r)])
                             (cell (next!) (hasheq) 1 1 (for/list ([s (in-list c)]) (build s next!)))))))]))

(define gen:flow-doc
  (gen:let ([body (gen:list (gen:shape 2) #:max-length 6)]
            [notes (gen:list (gen:list (gen:shape 0) #:max-length 2) #:max-length 2)]
            [title (gen:one-of '(#f "A title"))])
    (define n 0)
    (define (next!) (begin0 n (set! n (add1 n))))
    (define blocks (for/list ([s (in-list body)]) (build s next!)))
    (define ns (for/list ([bs (in-list notes)]) (note (next!) (hasheq) (for/list ([s (in-list bs)]) (build s next!)))))
    (make-flow-doc blocks #:notes ns
                   #:annotations (hash 900 (flow-annotation 900 'comment "Ann" #f "Check this." #f 'open '() #f #f))
                   #:meta (if title (hasheq 'title title) (hasheq)))))

;; ---- operations -------------------------------------------------------------------------------------

(define (locators d)
  (for*/list ([b (in-list (flow-text-blocks d))]
              [o (in-range (add1 (inlines-length (text-block-content b))))])
    (cons (node-id b) o)))

(define (pick-pair d ls a b)
  (define x (list-ref ls (min a (sub1 (length ls)))))
  (define y (list-ref ls (min b (sub1 (length ls)))))
  (if (locator<? d y x) (values y x) (values x y)))

(define (parents d)
  (append (list #f 'notes)
          (for/list ([id (in-list (flow-ids d))]
                     #:when (let ([n (flow-ref d id)]) (or (container? n) (table? n) (row? n))))
            id)))

;; One operation that fits d, or #f when the kind chosen does not apply (no text blocks, a refusal).
(define (gen:flow-op d)
  (gen:let ([kind (gen:one-of '(insert delete marks comment style split join insert-block remove move
                                       annotation meta sequence))]
            [a gen:natural] [b gen:natural] [c gen:natural]
            [text gen:word] [m gen:marks] [inl gen:inlines]
            [role (gen:one-of '(body heading-1 heading-3 caption))])
    (define ls (locators d))
    (define ids (flow-ids d))
    (define (nth xs k) (list-ref xs (modulo k (length xs))))
    (define (op)
      (case kind
        [(insert) (and (pair? ls) (flow-op:insert-text d (nth ls a) text #:marks (and (odd? c) m)))]
        [(delete) (and (pair? ls) (let-values ([(x y) (pick-pair d ls (modulo a (length ls)) (modulo b (length ls)))])
                                    (flow-op:delete-range d x y)))]
        [(marks) (and (pair? ls) (let-values ([(x y) (pick-pair d ls (modulo a (length ls)) (modulo b (length ls)))])
                                   (flow-op:set-marks d x y 'bold (and (odd? c) #t))))]
        [(comment) (and (pair? ls) (let-values ([(x y) (pick-pair d ls (modulo a (length ls)) (modulo b (length ls)))])
                                     (flow-op:add-comment-range d x y 900)))]
        [(style) (and (pair? ids) (flow-op:set-block-style d (nth ids a) role))]
        [(split) (and (pair? ls) (flow-op:split-block d (nth ls a)))]
        [(join) (and (pair? ids) (flow-op:join-blocks d (nth ids a)))]
        [(insert-block)
         (define parent (nth (parents d) a))
         (define id (flow-fresh-id d))
         (define n (cond [(eq? parent 'notes) (note id (hasheq) (list (para (add1 id) (hasheq) 'footnote inl)))]
                         [(and parent (table? (flow-ref d parent))) (row id (hasheq) '())]
                         [(and parent (row? (flow-ref d parent))) (cell id (hasheq) 1 1 '())]
                         [else (para id (hasheq) role inl)]))
         (flow-op:insert-block d parent (modulo b (add1 (length (flow-children d parent)))) n)]
        [(remove) (and (pair? ids) (flow-op:remove-block d (nth ids a)))]
        [(move)
         (and (pair? ids)
              (let* ([id (nth ids a)] [parent (nth (parents d) b)])
                (define-values (p0 _) (flow-locate d id))
                (define room (- (length (flow-children d parent)) (if (equal? p0 parent) 1 0)))
                (and (>= room 0) (flow-op:move-block d id parent (modulo c (add1 room))))))]
        [(annotation) (if (odd? a)
                          (flow-op:set-annotation d (flow-annotation 900 'comment "Bo" 1.0 text #f 'resolved '() #f #f))
                          (flow-op:remove-annotation d 900))]
        [(meta) (if (odd? a) (flow-op:set-meta d 'author text) (flow-op:remove-meta d 'title))]
        [(sequence) (and (pair? ls)
                         (flow-op:sequence (list (flow-op:insert-text d (nth ls a) text) (flow-op:set-meta d 'edited #t))))]))
    (with-handlers ([exn:fail:flow-refused? (lambda (_) #f)]) (op))))

;; A chain of up to n operations, each built against the document the ones before it made:
;; (list doc (list op ...) (list doc-after-each ...)).
(define (gen:op-chain n)
  (gen:bind gen:flow-doc
            (lambda (d0)
              (let loop ([d d0] [k n] [ops '()] [docs '()])
                (if (zero? k)
                    (gen:const (list d0 (reverse ops) (reverse docs)))
                    (gen:bind (gen:flow-op d)
                              (lambda (o)
                                (if o
                                    (let-values ([(d* _) (apply-flow-op d o)])
                                      (loop d* (sub1 k) (cons o ops) (cons d* docs)))
                                    (loop d (sub1 k) ops docs)))))))))
