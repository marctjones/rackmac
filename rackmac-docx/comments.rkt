#lang racket/base
;; Comments, read (docs/RICH-DOCUMENTS-DESIGN.md §3.1, Phase 1 read view): each comment of
;; word/comments.xml with its author, initials, date and text; its thread and resolved state from
;; word/commentsExtended.xml (w15:commentEx, keyed by the w14:paraId of the comment's last
;; paragraph: w15:paraIdParent names the comment replied to, w15:done="1" means resolved); and the
;; text of the body range it is anchored to (w:commentRangeStart ... w:commentRangeEnd with the
;; same w:id). Writing comments is gate C (§0) and not here yet. The newer parts Word also writes
;; (commentsIds.xml, commentsExtensible.xml) are untouched parts and saved as they were.
(require racket/list racket/string "xml.rkt" "package.rkt" "model.rkt")
(provide (struct-out comment) docx-comments comment-threads)

;; parent: the w:id of the comment this replies to, or #f. anchor: the commented text (all
;; markup: insertions and deletions both), "" when the comment has only a reference.
(struct comment (id author initials date text para-id parent done? anchor) #:transparent)

(define (rel-root d suffix)
  (define r (for/first ([r (in-list (part-rels (docx-pkg d) (docx-main d)))]
                        #:when (regexp-match? (pregexp (string-append "/" suffix "$")) (or (rel-type r) "")))
              r))
  (define xd (and r (package-xdoc (docx-pkg d) (resolve-target (docx-main d) (rel-target r)))))
  (and xd (xdoc-root xd)))

;; w:id -> anchored text, walking the body in order with the set of ranges open.
(define (anchors blocks)
  (define open (make-hash))     ; id -> output string port
  (define done (make-hash))
  (define (add! s) (for ([o (in-hash-values open)]) (write-string s o)))
  (define (walk-inlines kids)
    (for ([i (in-list kids)])
      (cond
        [(run? i) (add! (run-text i))]
        [(rev? i) (walk-inlines (rev-kids i))]
        [(wrap? i) (walk-inlines (wrap-kids i))]
        [(and (x? i) (eq? (x-name i) 'w:commentRangeStart)) (hash-set! open (x-attr i 'w:id) (open-output-string))]
        [(and (x? i) (eq? (x-name i) 'w:commentRangeEnd))
         (define id (x-attr i 'w:id))
         (define o (hash-ref open id #f))
         (when o (hash-set! done id (get-output-string o)) (hash-remove! open id))]
        [else (void)])))
  (let walk ([bs blocks])
    (for ([b (in-list bs)] [k (in-naturals)])
      (cond
        [(para? b) (walk-inlines (para-kids b)) (add! "\n")]
        [(tbl? b) (for* ([r (in-list (tbl-kids b))] #:when (row? r) [c (in-list (row-kids r))] #:when (cell? c))
                    (walk (cell-kids c)))]
        [(and (x? b) (eq? (x-name b) 'w:commentRangeStart)) (hash-set! open (x-attr b 'w:id) (open-output-string))]
        [(and (x? b) (eq? (x-name b) 'w:commentRangeEnd))
         (define id (x-attr b 'w:id))
         (define o (hash-ref open id #f))
         (when o (hash-set! done id (get-output-string o)) (hash-remove! open id))])))
  done)

(define (docx-comments d)
  (define root (rel-root d "comments"))
  (define ext (rel-root d "commentsExtended"))
  (define ex (for/hash ([e (in-list (if ext (x-elements ext) '()))] #:when (regexp-match? #rx":commentEx$" (symbol->string (x-name e))))
               (values (x-attr e 'w15:paraId) (cons (x-attr e 'w15:paraIdParent) (equal? (x-attr e 'w15:done) "1")))))
  (define anchored (anchors (docx-body d)))
  (define raw
    (for/list ([e (in-list (if root (x-kids-named root 'w:comment) '()))])
      (define blocks (x->blocks (x-kids e)))
      (define paras (all-paragraphs blocks))
      (define last-para-id (and (pair? paras) (let ([a (assq 'w14:paraId (para-attrs (last paras)))]) (and a (cdr a)))))
      (list (x-attr e 'w:id) (x-attr e 'w:author) (x-attr e 'w:initials) (x-attr e 'w:date)
            (string-trim (blocks-text blocks #:view 'accepted))
            last-para-id)))
  (define by-para (for/hash ([c (in-list raw)] #:when (list-ref c 5)) (values (list-ref c 5) (car c))))
  (for/list ([c (in-list raw)])
    (define info (and (list-ref c 5) (hash-ref ex (list-ref c 5) #f)))
    (comment (list-ref c 0) (list-ref c 1) (list-ref c 2) (list-ref c 3) (list-ref c 4) (list-ref c 5)
             (and info (car info) (hash-ref by-para (car info) #f))
             (and info (cdr info))
             (string-trim (hash-ref anchored (list-ref c 0) "") "\n" #:left? #f))))

;; -> (listof (cons top-comment replies)), in the order the top comments appear. A reply whose
;; parent is itself a reply joins the thread of that reply's top comment.
(define (comment-threads cs)
  (define by-id (for/hash ([c (in-list cs)]) (values (comment-id c) c)))
  (define (top c [depth 0])
    (define p (and (comment-parent c) (hash-ref by-id (comment-parent c) #f)))
    (if (and p (< depth 50)) (top p (add1 depth)) c))
  (for/list ([t (in-list cs)] #:when (eq? (top t) t))
    (cons t (for/list ([c (in-list cs)] #:when (and (not (eq? c t)) (eq? (top c) t))) c))))
