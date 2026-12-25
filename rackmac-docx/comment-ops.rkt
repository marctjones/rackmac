#lang racket/base
;; Comment editing beyond `add-comment` (docs/RICH-DOCUMENTS-DESIGN.md, rd-comments-edit, #499): reply,
;; resolve and reopen, edit the text, delete. Each is an operation of ops.rkt's kind (`state args ->
;; (values state changes)`, one undo step, refused with `exn:fail:docx-op`), written to the parts Word
;; reads: word/comments.xml, word/commentsExtended.xml (w15:commentEx: w15:paraId names a comment's
;; LAST paragraph, w15:paraIdParent the comment replied to, w15:done="1" a resolved thread) and the
;; body's markers.
;;
;; - A reply is its own w:comment whose range markers and reference sit beside its thread's top
;;   comment's (start and end right after the top's, the reference run right after the top's), as
;;   Word writes a reply. Its w15:paraIdParent names the top comment, even when the reply was asked
;;   of another reply (Word keeps a thread flat). commentsExtended.xml (its relationship and content
;;   type) is created when absent, and a comment without a w14:paraId gets one: both are needed to
;;   say who a reply answers.
;; - Resolve and reopen set w15:done on every comment of the thread (Word marks the replies too).
;; - Delete of a top comment deletes its replies too; of a reply, only it. The comment, its range
;;   markers and reference (wherever they sit: paragraphs, cells, hyperlinks, revisions), and its
;;   entries in commentsExtended.xml, commentsIds.xml and commentsExtensible.xml (the last through
;;   the durableId commentsIds.xml gives) are removed.
;; - Edit replaces the words of a comment; the author, date and anchor stay, the last paragraph keeps
;;   its w14:paraId so the thread and resolved state stay attached.
;; Comments are not tracked in track mode (Word comments with Track Changes on): track.rkt installs the
;; plain versions.
(require racket/list racket/string "xml.rkt" "package.rkt" "model.rkt" "comments.rkt"
         (submod "ops.rkt" internals)
         (only-in "ops.rkt" edit-state-docx no-changes))
(provide reply-to-comment set-comment-done edit-comment delete-comment
         plain-reply-to-comment plain-set-comment-done plain-edit-comment plain-delete-comment)

(define w15-ns "http://schemas.microsoft.com/office/word/2012/wordml")
(define ext-type "http://schemas.microsoft.com/office/2011/relationships/commentsExtended")
(define ext-content-type "application/vnd.openxmlformats-officedocument.wordprocessingml.commentsExtended+xml")

;; ---- parts -------------------------------------------------------------------------------------

(define (part-dir main) (let ([m (regexp-match #rx"^(.*/)[^/]*$" main)]) (if m (cadr m) "")))

;; The name of the part the main document relates to by a relationship type ending in /suffix, or #f.
(define (related-part pk main suffix)
  (define r (for/first ([r (in-list (part-rels pk main))]
                        #:when (regexp-match? (pregexp (string-append "/" suffix "$")) (or (rel-type r) "")))
              r))
  (and r (resolve-target main (rel-target r))))

(define (update-root pk name f)
  (define xd (package-xdoc pk name))
  (if xd (package-set pk name (struct-copy xdoc xd [root (f (xdoc-root xd))])) pk))

(define (set-kids root kids) (struct-copy x root [kids kids]))

;; commentsExtended.xml, with its relationship and content type, when the package has none.
(define (ensure-extended pk main)
  (cond
    [(related-part pk main "commentsExtended") (values pk (related-part pk main "commentsExtended"))]
    [else
     (define name (string-append (part-dir main) "commentsExtended.xml"))
     (define pk1 (package-set pk name
                              (new-xdoc (x 'w15:commentsEx (list (cons 'xmlns:w15 w15-ns)) '()))))
     (define pk2
       (let ([ct (package-xdoc pk1 "[Content_Types].xml")])
         (if (not ct)
             pk1
             (package-set pk1 "[Content_Types].xml"
                          (struct-copy xdoc ct [root (struct-copy x (xdoc-root ct)
                                                       [kids (append (x-kids (xdoc-root ct))
                                                                     (list (x 'Override (list (cons 'PartName (string-append "/" name))
                                                                                              (cons 'ContentType ext-content-type)) '())))])])))))
     (define rels-part (rels-name main))
     (define rx (package-xdoc pk2 rels-part))
     (define next-n (add1 (for/fold ([m 0]) ([r (in-list (part-rels pk2 main))])
                            (define n (let ([mt (regexp-match #px"^rId([0-9]+)$" (or (rel-id r) ""))]) (and mt (string->number (cadr mt)))))
                            (if n (max m n) m))))
     (define new-rel (x 'Relationship (list (cons 'Id (format "rId~a" next-n)) (cons 'Type ext-type)
                                            (cons 'Target (substring name (string-length (part-dir main))))) '()))
     (values (package-set pk2 rels-part
                          (if rx
                              (struct-copy xdoc rx [root (set-kids (xdoc-root rx) (append (x-kids (xdoc-root rx)) (list new-rel)))])
                              (new-xdoc (x 'Relationships (list (cons 'xmlns "http://schemas.openxmlformats.org/package/2006/relationships")) (list new-rel)))))
             name)]))

(define (comment-ex? k) (and (x? k) (regexp-match? #rx":commentEx$" (symbol->string (x-name k)))))

;; kids of commentsExtended's root with the entry for paraId pid set: its done flag, and its parent when
;; given (an existing entry keeps the parent it has).
(define (upsert-entry kids pid parent done)
  (define done-s (if done "1" "0"))
  (cond
    [(for/or ([k (in-list kids)]) (and (comment-ex? k) (equal? (x-attr k 'w15:paraId) pid)))
     (for/list ([k (in-list kids)])
       (if (and (comment-ex? k) (equal? (x-attr k 'w15:paraId) pid)) (x-set-attr k 'w15:done done-s) k))]
    [else
     (append kids (list (x 'w15:commentEx
                           (append (list (cons 'w15:paraId pid))
                                   (if parent (list (cons 'w15:paraIdParent parent)) '())
                                   (list (cons 'w15:done done-s)))
                           '())))]))

(define (with-pkg d pk) (struct-copy docx d [pkg pk]))

;; ---- finding ----------------------------------------------------------------------------------

(define (thread-containing cs id)
  (for/first ([t (in-list (comment-threads cs))]
              #:when (for/or ([c (in-list t)]) (equal? (comment-id c) id)))
    t))

(define (find-thread d id)
  (or (thread-containing (docx-comments d) id) (refuse "there is no comment ~a" id)))

(define (comments-part d)
  (or (related-part (docx-pkg d) (docx-main d) "comments") (refuse "the document has no comments part")))

;; d with a w14:paraId on the last paragraph of each comment in ids that lacks one; and a hash id -> paraId.
(define (ensure-para-ids d ids)
  (define name (comments-part d))
  (define used (used-paragraph-ids d))
  (define out (make-hash))
  (define pk
    (update-root (docx-pkg d) name
      (lambda (root)
        (define root2 (ensure-w14 root))
        (set-kids root2
          (for/list ([k (in-list (x-kids root2))])
            (cond
              [(and (x? k) (eq? (x-name k) 'w:comment) (member (x-attr k 'w:id) ids))
               (define ps (filter (lambda (e) (and (x? e) (eq? (x-name e) 'w:p))) (x-kids k)))
               (cond
                 [(null? ps) (refuse "comment ~a has no paragraph" (x-attr k 'w:id))]
                 [else
                  (define lp (last ps))
                  (define have (x-attr lp 'w14:paraId))
                  (define pid (or have (fresh-hex-id! used)))
                  (hash-set! out (x-attr k 'w:id) pid)
                  (if have k (set-kids k (for/list ([e (in-list (x-kids k))]) (if (eq? e lp) (x-set-attr lp 'w14:paraId pid) e))))])]
              [else k]))))))
  (values (with-pkg d pk) out))

;; ---- the body ---------------------------------------------------------------------------------

(define (rewrite-kids kids f)
  (append* (for/list ([k (in-list kids)])
             (cond
               [(rev? k) (list (struct-copy rev k [kids (rewrite-kids (rev-kids k) f)]))]
               [(wrap? k) (list (struct-copy wrap k [kids (rewrite-kids (wrap-kids k) f)]))]
               [else (f k)]))))

(define (rewrite-body body f block-f)
  (append* (for/list ([b (in-list body)])
             (cond
               [(para? b) (list (struct-copy para b [kids (rewrite-kids (para-kids b) f)]))]
               [(tbl? b) (list (struct-copy tbl b [kids (for/list ([r (in-list (tbl-kids b))])
                                                          (if (row? r)
                                                              (struct-copy row r [kids (for/list ([c (in-list (row-kids r))])
                                                                                         (if (cell? c)
                                                                                             (struct-copy cell c [kids (rewrite-body (cell-kids c) f block-f)])
                                                                                             c))])
                                                              r))]))]
               [else (block-f b)]))))

(define (marker? k name id) (and (x? k) (eq? (x-name k) name) (equal? (x-attr k 'w:id) id)))
(define (ref-items k) (if (run? k) (filter (lambda (it) (and (x? it) (eq? (x-name it) 'w:commentReference))) (run-items k)) '()))
(define (ref-run-of? k id) (for/or ([it (in-list (ref-items k))]) (equal? (x-attr it 'w:id) id)))

(define (add-reply-markers body top-id new-id)
  (define refs 0)
  (define (f k)
    (cond
      [(marker? k 'w:commentRangeStart top-id) (list k (x 'w:commentRangeStart (list (cons 'w:id new-id)) '()))]
      [(marker? k 'w:commentRangeEnd top-id) (list k (x 'w:commentRangeEnd (list (cons 'w:id new-id)) '()))]
      [(ref-run-of? k top-id)
       (set! refs (add1 refs))
       (list k (run '() #f (list (x 'w:commentReference (list (cons 'w:id new-id)) '()))))]
      [else (list k)]))
  ;; a range can begin and end between two paragraphs too
  (define out (rewrite-body body f f))
  (when (zero? refs) (refuse "comment ~a has no place in the text to reply at" top-id))
  out)

(define (remove-markers body ids)
  (define (f k)
    (cond
      [(and (x? k) (memq (x-name k) '(w:commentRangeStart w:commentRangeEnd)) (member (x-attr k 'w:id) ids)) '()]
      [(and (run? k) (for/or ([it (in-list (ref-items k))]) (member (x-attr it 'w:id) ids)))
       (define left (filter (lambda (it) (not (and (x? it) (eq? (x-name it) 'w:commentReference) (member (x-attr it 'w:id) ids))))
                            (run-items k)))
       (if (null? left) '() (list (struct-copy run k [items left])))]
      [else (list k)]))
  (rewrite-body body f f))

;; ---- the operations ---------------------------------------------------------------------------

(define (append-comment-element pk name el)
  (update-root pk name (lambda (root) (set-kids (ensure-w14 root) (append (x-kids root) (list el))))))

(define (last-para-id el)
  (define ps (filter (lambda (e) (and (x? e) (eq? (x-name e) 'w:p))) (x-kids el)))
  (x-attr (last ps) 'w14:paraId))

(define (plain-reply-to-comment st parent-id text author initials date)
  (define d0 (edit-state-docx st))
  (define t (find-thread d0 parent-id))
  (define top (car t))
  (define-values (d1 pids) (ensure-para-ids d0 (list (comment-id top))))
  (define top-pid (hash-ref pids (comment-id top)))
  (define new-id (number->string (next-id!)))
  (define el (comment-element new-id author initials date text (used-paragraph-ids d1)))
  (define pk1 (append-comment-element (docx-pkg d1) (comments-part d1) el))
  (define-values (pk2 ext-name) (ensure-extended pk1 (docx-main d1)))
  (define pk3 (update-root pk2 ext-name
                (lambda (root)
                  (set-kids root (upsert-entry (upsert-entry (x-kids root) top-pid #f (comment-done? top))
                                               (last-para-id el) top-pid (comment-done? top))))))
  (define body (add-reply-markers (docx-body d1) (comment-id top) new-id))
  (commit-docx st (with-body (with-pkg d1 pk3) body)))

(define (plain-set-comment-done st id done?)
  (define d0 (edit-state-docx st))
  (define t (find-thread d0 id))
  (define top (car t))
  (cond
    [(eq? (and (comment-done? top) #t) (and done? #t)) (values st no-changes)]
    [else
     (define-values (d1 pids) (ensure-para-ids d0 (map comment-id t)))
     (define top-pid (hash-ref pids (comment-id top)))
     (define-values (pk1 ext-name) (ensure-extended (docx-pkg d1) (docx-main d1)))
     (define pk2 (update-root pk1 ext-name
                   (lambda (root)
                     (set-kids root
                       (for/fold ([ks (x-kids root)]) ([c (in-list t)])
                         (upsert-entry ks (hash-ref pids (comment-id c)) (if (eq? c top) #f top-pid) done?))))))
     (commit-docx st (with-body (with-pkg d1 pk2) (docx-body d1)))]))

(define (plain-edit-comment st id text)
  (define d0 (edit-state-docx st))
  (define c (or (for/first ([c (in-list (docx-comments d0))] #:when (equal? (comment-id c) id)) c)
                (refuse "there is no comment ~a" id)))
  (cond
    [(equal? (comment-text c) (string-trim text)) (values st no-changes)]
    [else
     (define-values (d1 pids) (ensure-para-ids d0 (list id)))
     (define old-pid (hash-ref pids id))
     (define fresh (comment-element id "" "" "" text (used-paragraph-ids d1)))
     (define new-ps (filter x? (x-kids fresh)))
     (define fixed (append (drop-right new-ps 1) (list (x-set-attr (last new-ps) 'w14:paraId old-pid))))
     (define pk (update-root (docx-pkg d1) (comments-part d1)
                  (lambda (root)
                    (set-kids root
                      (for/list ([k (in-list (x-kids root))])
                        (if (and (x? k) (eq? (x-name k) 'w:comment) (equal? (x-attr k 'w:id) id))
                            (set-kids k fixed)
                            k))))))
     (commit-docx st (with-body (with-pkg d1 pk) (docx-body d1)))]))

(define (plain-delete-comment st id)
  (define d0 (edit-state-docx st))
  (define t (find-thread d0 id))
  (define doomed (if (equal? (comment-id (car t)) id) t (filter (lambda (c) (equal? (comment-id c) id)) t)))
  (define ids (map comment-id doomed))
  (define name (comments-part d0))
  ;; every paragraph id of a doomed comment, and (through commentsIds.xml) their durable ids
  (define pids (make-hash))
  (define pk1
    (update-root (docx-pkg d0) name
      (lambda (root)
        (set-kids root
          (for/list ([k (in-list (x-kids root))]
                     #:unless (and (x? k) (eq? (x-name k) 'w:comment) (member (x-attr k 'w:id) ids)
                                   (begin (for ([p (in-list (x-kids k))] #:when (and (x? p) (x-attr p 'w14:paraId)))
                                            (hash-set! pids (x-attr p 'w14:paraId) #t))
                                          #t)))
            k)))))
  (define (attr-matching k rx) (for/first ([a (in-list (x-attrs k))] #:when (regexp-match? rx (symbol->string (car a)))) (cdr a)))
  ;; durable ids named by the doomed paragraphs, read before commentsIds.xml is pruned
  (define durable (make-hash))
  (let ([n (related-part pk1 (docx-main d0) "commentsIds")])
    (define xd (and n (package-xdoc pk1 n)))
    (when xd
      (for ([k (in-list (x-elements (xdoc-root xd)))])
        (when (hash-ref pids (or (attr-matching k #rx":paraId$") "") #f)
          (define du (attr-matching k #rx":durableId$"))
          (when du (hash-set! durable du #t))))))
  (define pk3 (let ([n (related-part pk1 (docx-main d0) "commentsExtended")])
                (if n (update-root pk1 n (lambda (root) (set-kids root (filter (lambda (k) (not (and (comment-ex? k) (hash-ref pids (or (x-attr k 'w15:paraId) "") #f)))) (x-kids root))))) pk1)))
  (define pk4 (let ([n (related-part pk3 (docx-main d0) "commentsIds")])
                (if n (update-root pk3 n (lambda (root) (set-kids root (filter (lambda (k) (not (and (x? k) (hash-ref pids (or (attr-matching k #rx":paraId$") "") #f)))) (x-kids root))))) pk3)))
  (define pk5 (let ([n (related-part pk4 (docx-main d0) "commentsExtensible")])
                (if n (update-root pk4 n (lambda (root) (set-kids root (filter (lambda (k) (not (and (x? k) (hash-ref durable (or (attr-matching k #rx":durableId$") "") #f)))) (x-kids root))))) pk4)))
  (commit-docx st (with-body (with-pkg d0 pk5) (remove-markers (docx-body d0) ids))))

;; ---- the public operations --------------------------------------------------------------------

(define (reply-to-comment st parent-id text #:author author #:initials [initials (initials-of author)] #:date [date (now-string)])
  (run-op st 'reply-to-comment plain-reply-to-comment parent-id text author initials date))
(define (set-comment-done st id done?) (run-op st 'set-comment-done plain-set-comment-done id done?))
(define (edit-comment st id text) (run-op st 'edit-comment plain-edit-comment id text))
(define (delete-comment st id) (run-op st 'delete-comment plain-delete-comment id))
