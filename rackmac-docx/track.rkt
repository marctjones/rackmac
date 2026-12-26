#lang racket/base
;; Track mode's handlers (docs/RICH-DOCUMENTS-DESIGN.md §3.3; rd-view-edit, #448): what ops.rkt's
;; `set-tracking` installs so that typing and deleting write attributed revisions instead of editing the
;; text. `(tracking-handlers author)` gives the hash; author is
;; a string or a thunk read at each operation (the `author-name` setting), and every revision is dated
;; when it is made.
;;
;; The rules, as §3.3 numbers them:
;; 1. Typing wraps the new text in a w:ins by the author. Typing that continues the author's own
;;    insertion (inside it, at its end, or at its start) extends it; anywhere else the text gets a w:ins
;;    of its own, which splits someone else's insertion around it (the owner's rule of 2026-10-21, #524).
;;    Inside a hyperlink the text stays in the link; at a run boundary it takes the previous run's
;;    formatting, as untracked typing does.
;; 2. Deleting original text wraps it in a w:del by the author, w:t becoming w:delText (w:instrText
;;    w:delInstrText): the text stays, struck through, and the document's length does not change.
;; 3. Deleting the author's own insertion removes it outright, as if it had never been typed.
;; 4. Deleting someone else's insertion nests the author's w:del inside it.
;; 5. Return inserts a paragraph mark recorded as w:pPr/w:rPr/w:ins (on the first half, whose mark is the
;;    new one); deleting across a paragraph mark records w:pPr/w:rPr/w:del and leaves the paragraphs
;;    apart until the deletion is accepted. A mark the author inserted is removed outright (rule 3), so
;;    Return then Backspace joins the paragraphs again.
;; 7. Deleted text cannot be edited: typing inside a deletion goes to its nearer edge (ops.rkt), and
;;    deleting it again changes nothing.
;; Adjacent deletions by one author at one level become one w:del. Accept, reject and the comment operations (comment-ops.rkt) are
;; not tracked (Word resolves and comments with Track Changes on); every other operation is refused in
;; track mode, as `run-op` does for an operation with no handler; formatting (rule 6) has its handlers in
;; track-format.rkt (#449). A deletion that would touch a field or an object other than a tab or break is refused too.
(require racket/list "xml.rkt" "model.rkt" (submod "ops.rkt" internals) "track-format.rkt"
         (only-in "comment-ops.rkt" plain-reply-to-comment plain-set-comment-done plain-edit-comment plain-delete-comment)
         (only-in "ops.rkt" edit-state edit-state-docx no-changes paragraph-length))
(provide tracking-handlers
         deleted-run)       ; for revision-changes.rkt

(define (tracking-handlers author)
  (define (who) (let ([a (if (procedure? author) (author) author)]) (if (and (string? a) (not (string=? a ""))) a "Author")))
  (hash-union/format who
        'insert-text (lambda (st loc text) (track-insert-text st loc text (who) (now-string)))
        'delete-range (lambda (st range) (track-delete-range st range (who) (now-string)))
        'split-paragraph (lambda (st loc) (track-split-paragraph st loc (who) (now-string)))
        'join-paragraphs (lambda (st id) (track-join-paragraphs st id (who) (now-string)))
        'accept (lambda (st t) (plain-resolve st t 'accept))
        'reject (lambda (st t) (plain-resolve st t 'reject))
        'add-comment plain-add-comment
        'reply-to-comment plain-reply-to-comment 'set-comment-done plain-set-comment-done
        'edit-comment plain-edit-comment 'delete-comment plain-delete-comment))

;; Rule 6 (formatting: w:rPrChange, w:pPrChange) is track-format.rkt's (rd-surface-edit, #449).
(define (hash-union/format who . kvs)
  (for/fold ([h (apply hash kvs)]) ([(k v) (in-hash (format-handlers who))]) (hash-set h k v)))

;; ---- revisions ---------------------------------------------------------------------------------

(define (rev-attrs-for me date)
  (list (cons 'w:id (number->string (next-id!))) (cons 'w:author me) (cons 'w:date date)))
(define (ins-by? k me) (and (rev? k) (eq? (rev-kind k) 'ins) (equal? (rev-author k) me)))
(define (rev-width k) (for/sum ([u (in-list (measure-kids (rev-kids k) '()))]) (unit-w u)))

;; ---- typing ------------------------------------------------------------------------------------

(define (track-insert-text st loc text me date)
  (unless (loc? loc) (refuse "a place is (paragraph-id . offset)"))
  (define d (edit-state-docx st))
  (define-values (i p off) (resolve-loc d loc))
  (cond
    [(string=? text "") (values st no-changes)]
    [else
     (define items (text->items text))
     (define table (hash (para-id p) (lambda (p) (struct-copy para p [kids (insert-kids (para-kids p) off items me date)]))))
     (commit-docx st (with-body d (replace-paragraphs (docx-body d) table)))]))

(define (insert-kids kids o items me date)
  (define us (measure-kids kids '()))
  (define v (list->vector us))
  (define-values (kind a b) (locate us o))
  (define (replace-at i new) (append (take kids i) (list new) (drop kids (add1 i))))
  (cond
    [(eq? kind 'inside)
     (define u (vector-ref v a))
     (define k (unit-v u))
     (cond
       [(pair? (unit-before u)) (refuse "that position is inside a field")]
       [(ins-by? k me) (replace-at a (struct-copy rev k [kids (insert-into-kids (rev-kids k) b items)]))]
       [(wrap? k) (replace-at a (struct-copy wrap k [kids (insert-kids (wrap-kids k) b items me date)]))]
       [else (fresh-insertion kids o items me date)])]
    [else
     ;; a boundary: the last text before o is unit (sub1 (car a)), the next text unit (last a)
     (define prev-i (sub1 (car a)))
     (define ni (last a))
     (define prev (and (>= prev-i 0) (vector-ref v prev-i)))
     (define next (and (< ni (vector-length v)) (vector-ref v ni)))
     (cond
       [(and prev (ins-by? (unit-v prev) me) (null? (unit-after prev)))
        (define k (unit-v prev))
        (replace-at prev-i (struct-copy rev k [kids (insert-into-kids (rev-kids k) (rev-width k) items)]))]
       [(and next (ins-by? (unit-v next) me) (null? (unit-before next)))
        (define k (unit-v next))
        (replace-at ni (struct-copy rev k [kids (insert-into-kids (rev-kids k) 0 items)]))]
       [else (fresh-insertion kids o items me date)])]))

;; The text in a w:ins of its own at o, in the formatting of the run before it (or after it).
(define (fresh-insertion kids o items me date)
  (define-values (L R split?) (cut-kids kids '() o))
  (define ref (or (and (pair? L) (deep-last-run L)) (deep-first-run R)))
  (define r (run '() (and ref (strip-rpr-change (run-rpr ref))) (merge-text-items items)))
  (append L (list (rev 'ins (rev-attrs-for me date) (list r))) R))

;; ---- deleting ----------------------------------------------------------------------------------

(define (deleted-item it)
  (cond [(and (x? it) (eq? (x-name it) 'w:t)) (struct-copy x it [name 'w:delText])]
        [(and (x? it) (eq? (x-name it) 'w:instrText)) (struct-copy x it [name 'w:delInstrText])]
        [else it]))
(define (deleted-run r) (struct-copy run r [items (map deleted-item (run-items r))]))

;; The kids with [s,e) deleted by `me`, per the rules in the header.
(define (delete-kids kids stack s e me date)
  (define us (measure-kids kids stack))
  (define out
    (let loop ([us us] [pos 0] [acc '()])
      (cond
        [(null? us) (reverse acc)]
        [else
         (define u (car us))
         (define k (unit-v u))
         (define w (unit-w u))
         (define a pos)
         (define b (+ pos w))
         (define (next . new) (loop (cdr us) b (append (reverse new) acc)))
         (cond
           [(or (outside? a w b s e) (= w 0)) (next k)]
           [(run? k)
            (define before (unit-before u))
            (define-values (l1 rest) (cut-items (run-items k) before (max 0 (- s a)) #:any-depth? #t))
            (define-values (m r) (cut-items rest (items-stack-after l1 before) (- (min w (- e a)) (max 0 (- s a))) #:any-depth? #t))
            (define (piece items) (if (null? items) '() (list (struct-copy run k [items items]))))
            (apply next (append (piece l1)
                                (if (null? m) '() (list (rev 'del (rev-attrs-for me date) (list (deleted-run (struct-copy run k [items m]))))))
                                (piece r)))]
           [(ins-by? k me)
            (define inner (merge-runs (for/list ([c (in-list (delete-in-kids (rev-kids k) (unit-before u) (- s a) (- e a) (make-hasheq)))])
                                        (if (run? c) (struct-copy run c [items (merge-text-items (run-items c))]) c))))
            (if (null? inner) (next) (next (struct-copy rev k [kids inner])))]
           [(and (rev? k) (memq (rev-kind k) '(del moveFrom))) (next k)]
           [(rev? k) (next (struct-copy rev k [kids (delete-kids (rev-kids k) (unit-before u) (- s a) (- e a) me date)]))]
           [(wrap? k) (next (struct-copy wrap k [kids (delete-kids (wrap-kids k) (unit-before u) (- s a) (- e a) me date)]))]
           [else (refuse "deleting an object with Track Changes on is not available yet")])])))
  (merge-deletions out me))

;; Adjacent w:del by me become one.
(define (merge-deletions kids me)
  (let loop ([ks kids] [acc '()])
    (cond
      [(null? ks) (reverse acc)]
      [(and (pair? acc) (del-by? (car ks) me) (del-by? (car acc) me))
       (loop (cdr ks) (cons (struct-copy rev (car acc) [kids (merge-runs (append (rev-kids (car acc)) (rev-kids (car ks))))]) (cdr acc)))]
      [else (loop (cdr ks) (cons (car ks) acc))])))
;; Adjacent runs with the same properties become one.
(define (merge-runs kids)
  (let loop ([ks kids] [acc '()])
    (cond
      [(null? ks) (reverse acc)]
      [(and (pair? acc) (run? (car ks)) (run? (car acc)) (equal? (run-rpr (car ks)) (run-rpr (car acc)))
            (equal? (run-attrs (car ks)) (run-attrs (car acc))))
       (loop (cdr ks) (cons (struct-copy run (car acc) [items (merge-text-items (append (run-items (car acc)) (run-items (car ks))))]) (cdr acc)))]
      [else (loop (cdr ks) (cons (car ks) acc))])))
(define (del-by? k me) (and (rev? k) (eq? (rev-kind k) 'del) (equal? (rev-author k) me)))

(define (no-fields! kids s e)
  (for ([ex (in-list (field-extents kids))])
    (unless (or (<= e (cadr ex)) (>= s (caddr ex)))
      (refuse "deleting a field with Track Changes on is not available yet"))))

;; ---- paragraph marks ---------------------------------------------------------------------------

(define (mark-revision p)
  (define ppr (para-ppr p))
  (define rpr (and ppr (x-kid ppr 'w:rPr)))
  (and rpr (for/first ([k (in-list (x-kids rpr))] #:when (and (x? k) (memq (x-name k) '(w:ins w:del)))) k)))
(define (mark-has? p name)
  (define ppr (para-ppr p))
  (define rpr (and ppr (x-kid ppr 'w:rPr)))
  (and rpr (for/first ([k (in-list (x-kids rpr))] #:when (and (x? k) (eq? (x-name k) name))) k)))
(define (mark-inserted-by? p me)
  (define m (mark-has? p 'w:ins))
  (and m (equal? (x-attr m 'w:author) me) (not (mark-has? p 'w:del))))

;; p with `el` (a w:ins or w:del) recorded on its paragraph mark: first in the mark's w:rPr, as CT_ParaRPr
;; orders them.
(define (with-mark-revision p el)
  (define ppr (or (para-ppr p) (x 'w:pPr '() '())))
  (define rpr (x-kid ppr 'w:rPr))
  (define ppr2
    (if rpr
        (struct-copy x ppr [kids (for/list ([k (in-list (x-kids ppr))])
                                   (if (eq? k rpr) (struct-copy x rpr [kids (cons el (x-kids rpr))]) k))])
        (struct-copy x ppr [kids (ordered-insert (x-kids ppr) (x 'w:rPr '() (list el)) ppr-order)])))
  (struct-copy para p [ppr ppr2]))

(define (mark-element name me date) (x name (rev-attrs-for me date) '()))

;; ---- the operations ----------------------------------------------------------------------------

(define (track-delete-range st range me date)
  (define d (edit-state-docx st))
  (define pieces (range-pieces d range))
  (cond
    [(and (null? (cdr pieces)) (= (cadr (car pieces)) (caddr (car pieces)))) (values st no-changes)]
    [(null? (cdr pieces))
     (define pc (car pieces))
     (no-fields! (para-kids (car pc)) (cadr pc) (caddr pc))
     (define table (hash (para-id (car pc)) (lambda (p) (struct-copy para p [kids (delete-kids (para-kids p) '() (cadr pc) (caddr pc) me date)]))))
     (commit-docx st (with-body d (replace-paragraphs (docx-body d) table)))]
    [else
     (for ([pc (in-list pieces)]) (no-fields! (para-kids (car pc)) (cadr pc) (caddr pc)))
     (define last-p (car (last pieces)))
     ;; each paragraph's text, then the marks of all but the last
     (define edited
       (for/hasheq ([pc (in-list pieces)])
         (define p (car pc))
         (define kids (if (< (cadr pc) (caddr pc)) (delete-kids (para-kids p) '() (cadr pc) (caddr pc) me date) (para-kids p)))
         (values p (struct-copy para p [kids kids]))))
     (define marks (for/list ([pc (in-list pieces)] #:unless (eq? (car pc) last-p)) (car pc)))
     (define joins (for/hasheq ([p (in-list marks)] #:when (mark-inserted-by? p me)) (values p #t)))
     (define done? #f)
     (define new-body
       (edit-lists
        (lambda (bs)
          (cond
            [(memq (car marks) bs)
             (unless (for/and ([pc (in-list pieces)]) (memq (car pc) bs)) (refuse "the range crosses a table boundary"))
             (set! done? #t)
             (let loop ([bs bs] [group '()] [acc '()])
               (cond
                 [(null? bs) (reverse acc)]
                 [else
                  (define b (car bs))
                  (define e (hash-ref edited b #f))
                  (cond
                    [(not e)
                     (when (pair? group) (refuse "the range crosses a table"))
                     (loop (cdr bs) group (cons b acc))]
                    [(hash-ref joins b #f) (loop (cdr bs) (cons e group) acc)]
                    [else
                     (define e2 (if (and (memq b marks) (not (mark-has? e 'w:del))) (with-mark-revision e (mark-element 'w:del me date)) e))
                     (define joined (if (null? group) e2 (struct-copy para e2 [kids (append (append* (map para-kids (reverse group))) (para-kids e2))])))
                     (loop (cdr bs) '() (cons joined acc))])]))]
            [else bs]))
        (docx-body d)))
     (unless done? (refuse "the range crosses a table boundary"))
     (commit-docx st (with-body d new-body))]))

(define (track-split-paragraph st loc me date)
  (define-values (st2 ch) (plain-split-paragraph st loc))
  (define d2 (edit-state-docx st2))
  (define body (replace-paragraphs (docx-body d2)
                                   (hash (car loc) (lambda (p) (with-mark-revision p (mark-element 'w:ins me date))))))
  (values (struct-copy edit-state st2 [docx (with-body d2 body)]) ch))

(define (track-join-paragraphs st id me date)
  (define d (edit-state-docx st))
  (define ps (all-paragraphs (docx-body d)))
  (define tail (memf (lambda (p) (equal? (para-id p) id)) ps))
  (unless (and tail (pair? (cdr tail))) (refuse "paragraph ~a has no paragraph after it to join" id))
  (define p (car tail))
  (track-delete-range st (cons (cons id (paragraph-length p)) (cons (para-id (cadr tail)) 0)) me date))
