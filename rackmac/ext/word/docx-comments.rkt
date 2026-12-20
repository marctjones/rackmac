#lang racket/base
;; A Word document's comments and tracked changes in the shared Comments panel
;; (docs/RICH-DOCUMENTS-DESIGN.md §8, rd-comments-pane; DESIGN.md §1, Shared foundations item 6):
;; the annotation provider for the .docx Language, read-only.
;;
;; Each top comment of comments.xml is a thread, its replies (commentsExtended.xml) the thread's
;; replies, each keeping its w:id; a resolved top comment (w15:done) is resolved. Each tracked change
;; the projection groups (one per stretch by one author at one time) is a suggestion with what it
;; reads as once accepted. Anchors are ((block-id . offset) . (block-id . offset)) at the document's
;; edit version (Shared foundations item 4); a comment with only a reference point is zero-length.
;;
;; The panel's quote of a suggestion reads only offset ranges, so every change here carries a
;; `detail` saying what it does: a formatting change Word's own words ("Formatting"), an insertion
;; or deletion the text it inserts or deletes.
;;
;; Accept and Reject resolve a change through the core (docx-review.rkt's commands do the same), once
;; the tab is not read-only; while it is, the provider's editable answer is the tab's read-only reason,
;; so they show disabled with it. A resolved change is gone from the document, so the panel's
;; "resolved" update after one is a no-op here.
;;
;; Comments (rd-comments-edit, #499) are edited through the core too: New Comment adds one on the
;; selection, Reply answers a thread, Resolve and Reopen set its w15:done, Edit changes its words, Delete
;; removes it with its replies and its markers; each is one undo step and is written to comments.xml and
;; commentsExtended.xml on Save. The panel's shared actions hand the provider a whole changed annotation;
;; `#:update!` reads which change it is by comparing with the stored one (text, a reply more, state).
(require racket/class racket/list racket/string racket/date
         "../../annotations.rkt" "../../document.rkt" "docx-document.rkt"
         (only-in "docx-lib.rkt" [accept docx-accept] [reject docx-reject] para-view-spans
                  [add-comment docx-add-comment] [reply-to-comment docx-reply] [set-comment-done docx-set-done]
                  [edit-comment docx-edit-comment] [delete-comment docx-delete-comment])
         (only-in "../../settings.rkt" setting-ref)
         (only-in "docx-render.rkt" author-colors author-palette)
         (only-in "docx-lib.rkt" projection-comments projection-suggestions
                  anchored-comment-comment anchored-comment-start anchored-comment-end
                  comment-id comment-author comment-date comment-text comment-parent comment-done?
                  suggestion-id suggestion-start suggestion-end suggestion-author suggestion-date
                  suggestion-replacement suggestion-detail))
(provide docx-annotations docx-time docx-provider change-detail author-colour-name)

;; An ISO 8601 date as Word writes it ("2026-10-01T10:00:00Z") -> seconds, or #f.
(define (docx-time s)
  (define m (and s (regexp-match #px"^(\\d{4})-(\\d\\d)-(\\d\\d)T(\\d\\d):(\\d\\d):(\\d\\d)" s)))
  (and m (let ([n (map string->number (cdr m))])
           (with-handlers ([exn:fail? (lambda (e) #f)])
             (find-seconds (list-ref n 5) (list-ref n 4) (list-ref n 3) (list-ref n 2) (list-ref n 1) (list-ref n 0) #f)))))

(define cache (make-weak-hasheq))      ; projection -> annotations: a document projected again lists afresh

;; The annotations of tab b's Word document, comments first, in document order.
(define (docx-annotations b)
  (define d (docx-document-of b))
  (if (not d) '() (hash-ref! cache (send d get-projection) (lambda () (build b d)))))

(define (build b d)
  (define proj (send d get-projection))
  (define (anchor-of start end) (make-anchor d (and start end (cons start end))))   ; the document keeps the edit version
  (define acs (projection-comments proj))
  (define replies-of (make-hash))      ; top comment id -> replies, oldest first
  (define (top-of c)                   ; a reply to a reply belongs to its top comment's thread
    (let loop ([c c] [seen '()])
      (define parent (and (comment-parent c) (not (member (comment-parent c) seen))
                          (findf (lambda (x) (equal? (comment-id x) (comment-parent c))) (map anchored-comment-comment acs))))
      (if parent (loop parent (cons (comment-id c) seen)) c)))
  (for ([ac (in-list acs)])
    (define c (anchored-comment-comment ac))
    (when (comment-parent c)
      (hash-update! replies-of (comment-id (top-of c))
                    (lambda (l) (append l (list (make-reply (comment-text c) #:author (or (comment-author c) "")
                                                            #:time (docx-time (comment-date c)) #:id (comment-id c)))))
                    '())))
  (define comments
    (for/list ([ac (in-list acs)] #:unless (comment-parent (anchored-comment-comment ac)))
      (define c (anchored-comment-comment ac))
      (make-annotation #:id (comment-id c)
                       #:anchor (anchor-of (anchored-comment-start ac) (anchored-comment-end ac))
                       #:text (or (comment-text c) "")
                       #:author (or (comment-author c) "")
                       #:time (docx-time (comment-date c))
                       #:kind 'comment
                       #:state (if (comment-done? c) 'resolved 'open)
                       #:replies (hash-ref replies-of (comment-id c) '()))))
  ;; each author's colour, as the view draws their changes (docx-view.rkt's fill!)
  (define colours (author-colors (append* (for/list ([l (in-list (send d get-lines))] #:when (line-pv l))
                                            (para-view-spans (line-pv l))))))
  (define suggestions
    (for/list ([s (in-list (projection-suggestions proj))])
      (define start (and (suggestion-start s) (send d locator->position (suggestion-start s))))
      (define end (and (suggestion-end s) (send d locator->position (suggestion-end s))))
      (define shown (if (and start end (<= start end)) (send d document-text start end) ""))
      (make-annotation #:id (suggestion-id s)
                       #:anchor (anchor-of (suggestion-start s) (suggestion-end s))
                       #:author (or (suggestion-author s) "")
                       #:time (docx-time (suggestion-date s))
                       #:kind 'suggestion
                       #:replacement (suggestion-replacement s)
                       #:detail (change-detail (suggestion-detail s) shown (suggestion-replacement s)
                                               #:colour (author-colour-name (hash-ref colours (suggestion-author s) #f))))))
  (append comments suggestions))

;; What a change does: a first line in Word's words for its kind -- Inserted, Deleted, Formatted, Moved --
;; with the text it is on (the panel's row shows it), then the colour the view draws its author's changes
;; in (a row cannot be coloured: list-box% draws text). kind is the projection's (projection.rkt).
(define (change-detail kind shown replacement #:colour [colour #f])
  (define (q s) (let ([t (string-trim (regexp-replace* #rx"\n" s " "))])
                  (if (> (string-length t) 80) (string-append (substring t 0 79) "…") t)))
  (define what
    (cond
      [(equal? kind "Insertion") (format "Inserted “~a”" (q shown))]
      [(equal? kind "Deletion") (format "Deleted “~a”" (q shown))]
      [(equal? kind "Replacement") (format "Inserted and deleted “~a”" (q shown))]
      [(equal? kind "Formatting") (format "Formatted “~a”" (q shown))]
      [(equal? kind "Paragraph formatting") (format "Formatted paragraph “~a”" (q shown))]
      [(equal? kind "Moved here") (format "Moved “~a” (to here)" (q shown))]
      [(equal? kind "Moved from here") (format "Moved “~a” (from here)" (q shown))]
      [(equal? kind "Paragraph break inserted") "Inserted a paragraph break"]
      [(equal? kind "Paragraph break deleted") "Deleted a paragraph break"]
      [(equal? kind "Row inserted") "Inserted a table row"]
      [(equal? kind "Row deleted") "Deleted a table row"]
      [else (or kind "Changed")]))
  (if colour (format "~a\nShown in ~a." what colour) what))

;; The view's colour for an author ("C00000"), by name.
(define colour-names '("red" "blue" "green" "purple" "orange" "teal" "rose" "slate"))
(define (author-colour-name hex)
  (define i (and hex (index-of author-palette hex)))
  (and i (list-ref colour-names i)))

;; The positions an annotation covers in d, or #f.
(define (range-of d a)
  (define loc (anchor-locator (annotation-anchor a)))
  (define s (and (pair? loc) (send d locator->position (car loc))))
  (define e (and (pair? loc) (send d locator->position (cdr loc))))
  (and s e (cons s e)))

(define (read-only b)
  (or (send b read-only-reason) "Rackmac cannot change that comment."))

(define (refuse b a) (raise-user-error 'docx (read-only b)))

;; The person writing: the author-name setting, as the Track Changes toggle uses it.
(define (author) (let ([a (setting-ref 'author-name)]) (if (and (string? a) (not (string=? a ""))) a "Author")))

;; Runs a core comment operation on b's document, said and undone like any edit; the document or a refusal.
(define (edit! b a proc)
  (define d (docx-document-of b))
  (when (or (not d) (send b read-only-reason)) (refuse b a))
  (send d apply-op! proc)
  d)

(define (add-comment! b a)
  (define loc (anchor-locator (annotation-anchor a)))
  (define d0 (docx-document-of b))
  (define s (and d0 (pair? loc) (send d0 position->locator (car loc))))
  (define e (and d0 (pair? loc) (send d0 position->locator (cdr loc))))
  (unless (and s e) (raise-user-error 'docx "Select text inside a paragraph to comment on."))
  (define before (map annotation-id (docx-annotations b)))
  (edit! b a (lambda (st) (docx-add-comment st (cons s e) (annotation-text a) #:author (author))))
  (or (for/first ([n (in-list (docx-annotations b))] #:unless (member (annotation-id n) before)) n) a))

;; The panel's whole-annotation updates, as the one change each is.
(define (update-comment! b a)
  (define cur (findf (lambda (x) (equal? (annotation-id x) (annotation-id a))) (docx-annotations b)))
  (cond
    [(and (eq? (annotation-kind a) 'suggestion) (eq? (annotation-state a) 'resolved)) (void)]
    [(or (not cur) (eq? (annotation-kind a) 'suggestion)) (refuse b a)]
    [(not (equal? (annotation-text a) (annotation-text cur)))
     (edit! b a (lambda (st) (docx-edit-comment st (annotation-id a) (annotation-text a))))]
    [(> (length (annotation-replies a)) (length (annotation-replies cur)))
     (define r (last (annotation-replies a)))
     (edit! b a (lambda (st) (docx-reply st (annotation-id a) (reply-text r) #:author (author))))]
    [(not (eq? (annotation-state a) (annotation-state cur)))
     (edit! b a (lambda (st) (docx-set-done st (annotation-id a) (eq? (annotation-state a) 'resolved))))]
    [else (void)]))

;; Accept or reject suggestion a's change in b's document, through the core.
(define (resolve! b a mode)
  (define d (docx-document-of b))
  (when (or (not d) (send b read-only-reason)) (refuse b a))
  (send d apply-op! (lambda (st) ((if (eq? mode 'accept) docx-accept docx-reject) st (anchor-locator (annotation-anchor a))))))

(define docx-provider
  (make-annotation-provider
   #:list docx-annotations
   #:add! add-comment!
   ;; the panel marks a suggestion resolved after accepting or rejecting it: the change is already gone
   #:update! update-comment!
   ;; the selection is the view's, not the tab's text's
   #:selection (lambda (b) (define d (docx-document-of b))
                 (if d (cons (send d get-start-position) (send d get-end-position)) (cons 0 0)))
   #:delete! (lambda (b a) (edit! b a (lambda (st) (docx-delete-comment st (annotation-id a)))) (void))
   #:editable (lambda (b) (or (send b read-only-reason) #t))
   ;; a read-only tab lists every action (shown disabled, with the reason); an editable one stores comments
   ;; (add, answer, resolve, edit, delete) but not suggestions, which are tracked changes made in the text
   #:capabilities (lambda (b) (if (send b read-only-reason) annotation-capabilities '(add edit delete reply resolve)))
   #:reveal! (lambda (b a)
               (define d (docx-document-of b))
               (define r (and d (range-of d a)))
               (when r
                 (send d set-position (car r) (cdr r))
                 (send d take-focus!)))
   #:resolve-author! (lambda (b who mode)
                       (define d (docx-document-of b))
                       (when (or (not d) (send b read-only-reason)) (raise-user-error 'docx (read-only b)))
                       (send d apply-op! (lambda (st) ((if (eq? mode 'accept) docx-accept docx-reject) st (cons 'author who)))))
   #:accept! (lambda (b a) (resolve! b a 'accept))
   #:reject! (lambda (b a) (resolve! b a 'reject))
   #:ids-at-selection
   (lambda (b)
     (define d (docx-document-of b))
     (cond
       [(not d) '()]
       [else
        (define s (send d get-start-position))
        (define e (send d get-end-position))
        (for*/list ([a (in-list (docx-annotations b))]
                    [r (in-value (range-of d a))]
                    #:when (and r (if (= s e) (<= (car r) s (cdr r)) (and (< s (cdr r)) (< (car r) e)))))
          (annotation-id a))]))))

(register-annotation-provider! 'docx-mode docx-provider)
