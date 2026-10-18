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
;; or deletion the text it inserts or deletes. Nothing can be changed until editing is enabled
;; (rd-ops, which waits on foundations item 8): the provider's editable answer is the tab's read-only
;; reason, so Reply, Resolve, Accept and Reject show disabled with it; a pending change has no
;; outcome yet.
(require racket/class racket/list racket/string racket/date
         "annotations.rkt" "document.rkt" "docx-document.rkt"
         (only-in "docx-lib.rkt" projection-comments projection-suggestions
                  anchored-comment-comment anchored-comment-start anchored-comment-end
                  comment-id comment-author comment-date comment-text comment-parent comment-done?
                  suggestion-id suggestion-start suggestion-end suggestion-author suggestion-date
                  suggestion-replacement suggestion-detail))
(provide docx-annotations docx-time docx-provider)

;; An ISO 8601 date as Word writes it ("2026-10-01T10:00:00Z") -> seconds, or #f.
(define (docx-time s)
  (define m (and s (regexp-match #px"^(\\d{4})-(\\d\\d)-(\\d\\d)T(\\d\\d):(\\d\\d):(\\d\\d)" s)))
  (and m (let ([n (map string->number (cdr m))])
           (with-handlers ([exn:fail? (lambda (e) #f)])
             (find-seconds (list-ref n 5) (list-ref n 4) (list-ref n 3) (list-ref n 2) (list-ref n 1) (list-ref n 0) #f)))))

(define cache (make-weak-hasheq))      ; docx-document -> annotations

;; The annotations of tab b's Word document, comments first, in document order.
(define (docx-annotations b)
  (define d (docx-document-of b))
  (if (not d) '() (hash-ref! cache d (lambda () (build b d)))))

(define (build b d)
  (define proj (send d get-projection))
  (define (anchor-of start end) (make-anchor b (and start end (cons start end))))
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
                       #:detail (change-detail (suggestion-detail s) shown (suggestion-replacement s)))))
  (append comments suggestions))

;; What a change does, in one line: Word's name for a formatting change; the words for the rest.
(define (change-detail kind shown replacement)
  (define (q s) (let ([t (string-trim (regexp-replace* #rx"\n" s " "))])
                  (if (> (string-length t) 80) (string-append (substring t 0 79) "…") t)))
  (cond
    [(equal? kind "Insertion") (format "Inserted “~a”" (q shown))]
    [(equal? kind "Deletion") (format "Deleted “~a”" (q shown))]
    [else (or kind "Change")]))

;; The positions an annotation covers in d, or #f.
(define (range-of d a)
  (define loc (anchor-locator (annotation-anchor a)))
  (define s (and (pair? loc) (send d locator->position (car loc))))
  (define e (and (pair? loc) (send d locator->position (cdr loc))))
  (and s e (cons s e)))

(define (read-only b)
  (or (send b read-only-reason) "Comments and tracked changes in Word documents cannot be changed yet."))

(define (refuse b a) (raise-user-error 'docx (read-only b)))

(define docx-provider
  (make-annotation-provider
   #:list docx-annotations
   #:add! (lambda (b a) (refuse b a))
   #:update! (lambda (b a) (refuse b a))
   #:editable read-only
   #:reveal! (lambda (b a)
               (define d (docx-document-of b))
               (define r (and d (range-of d a)))
               (when r
                 (send d set-position (car r) (cdr r))
                 (send d take-focus!)))
   #:accept! (lambda (b a) (refuse b a))
   #:reject! (lambda (b a) (refuse b a))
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
