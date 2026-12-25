#lang rackmac/part
;; The Review menu of a .docx document (change-commands.rkt has the rest of it), for comments: put on words, answered, changed, resolved and deleted. They also work on a comment in the panel
;; Comments, by a right click there. With none given it is the one that the caret is in.
(require racket/list racket/string rackmac/docx rackmac/shell rackmac/text "comment-data.rkt" "format.rkt" "tracked.rkt" "typing.rkt")
(provide add-comment-commands!)

(define (add-comment-commands! here)
  (register! 'menu 'wordprocessor-review (menu-title "&Review" 29) #:scope here)
  (define (add! name title help run order #:keys [keys #f] #:arguments [arguments '()])
    (add-command! here name title help run keys 10 order #:menu 'wordprocessor-review #:arguments arguments))
  (define note (make-argument 'note margin-note-type #:from-subject? #t #:optional? #t))
  (define (words prompt [default #f]) (make-argument 'words string-type #:prompt prompt #:default default))
  (add! 'wordprocessor-comment "New &Comment\u2026" "Puts a comment on the selected words." comment! 10 #:keys "Mod+Alt+M" #:arguments (list (words "Comment")))
  (add! 'wordprocessor-reply "Repl&y to Comment\u2026" "Answers the comment here." reply! 20 #:arguments (list note (words "Answer")))
  (add! 'wordprocessor-edit-comment "&Edit Comment\u2026" "Changes the words of the comment here, or of the last answer to it." edit! 30
        #:arguments (list note (words "Comment" (lambda (ctx) (let ([c (clicked-or ctx last-at-caret)]) (and c (comment-words c)))))))
  (add! 'wordprocessor-resolve "&Resolve Comment" "Marks the comment here as dealt with, or opens it again." resolve! 40 #:arguments (list note))
  (add! 'wordprocessor-delete-comment "&Delete Comment" "Takes away the comment here, with the answers to it." delete! 50 #:arguments (list note)))

;; ---- which comment --------------------------------------------------------------------------------------

;; The smallest that the caret is in or at the edge of; an answer stands where its comment does.
(define (at-caret ctx)
  (define at (first (context-selection ctx)))
  (define found (filter (lambda (c) (and (not (comment-parent c)) (<= (comment-from c) at (comment-to c)))) (comments-of (context-value ctx))))
  (and (pair? found) (first (sort found < #:key (lambda (c) (- (comment-to c) (comment-from c)))))))
(define (last-at-caret ctx) (let ([c (at-caret ctx)]) (and c (last (thread-of (comments-of (context-value ctx)) c)))))
;; The one that is clicked in the panel, or what `otherwise` finds.
(define (clicked-or ctx otherwise)
  (define row (context-focus ctx))
  (or (and (margin-note? row) (findf (lambda (c) (equal? (comment-id c) (margin-note-name row))) (comments-of (context-value ctx)))) (otherwise ctx)))
;; The one that a command is about.
(define (the-comment ctx note otherwise)
  (cond [note (or (and (margin-note-name note) (findf (lambda (c) (equal? (comment-id c) (margin-note-name note))) (comments-of (context-value ctx))))
                  (error "This is not a comment."))]
        [else (or (otherwise ctx) (error "There is no comment here."))]))

;; ---- what is said ------------------------------------------------------------------------------------------

(define (said typed)
  (define s (regexp-replace* #px"^\\s+|\\s+$|[\u0000-\u0008\u000b-\u001f]" typed ""))
  (when (string=? s "") (error "A comment needs some words."))
  (string->immutable-string s))
;; A comment of the file has a number for its id, and one that is made here a name until it is in the file.
(define (new-id document)
  (define last-one
    (for*/fold ([n 0]) ([c (in-list (comments-of document))] [m (in-value (regexp-match #rx"^new-([0-9]+)$" (comment-id c)))] #:when m) (max n (string->number (second m)))))
  (string->immutable-string (format "new-~a" (add1 last-one))))
(define (ranges-of document id) (filter (lambda (p) (equal? (third p) (cons 'comment id))) (property-set->list (document-properties document))))
;; Only in a document that can be changed at all where the comment is.
(define (check-place document c) (unless (changeable? document (paragraph-end document (comment-from c))) (error "That part of the document cannot be changed here.")))
(define (say! ctx label set remove) (commit-always! ctx label (text-change (context-value ctx) '() #:set set #:remove remove)))
(define (put-value! ctx label comments value)
  (define document (context-value ctx))
  (for ([c (in-list comments)]) (check-place document c))
  (say! ctx label (for*/list ([c (in-list comments)] [r (in-list (ranges-of document (comment-id c)))]) (list (first r) (second r) (third r) (value c))) '()))

(define (comment! ctx typed)
  (define document (context-value ctx))
  (define-values (from to) (chosen-words document (context-selection ctx)))
  (define places (words-in document from to))
  (when (null? places) (error (if (< from to) "A comment cannot be put here." "Select the words that the comment is about first.")))
  (define-values (start end) (values (car (first places)) (cdr (last places))))
  (for ([p (in-list (property-set-in (document-properties document) start end))])
    (when (and (eq? (third p) 'ends) (memq (fourth p) '(cell row table))) (error "Select words in one cell, or outside the table.")))
  (say! ctx "Comment" (list (list start end (cons 'comment (new-id document)) (comment-value (author ctx) (time-stamp) (said typed) #f #f))) '()))

(define (reply! ctx note typed)
  (when (eq? (other-format (context-value ctx)) 'rtf) (error "An .rtf file cannot keep an answer to a comment. Add a comment of its own, or choose Open a Copy as .docx."))
  (define document (context-value ctx))
  (define top (first (thread-of (comments-of document) (the-comment ctx note at-caret))))
  (define key (cons 'comment (new-id document)))
  (define value (comment-value (author ctx) (time-stamp) (said typed) (comment-id top) (comment-done? top)))
  (check-place document top)
  (say! ctx "Reply" (for/list ([r (in-list (ranges-of document (comment-id top)))]) (list (first r) (second r) key value)) '()))

(define (edit! ctx note typed)
  (define c (the-comment ctx note last-at-caret))
  (define words (said typed))
  (put-value! ctx "Edit Comment" (list c) (lambda (c) (comment-value (comment-author c) (comment-time c) words (comment-parent c) (comment-done? c)))))

(define (resolve! ctx note)
  (when (eq? (other-format (context-value ctx)) 'rtf) (error "An .rtf file cannot keep that a comment is dealt with. Delete the comment, or choose Open a Copy as .docx."))
  (define c (the-comment ctx note at-caret))
  (define thread (thread-of (comments-of (context-value ctx)) c))
  (define done? (not (comment-done? (first thread))))
  (put-value! ctx (if done? "Resolve Comment" "Open Comment Again") thread
              (lambda (c) (comment-value (comment-author c) (comment-time c) (comment-words c) (comment-parent c) done?))))

(define (delete! ctx note)
  (define document (context-value ctx))
  (define c (the-comment ctx note at-caret))
  (define gone (if (comment-parent c) (list c) (thread-of (comments-of document) c)))
  (for ([c (in-list gone)]) (check-place document c))
  (say! ctx "Delete Comment" '() (for*/list ([c (in-list gone)] [r (in-list (ranges-of document (comment-id c)))]) (list (first r) (second r) (third r)))))
