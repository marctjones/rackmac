#lang rackmac/part
;; What a screen reader says of a place in a document besides its text: a paragraph's number, and the comments, tracked changes and notes.
;; That one is a heading Rally says. Entering a paragraph says its number and how many of those it has, and entering one of them says it.
(require racket/list racket/string rackmac/docx rackmac/text "comment-data.rkt" "format.rkt" "look.rkt" "paragraphs.rkt")
(provide what-is-heard heard-at)

;; text: that it was read from. lines: where a paragraph starts -> its number, or "Bullet". marks: in no order.
(struct heard (text lines marks))
;; what: comment, change or note. words: what is said of it.
(struct mark (from to what words))

(define (what-is-heard document)
  (define all (property-set->list (document-properties document)))
  (define lines
    (for/fold ([lines (hasheqv)]) ([n (in-list (paragraph-numbers document))] #:unless (string=? (second n) ""))
      (hash-set lines (paragraph-start document (breaks-of document (first n))) (if (regexp-match? #px"[[:alnum:]]" (second n)) (second n) "Bullet"))))
  (heard (document-text document) lines (append (comments document) (changes all) (notes-in document all))))

(define (comments document)
  (define all (comments-of document))
  (for/list ([c (in-list all)] #:unless (comment-parent c))
    (define answers (sub1 (length (thread-of all c))))
    (mark (comment-from c) (comment-to c) 'comment
          (string-append "Comment by " (or (comment-author c) "somebody") ": " (comment-words c) (if (zero? answers) "" (format ", ~a" (counted answers "reply" "replies")))))))
(define (changes all)
  (for/list ([p (in-list all)] #:when (memq (third p) '(inserted deleted)))
    (mark (first p) (second p) 'change (string-append (if (eq? (third p) 'inserted) "Inserted by " "Deleted by ") (or (first (fourth p)) "somebody")))))
(define (notes-in document all)
  (define numbers (note-numbers document))
  (for/list ([p (in-list all)] #:when (and (eq? (third p) 'word-object) (memq (first (fourth p)) '(footnote endnote))))
    (mark (first p) (second p) 'note
          (string-append (if (eq? (first (fourth p)) 'footnote) "Footnote " "Endnote ") (hash-ref numbers (first p) "") ": " (second (third (fourth p)))))))

;; its: what what-is-heard gave, or #f. #f when that is not of this text.
(define (heard-at its document place before)
  (define text (document-text document))
  (cond
    [(not (and its (eq? (heard-text its) text))) #f]
    [else
     (define (line-of at) (rope-offset->line text at))
     (define line (line-of place))
     (define new-line? (not (and before (= (line-of before) line))))
     (define-values (start end) (values (rope-line->offset text line) (if (< (add1 line) (rope-line-count text)) (sub1 (rope-line->offset text (add1 line))) (rope-length text))))
     (define (in? m at) (and (<= (mark-from m) at) (< at (mark-to m))))
     (define-values (here others)
       (partition (lambda (m) (in? m place)) (filter (lambda (m) (and (<= (mark-from m) end) (> (mark-to m) start))) (heard-marks its))))
     (define entered (if new-line? here (filter (lambda (m) (not (in? m before))) here)))
     (define (count what one many) (let ([n (count-of others what)]) (if (zero? n) '() (list (counted n one many)))))
     (string-join (append (if new-line?
                              (append (let ([is (hash-ref (heard-lines its) start #f)]) (if is (list is) '()))
                                      (count 'comment "comment" "comments") (count 'change "tracked change" "tracked changes") (count 'note "note" "notes"))
                              '())
                          (map mark-words entered))
                  ". ")]))
(define (count-of marks what) (for/sum ([m (in-list marks)]) (if (eq? (mark-what m) what) 1 0)))
(define (counted n one many) (format "~a ~a" n (if (= n 1) one many)))
