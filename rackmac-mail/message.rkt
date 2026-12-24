#lang racket/base
;; What a message is, whichever kind of file it was in.
(require racket/string)
(provide (struct-out mail) (struct-out attachment) make-mail clean)

;; from, to and how: where its content is. In an .eml file a place in it and its encoding; in Outlook's the number of an entry, with how 'stream or 'message.
(struct mail (headers bodies attachments missing) #:transparent)
(struct attachment (name type size inline? from to how) #:transparent)

(define most-text 4000000)         ; characters, of all bodies
(define (make-mail headers bodies attachments missing)
  (define-values (kept cut?)
    (for/fold ([kept '()] [left most-text] #:result (values (reverse kept) (< left 0))) ([b (in-list bodies)] #:break (< left 0))
      (define long (string-length (cdr b)))
      (values (cons (if (> long left) (cons (car b) (substring (cdr b) 0 left)) b) kept) (- left long))))
  (mail headers kept attachments (append (if cut? '("The message is very long. Only its beginning is shown.") '()) missing)))

;; In one line, and without what changes the direction or cannot be seen: with it an address can be made to look like another.
(define (clean s)
  (define seen
    (for*/list ([c (in-string s)] [kind (in-value (char-general-category c))] #:unless (eq? kind 'cf))
      (if (memq kind '(cc zl zp zs)) #\space c)))
  (string-trim (regexp-replace* #rx"  +" (list->string seen) " ")))
