#lang rackmac/part
;; Links in a Word document: put on words, given another address, and taken off.
(require racket/list rackmac/documents rackmac/shell rackmac/text "format.rkt" "typing.rkt")
(provide add-link-commands!)

(define (add-link-commands! here)
  (add-command! here 'word-link "Lin&k\u2026" "Makes the selected words a link, or gives the link here another address." put-link! "Mod+K" 60 10
                #:arguments (list (make-argument 'address string-type #:prompt "Address of a web page or an email address" #:default address-here)))
  (add-command! here 'word-remove-link "Remo&ve Link" "Makes the link here ordinary words again." remove-links! #f 60 20))

;; Word's own look of a link.
(define look '((underline . #t) (word-color . "#0563c1")))

;; The links that the selection has something of or the caret is at, as (list from to address).
(define (links-at document selection)
  (define-values (from to) (values (first selection) (second selection)))
  (define end (rope-length (document-text document)))
  (for/list ([p (in-list (property-set-in (document-properties document) (max 0 (if (= from to) (sub1 from) from)) (min end (if (= from to) (add1 to) to))))]
             #:when (eq? (third p) 'link))
    (list (first p) (second p) (fourth p))))
(define (address-here ctx)
  (define links (links-at (context-value ctx) (context-selection ctx)))
  (and (pair? links) (third (first links))))

(define (put-link! ctx typed)
  (define document (context-value ctx))
  (define address (whole-address typed))
  (define links (links-at document (context-selection ctx)))
  (define-values (from to)
    (let-values ([(from to) (chosen-words document (context-selection ctx))] [(chosen?) (< (first (context-selection ctx)) (second (context-selection ctx)))])
      (if (and (not chosen?) (pair? links)) (values (first (first links)) (second (first links))) (values from to))))
  (define places (words-in document from to))
  (when (null? places) (error (if (< from to) "That part of the document cannot be changed here." "Select the words that are to be a link first.")))
  (when (for/or ([s (in-list places)]) (fixed? document (car s) (cdr s))) (error "A link cannot be put on a field, or on words with a tracked change."))
  (commit! ctx "Link" (for*/list ([s (in-list places)] [p (in-list (cons (cons 'link address) look))]) (list (car s) (cdr s) (car p) (cdr p))) '()))

(define (remove-links! ctx)
  (define document (context-value ctx))
  (define links (links-at document (context-selection ctx)))
  (when (null? links) (error "There is no link here."))
  (define places (append* (for/list ([l (in-list links)]) (words-in document (first l) (second l)))))
  (when (or (null? places) (for/or ([s (in-list places)]) (fixed? document (car s) (cdr s)))) (error "That part of the document cannot be changed here."))
  (commit! ctx "Remove Link" '() (for*/list ([s (in-list places)] [key (in-list '(link underline word-color))]) (list (car s) (cdr s) key))))

(define (fixed? document from to)
  (for/or ([p (in-list (property-set-in (document-properties document) from to))]) (and (memq (third p) '(word-field inserted deleted)) #t)))

;; What is typed without its beginning gets the usual one.
(define (whole-address typed)
  (define s (regexp-replace* #px"^\\s+|\\s+$" typed ""))
  (string->immutable-string
   (cond [(string=? s "") (error "A link needs an address.")]
         [(regexp-match? #px"\\s" s) (error "An address has no spaces in it.")]
         [(regexp-match? #px"^(#|[A-Za-z][A-Za-z0-9+.-]*:)" s) s]
         [(regexp-match? #px"^[^/@]+@[^/@]+$" s) (string-append "mailto:" s)]
         [else (string-append "https://" s)])))
