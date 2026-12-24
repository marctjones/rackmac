#lang rackmac/part
;; Links in a Word document: put on words, given another address, and taken off.
(require racket/list rackmac/documents rackmac/shell rackmac/text "format.rkt" "tracked.rkt" "typing.rkt")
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
  (define settings (for*/list ([s (in-list places)] [p (in-list (cons (cons 'link address) look))]) (list (car s) (cdr s) (car p) (cdr p))))
  (if (tracking? document) (put-again! ctx "Link" places settings '()) (commit! ctx "Link" settings '())))

(define (remove-links! ctx)
  (define document (context-value ctx))
  (define links (links-at document (context-selection ctx)))
  (when (null? links) (error "There is no link here."))
  (define places (append* (for/list ([l (in-list links)]) (words-in document (first l) (second l)))))
  (when (or (null? places) (for/or ([s (in-list places)]) (fixed? document (car s) (cdr s)))) (error "That part of the document cannot be changed here."))
  (define removals (for*/list ([s (in-list places)] [key (in-list '(link underline word-color))]) (list (car s) (cdr s) key)))
  (if (tracking? document) (put-again! ctx "Remove Link" places '() removals) (commit! ctx "Remove Link" '() removals)))

;; A link is no formatting, and Word's file has no change of one. So while changes are tracked the words are deleted and stand after that once more, with
;; the link or without it, as Word does it. settings, removals: of the words where they stand.
(define (put-again! ctx label places settings removals)
  (define document (context-value ctx))
  (define-values (text state) (values (document-text document) (stamp ctx)))
  (define edits (for/list ([s (in-list places)]) (list (cdr s) (cdr s) (rope-ref-string text (car s) (cdr s)))))
  (when (for/or ([e (in-list edits)]) (regexp-match? #rx"[\n\uFFFC]" (third e))) (error "A link on a picture, a note or two lines cannot be tracked. Turn off Track Changes to do this."))
  ;; where a place of the words comes to be: what is deleted, and what is put in
  (define (old at) (+ at (for/sum ([e (in-list edits)] #:when (< (first e) at)) (string-length (third e)))))
  (define (new s at) (+ (old (car s)) (- (cdr s) (car s)) (- at (car s))))
  (define (put-in what) (for/list ([w (in-list what)]) (let ([s (findf (lambda (s) (<= (car s) (first w) (sub1 (cdr s)))) places)]) (list* (new s (first w)) (new s (second w)) (cddr w)))))
  (define looks
    (for*/list ([s (in-list places)] [p (in-list (property-set-in (document-properties document) (car s) (cdr s)))] #:when (memq (third p) (cons 'heading letters)))
      (list (max (car s) (first p)) (min (cdr s) (second p)) (third p) (fourth p))))
  (define taken (put-in (append removals (for*/list ([s (in-list places)] [key (in-list (list* 'link 'word-was 'word-restored letters))]) (list (car s) (cdr s) key)))))
  (define left (filter (lambda (l) (not (memq (third l) (map third removals)))) looks))
  (define marks (append* (for/list ([s (in-list places)]) (list (list (old (car s)) (+ (old (car s)) (- (cdr s) (car s))) 'deleted state) (list (new s (car s)) (new s (cdr s)) 'inserted state)))))
  (commit-structure! ctx label (text-change document edits #:set (append (put-in (append left settings)) marks) #:remove taken)))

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
