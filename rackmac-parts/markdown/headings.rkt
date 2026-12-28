#lang rackmac/part
;; Renaming a heading of a note with the links that lead to it (rackmac #767). Which words are the heading's is said here; the links are found and changed by the window (heading-links.rkt).
(require racket/list racket/string rackmac/markdown rackmac/shell rackmac/text "editing.rkt")
(provide add-headings!)

(define (title-of h) (string-trim (inlines->text (md:block-inlines h))))
;; The heading of the row that was chosen in the outline, or else the one the caret is under; #f above the first.
(define (heading-of ctx)
  (define chosen (context-focus ctx))
  (define-values (caret _to) (selected ctx))
  (define at (if (outline-entry? chosen) (outline-entry-position chosen) caret))
  (define doc (tree-in ctx))
  ;; one in a quote or a list has nothing under it, as in the outline
  (define outermost (filter md:heading? (md:document-children doc)))
  (for/last ([h (in-list (document-headings doc))] #:when (and (<= (md:block-start h) at) (or (memq h outermost) (<= at (md:block-end h))))) h))
;; Where its words are, without the marks round them and a word such as TODO at their start.
(define (words-place text h)
  (define pieces (md:heading-segments h))
  (define start (md:segment-source-start (first pieces)))
  (define end (let ([s (last pieces)]) (+ (md:segment-source-start s) (md:segment-source-length s))))
  (define key (md:heading-keyword h))
  (values (if key (+ start (cdar (regexp-match-positions (pregexp (string-append "^" (regexp-quote key) "\\s*")) (substring text start end)))) start) end))
(define (words-now ctx)
  (define h (and (in-writable-note? ctx) (heading-of ctx)))
  (and h (let*-values ([(text) (rope->string (text-in ctx))] [(from to) (words-place text h)]) (string-normalize-spaces (substring text from to)))))

(define (rename! ctx words)
  (define h (heading-of ctx))
  (unless h (error "There is no heading here."))
  (define new (string-normalize-spaces words))
  (define text (rope->string (text-in ctx)))
  (define-values (from to) (words-place text h))
  ;; what it says once it is there: the words may have marks
  (define then
    (findf (lambda (n) (= (md:block-start n) (md:block-start h)))
           (document-headings (parsed-text (string->rope (string-append (substring text 0 from) new (substring text to)))))))
  (when (or (string=? new "") (not then) (string=? (title-of then) "")) (error "A heading needs words."))
  (define-values (old-title title) (values (title-of h) (title-of then)))
  (define others (remq h (document-headings (tree-in ctx))))
  (define (has? hs s) (ormap (lambda (o) (string=? (slug (title-of o)) (slug s))) hs))
  (define edits (list (list from to new)))
  ;; a link leads to the first heading with its words
  (if (or (string=? (slug old-title) (slug title)) (has? (filter (lambda (o) (< (md:block-start o) (md:block-start h))) others) old-title))
      (change! ctx edits #:label "Rename Heading")
      (void (run-named-command 'change-heading ctx edits old-title title (and (has? others title) #t)))))

(define (add-headings!)
  (register! 'command 'rename-heading
             (make-command 'rename-heading rename! #:title "Rename Headin&g\u2026" #:help "Gives the heading that the caret is under other words, and changes the links to it."
                           #:applies in-writable-note? #:repeatable? #f
                           #:arguments (list (make-argument 'words string-type #:prompt "New words for the heading" #:default words-now)))
             #:scope here)
  (register! 'menu-item 'rename-heading (menu-item 'rename-heading 'format 25 90) #:scope here))
