#lang rackmac/part
;; Styles and lists of a .docx document: the commands that give a paragraph one, and the numbers that show. What a style or a list looks like is
;; in the document's file, or in rackmac-docx/looks.rkt when the file has it not. On the screen a paragraph gets all that at once, as
;; properties; into the file goes only the name of the style or the list.
(require racket/list racket/string rackmac/docx rackmac/editor rackmac/shell rackmac/text "format.rkt" "look.rkt" "tracked.rkt" "typing.rkt")
(provide add-paragraph-commands! wordprocessor-numbers paragraph-back file-of style-of-name with-style as-item new-list-number list-name item-at item-moved paragraph-start)

(define (add-paragraph-commands! here)
  (define (add! name title help run keys group order) (add-command! here name title help run keys group order #:margins? #t))
  (define (style name title order keys)
    (add! (string->symbol (string-append "wordprocessor-" (string-replace (string-downcase name) " " "-"))) title
          (string-append (if (string=? name "normal") "Makes the selected paragraphs ordinary text." (format "Makes the selected paragraphs a ~a." (if (string=? name "title") "title" (string-append "heading of level " (last (string-split name))))))) (restyle name) keys 30 order))
  (style "normal" "&Normal Text" 10 "Mod+Alt+0")
  (style "title" "&Title" 20 #f)
  (style "heading 1" "Heading &1" 30 "Mod+Alt+1")
  (style "heading 2" "Heading &2" 40 "Mod+Alt+2")
  (style "heading 3" "Heading &3" 50 "Mod+Alt+3")
  (style "heading 4" "Heading &4" 60 "Mod+Alt+4")
  (style "heading 5" "Heading &5" 70 "Mod+Alt+5")
  (style "heading 6" "Heading &6" 80 "Mod+Alt+6")
  (add! 'wordprocessor-bullets "Bulleted &List" "Makes the selected paragraphs a list with bullets, or ordinary ones again." (toggle-list 'bullet) "Mod+Shift+8" 40 10)
  (add! 'wordprocessor-numbering "Num&bered List" "Numbers the selected paragraphs, or no longer." (toggle-list 'number) "Mod+Shift+7" 40 20)
  (add! 'wordprocessor-list-in "Inc&rease List Level" "Moves the selected items of a list one level in." (change-level 1) "Mod+]" 40 30)
  (add! 'wordprocessor-list-out "D&ecrease List Level" "Moves the selected items of a list one level out." (change-level -1) "Mod+[" 40 40)
  (add! 'wordprocessor-space-before "Space Be&fore" "Puts a line's space before the selected paragraphs, or takes it away." (toggle-space 'space-before "Space Before") #f 50 10)
  (add! 'wordprocessor-space-after "Space Aft&er" "Puts a line's space after the selected paragraphs, or takes it away." (toggle-space 'space-after "Space After") #f 50 20)
  (register! 'toolbar-item 'wordprocessor-bullets (toolbar-item 'wordprocessor-bullets 'text-bullet-list 30 30) #:scope here)
  (register! 'toolbar-item 'wordprocessor-numbering (toolbar-item 'wordprocessor-numbering 'text-number-list 30 35) #:scope here))

(define (said document at) (property-set-at (document-properties document) at))
(define (file-of document) (hash-ref (said document (sub1 (rope-length (document-text document)))) 'word-file))

;; Changes the paragraphs of the selection. change: (document end) -> sets and removals, each a list.
(define (change-paragraphs! ctx label ends change)
  (define document (document-at ctx))
  (when (null? ends) (error "That part of the document cannot be changed here."))
  (define-values (sets removals)
    (for/fold ([sets '()] [removals '()]) ([end (in-list ends)])
      (define-values (s r) (change document end))
      (values (append s sets) (append r removals))))
  (commit! ctx label sets removals))
(define (chosen ctx) (ends-in (document-at ctx) (selection-at ctx)))

;; What makes these properties of one place into others: those of `keys` alone. A value of #f stands for none.
(define (place-changes document at keys wanted)
  (define now (said document at))
  (for/fold ([sets '()] [removals '()]) ([k (in-list keys)])
    (define v (wanted k (hash-ref now k #f)))
    (cond [(equal? v (hash-ref now k #f)) (values sets removals)]
          [v (values (cons (list at (add1 at) k v) sets) removals)]
          [else (values sets (cons (list at (add1 at) k) removals))])))
(define (in-list-of pairs key) (let ([p (assoc key pairs)]) (and p (cdr p))))

;; ---- styles -----------------------------------------------------------------------------------------

;; What a paragraph says of pages. A tracked change does not record it, so what the style gave goes back with the style.
(define page-keys '(keep-with-next keep-together word-page-before))
(define paragraph-keys '(keep-with-next keep-together word-page-before align indent-start indent-end indent-first space-before space-after list-level word-number word-shading word-borders word-line-spacing word-tabs))
(define (style-named looks id) (or (findf (lambda (l) (equal? (first l) id)) looks) (first looks)))

;; What the old style gave becomes what the new one gives. What differs from the old style was given by hand, and stays.
(define ((restyle name) ctx)
  (define new (style-of-name (document-at ctx) name))
  (unless new (error (if (string=? name "title") "This document has no look for a title." "This document has no look for a heading like that.")))
  (change-paragraphs! ctx (string-titlecase name) (chosen ctx) (lambda (document end) (with-style document end new))))
(define (style-of-name document name)      ; or #f
  (define looks (style-looks (file-of document)))
  (if (string=? name "normal") (first looks) (findf (lambda (l) (string-ci=? (second l) name)) looks)))
(define (with-style document end new)
  (define old (style-named (style-looks (file-of document)) (hash-ref (said document end) 'word-style #f)))
  (define (same? key a b) (if (eq? key 'word-number) (equal? (and a (take a 2)) (and b (take b 2))) (equal? a b)))
  (define (instead key now) (if (same? key now (in-list-of (fourth old) key)) (in-list-of (fourth new) key) now))
  (styled document end old new instead (lambda (_key) '())))

;; The paragraph with another style. instead: a key of the paragraph's and its value -> the value it gets. kept: a key of letters -> where they stay as they
;; are, (from . to) each.
(define (styled document end old new instead kept)
  (define (at-break key now)
    (cond [(eq? key 'word-style) (first new)]
          [(memq key '(word-outline word-next)) (in-list-of (fourth new) key)]
          [(memq key letters) (if (equal? now (in-list-of (fourth old) key)) (in-list-of (fourth new) key) now)]
          [else (instead key now)]))
  (define breaks (breaks-of document end))
  (define-values (sets removals)
    (for/fold ([sets '()] [removals '()]) ([at (in-list breaks)])
      ;; some things are said of the first line or the last one alone
      (define elsewhere (append (if (= at (first breaks)) '() of-first-line) (if (= at end) '() '(space-after))))
      (define-values (s r) (place-changes document at (filter (lambda (k) (not (memq k elsewhere))) (append '(word-style word-outline word-next) paragraph-keys letters)) at-break))
      (values (append s sets) (append r removals))))
  (define from (paragraph-start document breaks))
  (for/fold ([sets sets] [removals removals]) ([key (in-list (cons 'heading letters))])
    (define-values (was is) (if (eq? key 'heading) (values #f (third new)) (values (in-list-of (fifth old) key) (in-list-of (fifth new) key))))
    (define places
      (cond [(eq? key 'heading) (if (< from end) (list (cons from end)) '())]
            [(equal? was is) '()]
            [else (append* (for/list ([p (in-list (stretches-with document key was from end))]) (outside (car p) (cdr p) (kept key))))]))
    (cond [is (values (append (for/list ([p (in-list places)]) (list (car p) (cdr p) key is)) sets) removals)]
          [else (values sets (append (for/list ([p (in-list places)]) (list (car p) (cdr p) key)) removals))])))

;; The paragraph as its tracked change says that it was. -> what to set, what to take away, and what a value of its letters that came from the style
;; becomes: key, value -> value.
(define (paragraph-back document end kept)
  (define was (third (hash-ref (said document end) 'word-paragraph-was)))
  (define file (file-of document))
  (define looks (style-looks file))
  (define id (hash-ref (said document end) 'word-style #f))
  (define old (style-named looks id))
  (define new (let ([p (assq 'word-style was)]) (if p (style-named looks (cdr p)) old)))
  (define (instead key now)
    (define p (assq key was))
    (cond [(not p) (if (and (memq key page-keys) (equal? now (in-list-of (fourth old) key))) (in-list-of (fourth new) key) now)]
          [(and (cdr p) (eq? key 'word-number)) (in-list-of (list-look file (first (cdr p)) (second (cdr p))) key)]
          [else (cdr p)]))
  (define-values (sets removals) (if (assq 'word-style was) (styled document end old new instead kept) (only-paragraph document end instead)))
  (define spacing (assq 'word-spacing was))
  (values (append (if (and spacing (cdr spacing)) (list (list end (add1 end) 'word-spacing (cdr spacing))) '()) (list (list end (add1 end) 'word-paragraph-restored #t)) sets)
          (append (if (and spacing (not (cdr spacing))) (list (list end (add1 end) 'word-spacing)) '()) (list (list end (add1 end) 'word-paragraph-was)) removals)
          (lambda (key value) (if (equal? value (in-list-of (fifth old) key)) (in-list-of (fifth new) key) value))))
(define (only-paragraph document end instead)
  (define breaks (breaks-of document end))
  (for/fold ([sets '()] [removals '()]) ([at (in-list breaks)])
    (define elsewhere (append (if (= at (first breaks)) '() of-first-line) (if (= at end) '() '(space-after))))
    (define-values (s r) (place-changes document at (filter (lambda (k) (not (memq k elsewhere))) paragraph-keys) instead))
    (values (append s sets) (append r removals))))
(define (paragraph-start document breaks)
  (define text (document-text document))
  (rope-line->offset text (rope-offset->line text (first breaks))))

;; Where in from..to a key has this value, or is not there for #f, as (from . to).
(define (stretches-with document key value from to)
  (define ranges
    (for/list ([p (in-list (sort (property-set-in (document-properties document) from to) < #:key first))] #:when (eq? (third p) key))
      (list (max from (first p)) (min to (second p)) (fourth p))))
  (if value
      (for/list ([r (in-list ranges)] #:when (equal? (third r) value)) (cons (first r) (second r)))
      (let loop ([at from] [ranges ranges])
        (define next (if (null? ranges) to (first (first ranges))))
        (append (if (< at next) (list (cons at next)) '())
                (if (null? ranges) '() (loop (second (first ranges)) (rest ranges)))))))

;; ---- the space round a paragraph ----------------------------------------------------------------------

;; 12 points or nothing. What was chosen is said in 'word-spacing too: only that is written in the file, for the space that shows also
;; depends on the paragraphs beside it.
(define ((toggle-space key label) ctx)
  (define ends (chosen ctx))
  (define (place document end) (if (eq? key 'space-before) (first (breaks-of document end)) end))
  (define on? (for/and ([end (in-list ends)]) (hash-ref (said (document-at ctx) (place (document-at ctx) end)) key #f)))
  (change-paragraphs! ctx label ends
    (lambda (document end)
      (define before (or (hash-ref (said document end) 'word-spacing #f) '(#f #f)))
      (define twips (if on? 0 240))
      (define spacing (if (eq? key 'space-before) (list twips (second before)) (list (first before) twips)))
      (define at (place document end))
      (values (append (if on? '() (list (list at (add1 at) key 16))) (list (list end (add1 end) 'word-spacing spacing)))
              (if on? (list (list at (add1 at) key)) '())))))

;; ---- lists ------------------------------------------------------------------------------------------

(define item-keys '(word-number list-level indent-start indent-first))
(define (item-at document end) (hash-ref (said document end) 'word-number #f))

;; A paragraph as an item of this list, or as none for #f. Only its first line has the label.
(define (as-item document end look)
  (define file (file-of document))
  (define usual (fourth (style-named (style-looks file) (hash-ref (said document end) 'word-style #f))))
  (for/fold ([sets '()] [removals '()]) ([at (in-list (breaks-of document end))] [i (in-naturals)])
    (define (instead key _now)
      (cond [(and (> i 0) (memq key '(list-level indent-first))) #f]
            [look (in-list-of look key)]
            [(eq? key 'word-number) #f]
            [(eq? key 'list-level) #f]
            [(in-list-of usual 'word-number) #f]
            [else (in-list-of usual key)]))
    (define-values (s r) (place-changes document at item-keys instead))
    (values (append s sets) (append r removals))))

(define ((toggle-list kind) ctx)
  (define document (document-at ctx))
  (define file (file-of document))
  (define ends (chosen ctx))
  (define (of-kind? item) (and item (eq? (list-kind file (first item) (second item)) kind)))
  (define label (if (eq? kind 'bullet) "Bulleted List" "Numbered List"))
  (cond
    [(andmap (lambda (end) (of-kind? (item-at document end))) ends)
     (change-paragraphs! ctx label ends (lambda (document end) (as-item document end #f)))]
    [else
     (define list-id (if (eq? kind 'bullet) (bullets-of file) (list-to-join document (first ends) of-kind?)))
     (define looks (for/list ([level (in-range 9)]) (list-look file list-id level)))
     (change-paragraphs! ctx label ends
       (lambda (document end)
         (define item (item-at document end))
         (as-item document end (list-ref looks (if item (second item) 0)))))]))

;; The numbered list that the paragraph above is in, which goes on; or a new one, that begins at 1.
(define (list-to-join document end of-kind?)
  (define start (paragraph-start document (breaks-of document end)))
  (define above (and (> start 0) (item-at document (sub1 start))))
  (if (of-kind? above) (first above) (list-name (new-list-number document))))
;; The first number from which on no list has one.
(define (new-list-number document)
  (add1 (for/fold ([n 0]) ([p (in-list (property-set->list (document-properties document)))] #:when (eq? (third p) 'word-number))
          (define m (regexp-match #rx"^numbers-([0-9]+)$" (first (fourth p))))
          (if m (max n (string->number (second m))) n))))
(define (list-name number) (string->immutable-string (format "numbers-~a" number)))

(define ((change-level by) ctx)
  (define document (document-at ctx))
  (define ends (filter (lambda (end) (item-at document end)) (chosen ctx)))
  (when (null? ends) (error "This is not in a list."))
  (change-paragraphs! ctx (if (> by 0) "Increase List Level" "Decrease List Level") ends
    (lambda (document end)
      (item-moved document end by))))
;; An item so many levels further in: what to set and to take away.
(define (item-moved document end by)
  (define item (item-at document end))
  (as-item document end (list-look (file-of document) (first item) (max 0 (min 8 (+ (second item) by))))))

;; ---- the numbers ------------------------------------------------------------------------------------

;; Counted anew after each change, as Word does, over all paragraphs that have a number or a bullet. How far one hangs out is among the
;; paragraph's own attributes.
(define (wordprocessor-numbers document)
  (decoration-set
   (for/list ([n (in-list (paragraph-numbers document))] #:unless (string=? (second n) ""))
     (line-decoration (paragraph-start document (breaks-of document (first n)))
                      #:prefix-style (label-style (said document (first n)))
                      #:prefix (let ([label (second n)]) (if (eq? (third n) 'nothing) label (string-append label " ")))))))
