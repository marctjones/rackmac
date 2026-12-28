#lang rackmac/part
;; Paste in a .docx document of what has formatting: from this program, or from another one with Paste with Formatting (rackmac #1012).
;;
;; The words come in as typed ones do (typing.rkt): with the look of what is there, tracked where changes are. On top of that they keep what somebody gave them by hand, such as
;; bold or a link, and whole paragraphs keep their style, their list and their alignment. Fonts and sizes are those of the place, as with Merge Formatting in Word.
(require racket/list racket/string rackmac/docx rackmac/shell rackmac/text "format.rkt" "paragraphs.rkt" "tracked.rkt" "typing.rkt")
(provide add-paste!)

(define (add-paste! here)
  (register! 'command 'wordprocessor-paste
             (make-command 'wordprocessor-paste paste! #:title "Paste Words with Their Formatting" #:repeatable? #f
                           #:help "Puts words where the caret is, with the formatting that they had where they were copied."
                           #:arguments (list (make-argument 'document value-type) (make-argument 'from number-type) (make-argument 'to number-type)) #:applies context-selection)
             #:scope here)
  (register! 'styled-paste 'wordprocessor 'wordprocessor-paste #:scope here)
  (register! 'menu-item 'paste-with-formatting (menu-item 'paste-with-formatting 'edit 20 15) #:scope here))

(define kept-letters '(bold italic underline strike word-color word-highlight word-caps word-position))
(define link-look '((underline . #t) (word-color . "#0563c1")))

(define (at document place) (property-set-at (document-properties document) place))

;; What of a document is pasted. string: as a .docx file can have it, the cells of a table with tabs between them. letters: (list from to key value) in it.
;; paragraphs: (list end look) for each of its paragraphs, by its break in the string; the last may have none, and ends the string. look: a hash with some of
;;   style       its name
;;   item        (list kind list level): 'bullet or 'number, a name for the list, and from 0
;;   align       as Rally has it
(struct piece (string letters paragraphs same-file?))

(define (piece-of source from to same-file?)
  (define text (document-text source))
  (define said (sort (property-set-in (document-properties source) from to) < #:key first))
  (define file (file-of* source))
  (define looks (if file (style-looks file) '()))
  (define words (rope-ref-string text from to))
  (define size (string-length words))
  ;; each character as what stands for it, and where that is
  ;; what a tracked change has deleted is left out, unless there is nothing else
  (define struck (filter (lambda (p) (eq? (third p) 'deleted)) said))
  (define (struck? i) (for/or ([p (in-list struck)]) (and (<= (first p) i) (< i (second p)))))
  (define all-struck? (and (pair? struck) (for/and ([i (in-range from to)]) (struck? i))))
  (define shown
    (for/list ([c (in-string words)] [i (in-naturals from)])
      (cond [(and (pair? struck) (not all-struck?) (struck? i)) ""]
            [(char=? c #\newline)
             (case (hash-ref (at source i) 'ends #f)
               [(cell) (if (and (< (add1 i) to) (memq (hash-ref (at source (add1 i)) 'ends #f) '(row table))) "" "\t")]
               [(cell-paragraph) " "]
               [(table) ""]
               [else "\n"])]
            [(regexp-match? #px"[\u0000-\u0008\u000b-\u001f\uFFFC\uFFFE\uFFFF]" (string c)) ""]
            [else (string c)])))
  (define places (let ([v (make-vector (add1 size) 0)]) (for/fold ([n 0] #:result (begin (vector-set! v size n) v)) ([s (in-list shown)] [i (in-naturals)]) (vector-set! v i n) (+ n (string-length s)))))
  (define (place i) (vector-ref places (- (max from (min to i)) from)))
  (define all (string-append* shown))
  ;; the look of a paragraph, whose break is at end
  (define (style-at end) (and end (let ([id (hash-ref (at source end) 'word-style #f)]) (or (findf (lambda (l) (equal? (first l) id)) looks) (and (pair? looks) (first looks))))))
  (define (paragraph-look end)
    (define its (at source end))
    (define style (style-at end))
    (define number (hash-ref its 'word-number #f))
    (define level (hash-ref its 'list-level #f))
    (define heading (and (not file) (hash-ref (at source (max from (sub1 end))) 'heading #f)))
    (define align (hash-ref its 'align #f))
    (for/hash ([p (in-list (list (cons 'style (cond [style (second style)] [heading (format "heading ~a" heading)] [else "normal"]))
                                 (cons 'item (cond [(and number file) (list (list-kind file (first number) (second number)) (first number) (second number))]
                                                   [(and level (not file)) (list (if (memq (hash-ref its 'list-marker 'bullet) '(bullet none)) 'bullet 'number) "pasted" (max 0 (min 8 (sub1 level))))]
                                                   [else #f]))
                                 (cons 'align (and (memq align '(center end justify)) (not (equal? align (and style (in-pairs (fourth style) 'align)))) align))))]
               #:when (cdr p))
      (values (car p) (cdr p))))
  ;; what the style says of letters is the style's, and comes with that
  (define (styles-own? key value i) (let ([style (style-at (paragraph-end source i))]) (and style (equal? value (in-pairs (fifth style) key)))))
  (define link? (lambda (value) (and (string? value) (or same-file? (regexp-match? #px"^(?i:https?://|mailto:)" value)))))
  (define letters
    (append*
     (for/list ([p (in-list said)])
       (define-values (a b key value) (values (place (first p)) (place (second p)) (third p) (fourth p)))
       (cond [(= a b) '()]
             [(eq? key 'link) (if (link? value) (cons (list a b 'link value) (for/list ([l (in-list link-look)]) (list a b (car l) (cdr l)))) '())]
             [(and (memq key kept-letters) (not (styles-own? key value (max from (first p)))) (not (of-a-lost-link? said p link?))) (list (list a b key value))]
             [else '()]))))
  (define paragraphs
    (for/list ([i (in-range from to)] [s (in-list shown)] #:when (string=? s "\n") #:unless (eq? (hash-ref (at source i) 'word-break #f) 'line))
      (list (place i) (paragraph-look i))))
  ;; the last one, when all to its end is there
  (define last-end (and (not (regexp-match? #rx"\n$" words)) (paragraph-end source to)))
  (piece all letters (if (and last-end (= last-end to) (whole-start? text from to)) (append paragraphs (list (list (string-length all) (paragraph-look to)))) paragraphs) same-file?))
;; Whether the last paragraph of from..to begins in it.
(define (whole-start? text from to) (>= (rope-line->offset text (rope-offset->line text to)) from))
(define (in-pairs pairs key) (let ([p (assq key pairs)]) (and p (cdr p))))
;; The colour and the line of a link that is not kept go with it.
(define (of-a-lost-link? said p link?)
  (and (memq (third p) '(underline word-color)) (equal? (fourth p) (in-pairs link-look (third p)))
       (for/or ([l (in-list said)]) (and (eq? (third l) 'link) (not (link? (fourth l))) (<= (first l) (first p)) (>= (second l) (second p))))))

(define (paste! ctx source from to)
  (define document (context-value ctx))
  (define-values (start end) (let ([s (context-selection ctx)]) (values (first s) (second s))))
  (define its (piece-of source from to (eq? (file-of* source) (file-of document))))
  (define string (string->immutable-string (piece-string its)))
  (unless (string=? string "")
    (define made (allowed-change (text-change document (list (list start end string))) (hasheq 'author (author ctx)) document))
    (define place (and made (place-of string (document-change-edits made))))
    (unless place (error "That part of the document cannot be changed here."))
    (when (tracking? document) (need-record! document))
    (commit-structure! ctx "Paste" (with-its-look document made place its start end))))
;; Where the words are in the text that these edits give, or #f: a tracked change can put them after what it strikes, and one below the last paragraph ends it.
(define (place-of string edits)
  (for/fold ([shift 0] [place #f] #:result place) ([e (in-list edits)] #:unless place)
    (values (+ shift (- (string-length (third e)) (- (second e) (first e)))) (and (string-prefix? (third e) string) (+ (first e) shift)))))

;; The change and what the words say of themselves. from, to: what they take the place of.
(define (with-its-look document change place its from to)
  (define string (piece-string its))
  (define (after change) (let-values ([(new _back) (change-apply change document)]) new))
  (define lettered
    (document-change-with change #:set (for*/list ([l (in-list (piece-letters its))] [w (in-list (without-breaks string (first l) (second l)))]) (list (+ place (car w)) (+ place (cdr w)) (third l) (fourth l)))))
  (define text (document-text document))
  (define line-begins? (= from (rope-line->offset text (rope-offset->line text from))))
  (define all-of-paragraph? (and line-begins? (eqv? (paragraph-end document from) (paragraph-end document to)) (eqv? (paragraph-end document to) to)))
  (define ends        ; those of the paragraphs that are whole here, too
    (for/list ([p (in-list (piece-paragraphs its))] [i (in-naturals)]
               #:when (and (or (> i 0) line-begins?) (or (< (first p) (string-length string)) all-of-paragraph?)))
      (cons (+ place (first p)) (second p))))
  ;; one property after another, each for all paragraphs, since the document is made anew for each
  (define (for-all change what)
    (define now (after change))
    (define-values (sets removals)
      (for/fold ([sets '()] [removals '()]) ([e (in-list ends)] #:when (changeable? now (car e)))
        (define-values (s r) (what now (car e) (cdr e)))
        (values (append s sets) (append r removals))))
    (document-change-with change #:set sets #:remove removals))
  (define with-styles
    (for-all lettered (lambda (now end look) (let ([style (style-of-name now (hash-ref look 'style))]) (if style (with-style now end style) (values '() '()))))))
  (define file (file-of document))
  (define names (make-hash))          ; a list there -> the one here
  (define next (new-list-number document))
  (define (list-here kind id)
    (hash-ref! names id (lambda () (cond [(piece-same-file? its) id] [(eq? kind 'number) (begin0 (list-name next) (set! next (add1 next)))] [else (bullets-of file)]))))
  (define with-items
    (for-all with-styles (lambda (now end look)
                           (define item (hash-ref look 'item #f))
                           (if item (as-item now end (list-look file (list-here (first item) (second item)) (third item))) (values '() '())))))
  (for-all with-items (lambda (now end look)
                        (define align (hash-ref look 'align #f))
                        (values (if align (for/list ([at (in-list (breaks-of now end))]) (list at (add1 at) 'align align)) '()) '()))))
(define (without-breaks string from to)
  (for/list ([m (in-list (regexp-match-positions* #rx"[^\n]+" string from to))]) m))
;; The file that a document came from, or #f for one that was made of what another program copied, or of a note.
(define (file-of* document) (let ([size (rope-length (document-text document))]) (and (> size 0) (hash-ref (at document (sub1 size)) 'word-file #f))))
