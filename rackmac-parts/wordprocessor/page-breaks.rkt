#lang rackmac/part
;; Where a page starts in a .docx document. Rally's text has 'page-break-before on the break that ends a paragraph for it. The file has it in other ways: a paragraph
;; says it of itself ('word-page-before), a page break stands in the text as a letter, or a section ends that the next one follows on a new page. So it is never
;; said by hand, but follows from these: for all of a document when it is read, and after a change for the lines round what changed.
;;
;; A page starts between two lines only. A page break with words at both sides of it in one line is shown and starts none (rally #611).
(require racket/list rackmac/text)
(provide with-page-starts with-its-page-starts page-starts-at-break? new-page?)

(define (with-its-page-starts document)
  (define-values (sets _removals) (corrections document 0 (rope-length (document-text document))))
  (if (null? sets) document (let-values ([(new _back) (change-apply (text-change document '() #:set sets) document)]) new)))

(define (with-page-starts document change)
  (define-values (new _back) (change-apply change document))
  (define edits (document-change-edits change))
  ;; the places of a change are those of the text before it: how much further on one is in the text after it, by the edits that count
  (define (further counts?) (for/sum ([e (in-list edits)] #:when (counts? e)) (- (string-length (third e)) (- (second e) (first e)))))
  (for/fold ([change change]) ([place (in-list (few (change-places change)))])
    (define-values (from to) (values (car place) (cdr place)))
    (define-values (sets removals)
      (corrections new (max 0 (+ from (further (lambda (e) (< (first e) from))))) (+ to (further (lambda (e) (<= (first e) to))))))
    (document-change-with change #:set sets #:remove removals)))
;; Looking through a long stretch once takes less than looking at hundreds of places in it.
(define (few places) (if (> (length places) 20) (list (cons (apply min (map car places)) (apply max (map cdr places)))) places))

;; What to set and to take away in the lines that from..to is in, and the one above and the one below them.
(define (corrections document from to)
  (define text (document-text document))
  (define properties (document-properties document))
  (define lines (rope-line-count text))
  (define-values (top bottom) (values (max 1 (sub1 (rope-offset->line text from))) (add1 (rope-offset->line text to))))
  ;; only these can start one, or say now that they do; the line above can make the first one start one
  (define candidates
    (remove-duplicates
     (for*/list ([p (in-list (property-set-in properties (rope-line->offset text (max 1 (sub1 top))) (min (rope-length text) (add1 (rope-line-end text (min lines bottom))))))]
                 #:when (memq (third p) '(word-break word-section word-page-before page-break-before))
                 #:unless (and (eq? (third p) 'word-break) (not (eq? (fourth p) 'page)))
                 [line (in-range (rope-offset->line text (first p)) (+ 2 (rope-offset->line text (max (first p) (sub1 (second p))))))]
                 #:when (<= top line (min bottom lines)))
       line)))
  (for/fold ([sets '()] [removals '()]) ([line (in-list candidates)])
    (define at (rope-line-end text line))
    (define said (if (< at (rope-length text)) (property-set-at properties at) (hash)))
    (define starts? (and (< at (rope-length text)) (starts-page? text properties line)))
    (cond [(eq? starts? (hash-ref said 'page-break-before #f)) (values sets removals)]
          [starts? (values (cons (list at (add1 at) 'page-break-before #t) sets) removals)]
          [(< at (rope-length text)) (values sets (cons (list at (add1 at) 'page-break-before) removals))]
          [else (values sets removals)])))

;; Whether a page starts right at the page break or the section break at this place: with its line, when nothing but breaks is before it there, or with the line below, when
;; nothing but breaks is behind it.
(define (page-starts-at-break? document at)
  (define text (document-text document))
  (define properties (document-properties document))
  (define line (rope-offset->line text at))
  (define (only-breaks? from to) (for/and ([c (in-string (rope-ref-string text from to))]) (char=? c #\page)))
  (define (starts? line)
    (and (<= 1 line (rope-line-count text))
         (let ([end (rope-line-end text line)]) (and (< end (rope-length text)) (hash-ref (property-set-at properties end) 'page-break-before #f)))))
  (or (and (only-breaks? (rope-line->offset text line) at) (starts? line))
      (and (only-breaks? at (rope-line-end text line)) (starts? (add1 line)))))

;; Whether a section that begins so begins on a new page.
(define (new-page? how) (memq how '(next-page even-page odd-page)))
(define (starts-page? text properties line)
  (define-values (start end) (values (rope-line->offset text line) (rope-line-end text line)))
  (define (said place key) (and (< -1 place (rope-length text)) (hash-ref (property-set-at properties place) key #f)))
  (define (break-at? place) (eq? (said place 'word-break) 'page))
  (define (in-table? place) (and (said place 'ends) #t))
  (define next-end (and (< line (rope-line-count text)) (rope-line-end text (add1 line))))
  (define above (sub1 start))      ; the break of the line above
  (and (not (in-table? end))
       (or (and (said end 'word-page-before) (not (eq? (said above 'word-break) 'line)))
           (and (new-page? (said above 'word-section)) #t)
           ;; the empty paragraph that a section ends with stands for a table after it, which cannot start a page (rally #521)
           (and (= start end) (new-page? (said end 'word-section)) next-end (in-table? next-end))
           ;; a page break alone in its line is the last thing on its page, but before a table, which cannot start one
           (and (< start end) (break-at? start) (or (> end (add1 start)) (and next-end (in-table? next-end))))
           (and (> above 0) (break-at? (sub1 above)) (not (in-table? above))))))
