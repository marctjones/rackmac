#lang rackmac/part
;; Where a page starts in a .docx document. Rally's text has 'page-break-before for it on the break that ends a paragraph, and 'page-break on a letter that a page
;; ends with inside a line. The file has it in other ways: a paragraph says it of itself ('word-page-before), a page break stands in the text as a letter, or a
;; section ends that the next one follows on a new page. So it is never said by hand, but follows from these: for all of a document when it is read, and after a
;; change for the lines round what changed. A table starts a page with its first row, as the first paragraph in it says.
;;
;; The first paragraph of each section but the first has the section's number, from 0, as 'section, by which it gets paper, headers and page numbers of its own (rackmac-shell/word-pages.rkt).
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
                 #:when (memq (third p) '(word-break word-section word-page-before page-break-before section))
                 #:unless (and (eq? (third p) 'word-break) (not (eq? (fourth p) 'page)))
                 [line (in-range (rope-offset->line text (first p)) (+ 2 (rope-offset->line text (max (first p) (sub1 (second p))))))]
                 #:when (<= top line (min bottom lines)))
       line)))
  (for/fold ([sets '()] [removals '()]) ([line (in-list candidates)])
    (define end (rope-line-end text line))
    (define-values (with-line without-line)
      (if (< end (rope-length text))
          (let-values ([(sets removals) (corrected properties end 'page-break-before (starts-page? text properties line) sets removals)])
            (corrected properties end 'section (section-starting text properties line) sets removals))
          (values sets removals)))
    (for/fold ([sets with-line] [removals without-line]) ([at (in-list (breaks-in text (rope-line->offset text line) end))])
      (corrected properties at 'page-break (breaks-line? text properties line at) sets removals))))
;; What this place is to have for the key, #f for nothing, added to what to set and to take away.
(define (corrected properties at key wanted sets removals)
  (cond [(equal? wanted (hash-ref (property-set-at properties at) key #f)) (values sets removals)]
        [wanted (values (cons (list at (add1 at) key wanted) sets) removals)]
        [else (values sets (cons (list at (add1 at) key) removals))]))

;; ---- inside a line ----------------------------------------------------------------------------------

(define (breaks-in text from to) (for/list ([c (in-string (rope-ref-string text from to))] [at (in-naturals from)] #:when (char=? c #\page)) at))
(define (only-breaks? text from to) (for/and ([c (in-string (rope-ref-string text from to))]) (char=? c #\page)))
(define (page-letter? properties at) (eq? (hash-ref (property-set-at properties at) 'word-break #f) 'page))
;; Whether a page ends at this letter and the line goes on at the top of the next one. One with nothing but breaks at a side of it is said with a line, its own or the
;; one below, and a cell of a table does not go on to another page.
(define (breaks-line? text properties line at)
  (define end (rope-line-end text line))
  (and (page-letter? properties at)
       (not (only-breaks? text (rope-line->offset text line) at))
       (not (only-breaks? text at end))
       (not (and (< end (rope-length text)) (hash-ref (property-set-at properties end) 'ends #f)))))

;; Whether a page starts right at the page break or the section break at this place: inside its line, with its line, when nothing but breaks is before it there, or with
;; the line below, when nothing but breaks is behind it.
(define (page-starts-at-break? document at)
  (define text (document-text document))
  (define properties (document-properties document))
  (define line (rope-offset->line text at))
  (define (starts? line)
    (and (<= 1 line (rope-line-count text))
         (let ([end (rope-line-end text line)]) (and (< end (rope-length text)) (hash-ref (property-set-at properties end) 'page-break-before #f)))))
  (or (hash-ref (property-set-at properties at) 'page-break #f)
      (and (only-breaks? text (rope-line->offset text line) at) (starts? line))
      (and (only-breaks? text at (rope-line-end text line)) (starts? (add1 line)))))

;; Whether a section that begins so begins on a new page.
(define (new-page? how) (memq how '(next-page even-page odd-page)))
(define (starts-page? text properties line)
  (define-values (start end) (values (rope-line->offset text line) (rope-line-end text line)))
  (define (said place key) (and (< -1 place (rope-length text)) (hash-ref (property-set-at properties place) key #f)))
  (define (break-at? place) (and (< -1 place (rope-length text)) (page-letter? properties place)))
  (define above (sub1 start))      ; the break of the line above
  (and (not (inside-table? properties above end))
       (or (and (said end 'word-page-before) (not (eq? (said above 'word-break) 'line)))
           (and (new-page? (said above 'word-section)) #t)
           ;; a page break alone in its line is the last thing on its page
           (and (> end (add1 start)) (break-at? start))
           (and (> above 0) (break-at? (sub1 above)) (not (said above 'ends))))))
;; In a table only its first line can start a page or a section, and all of it goes there. above: the break of the line above, or -1
(define (inside-table? properties above end)
  (define (in-table? at) (hash-ref (property-set-at properties at) 'ends #f))
  (and (in-table? end) (or (< above 0) (in-table? above)) #t))
;; The number of the section that starts with this line, or #f. The end of a section is never typed over, and a command that makes or removes one reads the file again, so the numbers of the others hold.
(define (section-starting text properties line)
  (define-values (above end) (values (sub1 (rope-line->offset text line)) (rope-line-end text line)))
  (and (>= above 0) (hash-ref (property-set-at properties above) 'word-section #f)
       (not (inside-table? properties above end))
       (for/sum ([p (in-list (property-set->list properties))] #:when (and (eq? (third p) 'word-section) (<= (first p) above))) (- (min (add1 above) (second p)) (first p)))))
