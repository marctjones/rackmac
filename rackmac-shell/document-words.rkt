#lang racket/base
;; A document's text as a language model reads it, and the model's changes to that as edits of the document (docs/ASSISTANT.md). A note reads as it is. The text of
;; a Word document (rackmac-docx/text.rkt) has more in it than its letters: pictures, the ends of cells, and words that a tracked change has deleted. The model
;; is not shown those words, and the others it sees as marks, such as \u27e6Picture\u27e7. A change goes only to the letters that differ, so that all others keep how they look.
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-kernel/part/text.rkt" document? document-properties document-text property-set->list property-set-at property-set-count rope->string rope-length)
         "word-edits.rkt")
(provide
 (contract-out
  [reading? (-> any/c boolean?)]
  [reading-of (-> document? reading?)]
  [reading-words (-> reading? string?)]
  [reading-place (-> reading? exact-nonnegative-integer? exact-nonnegative-integer?)]       ; where a place of the document is in the words
  ;; What stands in the notes whose marks are in this stretch of the words, a line for each.
  [reading-notes (-> reading? exact-nonnegative-integer? exact-nonnegative-integer? (listof string?))]
  ;; Of changes to the words, (list from to new) each, in order and none overlapping: those of the document, in steps. Each step is for the text that the one before it
  ;; gives. An exn:fail:user, which the model is told, for what cannot be done.
  [reading-steps (-> reading? (listof edit/c) (listof (listof edit/c)))]
  [with-edits (-> string? (listof edit/c) string?)]))
(define edit/c (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))

;; pieces: a vector of them, in order, which together are all of the words and all of the document.
(struct reading (words pieces document))
;; from..to in the document, at..end in the words. kind: 'letters, which are the same in both; 'gone, of which the words have nothing; 'thing for a mark
;; that can be taken out, as a picture can, and 'edge for one that cannot, as the end of a cell.
(struct piece (kind from to at end))

(define (reading-of document)
  (define text (rope->string (document-text document)))
  (define properties (document-properties document))
  (define marked (if (zero? (property-set-count properties)) '() (marked-stretches text (property-set->list properties))))
  (define out (open-output-string))
  (define-values (pieces from at)
    (for/fold ([pieces '()] [from 0] [at 0]) ([m (in-list (append marked (list (list 'end (string-length text) (string-length text) ""))))])
      (define-values (kind begin end mark) (apply values m))
      (write-string text out from begin)
      (write-string mark out)
      (define after-letters (+ at (- begin from)))
      (define after (+ after-letters (string-length mark)))
      (values (append (if (eq? kind 'end) '() (list (piece kind begin end after-letters after)))
                      (if (< from begin) (list (piece 'letters from begin at after-letters)) '())
                      pieces)
              end after)))
  (reading (get-output-string out) (list->vector (reverse pieces)) document))

;; What is not letters, as (list kind from to mark), in order and none overlapping.
(define (marked-stretches text settings)
  (define (ends? at) (hash-ref edges at #f))
  (define edges (for/hasheqv ([s (in-list settings)] #:when (and (eq? (third s) 'ends) (hash-has-key? edge-marks (fourth s)))) (values (first s) (hash-ref edge-marks (fourth s)))))
  (define things
    (for*/list ([s (in-list settings)] #:when (memq (third s) '(word-object word-break ends deleted))
                [m (in-list (case (third s)
                              [(word-object) (list (list 'thing (first s) (second s) (mark-of (fourth s))))]
                              [(word-break) (if (eq? (fourth s) 'page) (list (list 'thing (first s) (second s) (in-mark "page break"))) '())]
                              ;; two that say the same and meet are one range
                              [(ends) (for/list ([at (in-range (first s) (second s))] #:when (ends? at)) (list 'edge at (add1 at) (string-append (in-mark (ends? at)) (if (equal? (ends? at) "cell") "" "\n"))))]
                              ;; a cell stays a cell, whatever is deleted round it
                              [else (for/list ([part (in-list (between (first s) (second s) ends?))]) (list 'gone (car part) (cdr part) ""))]))])
      m))
  ;; a picture that was deleted is gone
  (define-values (kept _to)
    (for/fold ([kept '()] [to 0]) ([m (in-list (sort things (lambda (a b) (or (< (second a) (second b)) (and (= (second a) (second b)) (eq? (first a) 'gone) (not (eq? (first b) 'gone)))))))])
      (if (>= (second m) to) (values (cons m kept) (third m)) (values kept to))))
  (reverse kept))
(define edge-marks (hasheq 'cell "cell" 'row "row" 'table "end of table"))
(define (between from to stop?)
  (for/fold ([parts '()] [begin from] #:result (reverse (if (< begin to) (cons (cons begin to) parts) parts))) ([at (in-range from to)] #:when (stop? at))
    (values (if (< begin at) (cons (cons begin at) parts) parts) (add1 at))))

(define (in-mark words) (string-append "\u27e6" (regexp-replace* #px"[\u27e6\u27e7\\s]+" words " ") "\u27e7"))
(define (mark-of object)
  (define-values (what label detail) (apply values object))
  (cond [(memq what '(footnote endnote)) (in-mark (format "~a ~a" what (first detail)))]
        ;; a picture's description, a shape's words
        [(string? detail) (in-mark (format "~a: ~a" label detail))]
        [(and (list? detail) (>= (length detail) 4) (string? (fourth detail)) (not (string=? (fourth detail) ""))) (in-mark (format "~a: ~a" label (fourth detail)))]
        [else (in-mark label)]))
(define (reading-notes r from to)
  (define properties (document-properties (reading-document r)))
  (for*/list ([p (in-vector (reading-pieces r))] #:when (and (eq? (piece-kind p) 'thing) (<= from (piece-at p)) (< (piece-at p) to))
              [object (in-value (hash-ref (property-set-at properties (piece-from p)) 'word-object #f))]
              #:when (and object (memq (first object) '(footnote endnote)) (string? (second (third object)))))
    (string-append (mark-of object) " says: " (second (third object)))))

(define (reading-place r place)
  (or (for/last ([p (in-vector (reading-pieces r))] #:when (<= (piece-from p) place))
        (if (eq? (piece-kind p) 'letters) (+ (piece-at p) (min (- place (piece-from p)) (- (piece-end p) (piece-at p)))) (if (< place (piece-to p)) (piece-at p) (piece-end p))))
      0))

(define (with-edits text edits)
  (define-values (pieces at)
    (for/fold ([pieces '()] [at 0]) ([e (in-list edits)]) (values (list* (third e) (substring text at (first e)) pieces) (second e))))
  (string-append* (reverse (cons (substring text at) pieces))))

;; ---- the way back ------------------------------------------------------------------------------------

(define (fail text) (raise-user-error text))

(define (reading-steps r edits)
  (define words (reading-words r))
  (define plain? (zero? (property-set-count (document-properties (reading-document r)))))
  ;; The words that are others, in place of whole sentences: so little is marked, the rest keeps its look, and what the person types beside them stays theirs.
  (define narrow
    (for*/list ([e (in-list edits)] [w (in-list (word-edits (substring words (first e) (second e)) (third e)))])
      (list (+ (first e) (first w)) (+ (first e) (second w)) (string->immutable-string (third w)))))
  (cond
    [plain? (if (null? narrow) '() (list narrow))]
    [else
     (define its (for/list ([e (in-list narrow)]) (by-paragraphs r e)))
     (define-values (first-steps then) (values (append-map car its) (filter-map cdr its)))
     (define (shifted place) (+ place (for/sum ([e (in-list first-steps)] #:when (<= (second e) place)) (- (string-length (third e)) (- (second e) (first e))))))
     ;; From the last one to the first, so that none moves another. A break alone after a heading gives what its style has next
     ;; (rackmac-parts/wordprocessor/typing.rkt), and the words go into that new, empty paragraph.
     (filter pair? (cons first-steps (append* (for/list ([t (in-list (reverse then))]) (let ([at (shifted (car t))]) (list (list (list at at "\n")) (list (list (add1 at) (add1 at) (cdr t)))))))))]))

;; A change of the words -> the edits of the document, and #f; or (place . string) for paragraphs that are put in there after a heading, each step by step.
;;
;; Whole paragraphs that are put in or taken out can be said in two ways, with the break before them or the one after, and the difference between two texts does not
;; say which was meant. In a formatted document that is no matter of taste: the break has the paragraph's look. A new paragraph is like the one before it, but one
;; after a heading is like the one after that. What is taken out goes with its own break.
(define (by-paragraphs r e)
  (define words (reading-words r))
  (define-values (from to string) (apply values e))
  (define (break? at) (and (<= 0 at) (< at (string-length words)) (eq? (char-at r at) 'break)))
  (check-marks string)
  (define-values (at new)      ; where the break is that the new paragraphs come after, and they, with a break before each
    (cond [(not (= from to)) (values #f #f)]
          [(and (string-prefix? string "\n") (break? from)) (values from string)]
          [(and (string-suffix? string "\n") (break? (sub1 from))) (values (sub1 from) (string-append "\n" (substring string 0 (sub1 (string-length string)))))]
          [else (values #f #f)]))
  (cond
    [at
     (define next (following-break r at))
     (cond [(not (heading-at? r at)) (cons (edits-of r at at new) #f)]
           [(and next (not (heading-at? r next))) (cons (edits-of r (add1 at) (add1 at) (string-append (substring new 1) "\n")) #f)]
           [else (cons '() (cons (letter-place r at) (string->immutable-string (substring new 1))))])]
    [(and (string=? string "") (< from to))
     (define-values (a b)
       (cond [(and (break? from) (break? to) (goes-whole? r to)) (values (add1 from) (add1 to))]                                             ; "\nB" as "B\n"
             [(and (break? (sub1 from)) (break? (sub1 to)) (not (goes-whole? r (sub1 to)))) (values (sub1 from) (sub1 to))]      ; "B\n" as "\nB"
             [else (values from to)]))
     (cons (edits-of r a b "") #f)]
    [else (cons (edits-of r from to string) #f)]))

(define (piece-of r at) (for/first ([p (in-vector (reading-pieces r))] #:when (and (<= (piece-at p) at) (< at (piece-end p)))) p))
;; The place in the document of the letter that is here in the words, or #f for one of a mark.
(define (letter-place r at) (let ([p (piece-of r at)]) (and p (eq? (piece-kind p) 'letters) (+ (piece-from p) (- at (piece-at p))))))
(define (said-at r at) (let ([place (letter-place r at)]) (if place (property-set-at (document-properties (reading-document r)) place) (hash))))
;; Where a paragraph ends, and not only a line in it.
(define (char-at r at)
  (define c (string-ref (reading-words r) at))
  (if (and (char=? c #\newline) (letter-place r at) (not (eq? (hash-ref (said-at r at) 'word-break #f) 'line))) 'break c))
;; The break of the paragraph after the one that ends here, or #f when what follows is no paragraph of the same cell, or of the text itself.
(define (following-break r at)
  (define its (let loop ([i (add1 at)])
                (cond [(>= i (string-length (reading-words r))) #f]
                      [(eq? (char-at r i) 'break) i]
                      [(let ([p (piece-of r i)]) (eq? (piece-kind p) 'edge)) #f]
                      [else (loop (add1 i))])))
  (and its (equal? (hash-ref (said-at r at) 'ends #f) (hash-ref (said-at r its) 'ends #f)) its))
(define (heading-at? r at) (and (hash-ref (said-at r at) 'word-outline #f) #t))
;; Whether the paragraph that ends here can go with its break: not when it is the last of the text, a cell or a section, whose break stays.
(define (goes-whole? r at)
  (define said (said-at r at))
  (and (not (hash-ref said 'word-section #f)) (or (hash-ref said 'ends #f) (following-break r at)) #t))

(define (check-marks string)
  (when (regexp-match? #px"\u27e6[^\u27e6\u27e7\n]*\u27e7" string)
    (fail "What stands in \u27e6 \u27e7 is a mark for something that is no text, such as a picture or the end of a cell. It cannot be written or moved. Leave each where it is and change the text beside it.")))

;; from..to of the words with string in its place, in the document.
(define (edits-of r from to string)
  (define taken
    (for*/list ([p (in-vector (reading-pieces r))] #:when (and (< from (piece-end p)) (< (piece-at p) to))
                [its (in-value
                      (case (piece-kind p)
                        [(letters) (cons (+ (piece-from p) (- (max from (piece-at p)) (piece-at p))) (+ (piece-from p) (- (min to (piece-end p)) (piece-at p))))]
                        [(gone) #f]
                        [else
                         (unless (and (eq? (piece-kind p) 'thing) (<= from (piece-at p)) (<= (piece-end p) to))
                           (fail "This would take out the end of a cell, a row or a table, or a part of a mark in \u27e6 \u27e7. The assistant can change the text in the cells, and no rows and columns."))
                         (cons (piece-from p) (piece-to p))]))]
                #:when its)
      its))
  ;; those that meet are one
  (define stretches
    (reverse (for/fold ([l '()]) ([s (in-list taken)]) (if (and (pair? l) (= (cdr (first l)) (car s))) (cons (cons (car (first l)) (cdr s)) (rest l)) (cons s l)))))
  (cond [(null? stretches) (let ([at (place-for r from)]) (list (list at at string)))]
        [else (cons (list (car (first stretches)) (cdr (first stretches)) string)
                    (for/list ([s (in-list (rest stretches))]) (list (car s) (cdr s) "")))]))
;; Where in the document something goes in. Between words and others that are gone it comes right after the words, unless a new line begins here.
(define (place-for r at)
  (define pieces (reading-pieces r))
  (define shown (for/list ([p (in-vector pieces)] #:unless (eq? (piece-kind p) 'gone)) p))
  (define before (findf (lambda (p) (and (< (piece-at p) at) (<= at (piece-end p)))) shown))
  (define after (findf (lambda (p) (and (<= (piece-at p) at) (< at (piece-end p)))) shown))
  (when (and before (not (eq? (piece-kind before) 'letters)) (< at (piece-end before))) (fail "Nothing can be written inside a mark in \u27e6 \u27e7."))
  (define line-begins? (or (zero? at) (char=? (string-ref (reading-words r) (sub1 at)) #\newline) (and before (eq? (piece-kind before) 'edge))))
  (define (in p) (if (eq? (piece-kind p) 'letters) (+ (piece-from p) (- at (piece-at p))) (if (= at (piece-at p)) (piece-from p) (piece-to p))))
  (cond [(and after (or line-begins? (not before))) (in after)]
        [before (in before)]
        [else (rope-length (document-text (reading-document r)))]))
