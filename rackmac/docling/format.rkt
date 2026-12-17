#lang racket/base
;; Formatting part of a Docling paragraph (docs/DOCLING-MODE-DESIGN.md §3 rule 2), pure (no GUI).
;; A paragraph is a list of runs; Docling's serializers read the boundary between two runs as one
;; space, so the page shows a run boundary as a space (the join snip) and a paragraph's text is its
;; runs' texts with one space between them. Formatting therefore applies to whole words: the
;; selection is widened to the words it touches, and the runs are split at the spaces around
;; them. The space at a split becomes the join, and the space at a merge becomes a character
;; again, so the paragraph's text, and every position in it, is exactly what it was.
;;
;; `format-runs` returns the paragraph's new runs. Runs the command did not touch are returned
;; as they were (same object, same reference); a piece split off keeps the run's reference only
;; when it is the first piece, the others have none (new items, docling/sync.rkt). Touched
;; neighbours that end up formatted alike are merged, so unformatting a word makes the paragraph
;; one run again.
(require racket/list racket/string "model.rkt")
(provide format-runs toggle-format set-link paragraph-text word-range flag-setter run-flag? same-look?
         selected-runs)

(define (same-look? a b)
  (and (eq? (run-bold a) (run-bold b)) (eq? (run-italic a) (run-italic b))
       (eq? (run-underline a) (run-underline b)) (eq? (run-strike a) (run-strike b))
       (eq? (run-script a) (run-script b)) (equal? (run-link a) (run-link b))))

;; Toggles `kind` on the words [a, b) touches: on unless all of them have it already (Word's rule).
(define (toggle-format runs a b kind)
  (format-runs runs a b (flag-setter kind)
               (lambda (selected) (not (andmap (lambda (r) (run-flag? r kind)) selected)))))

;; Gives the words [a, b) touches the link `url`, or none when it is #f.
(define (set-link runs a b url)
  (format-runs runs a b (lambda (r on?) (struct-copy run r [link url]))))

;; The runs the words [a, b) touches would be changed in (for the link prompt's starting value).
(define (selected-runs runs a b)
  (define seen '())
  (format-runs runs a b (lambda (r on?) (set! seen (cons r seen)) r))
  (reverse seen))

;; The paragraph's text as the page holds it: runs joined by one space.
(define (paragraph-text runs) (string-join (map run-text runs) " "))

;; A setter for a toggle: (flag-setter 'bold) -> (run on? -> run). Kinds: bold italic underline
;; strike super sub.
(define (flag-setter kind)
  (lambda (r on?)
    (case kind
      [(bold) (struct-copy run r [bold on?])]
      [(italic) (struct-copy run r [italic on?])]
      [(underline) (struct-copy run r [underline on?])]
      [(strike) (struct-copy run r [strike on?])]
      [(super) (struct-copy run r [script (if on? 'super 'baseline)])]
      [(sub) (struct-copy run r [script (if on? 'sub 'baseline)])]
      [else (raise-argument-error 'flag-setter "a formatting kind" kind)])))
(define (run-flag? r kind)
  (case kind
    [(bold) (run-bold r)] [(italic) (run-italic r)] [(underline) (run-underline r)] [(strike) (run-strike r)]
    [(super) (eq? (run-script r) 'super)] [(sub) (eq? (run-script r) 'sub)]
    [else (raise-argument-error 'run-flag? "a formatting kind" kind)]))

;; [a, b) widened to the whole words it touches in `text`; a caret (a = b) takes the word it is
;; in or touches, preferring the one before it. #f when there is no word.
(define (word-range text a b)
  (define n (string-length text))
  (define (word? i) (and (>= i 0) (< i n) (not (char-whitespace? (string-ref text i)))))
  (define a* (min a n))
  (define b* (min b n))
  (cond
    [(= a* b*)
     (cond
       [(word? (sub1 a*)) (word-bounds text (sub1 a*))]
       [(word? a*) (word-bounds text a*)]
       [else #f])]
    [else
     (define s (let loop ([i a*]) (cond [(and (word? i) (word? (sub1 i))) (loop (sub1 i))] [else i])))
     (define e (let loop ([i b*]) (cond [(and (word? (sub1 i)) (word? i)) (loop (add1 i))] [else i])))
     (and (for/or ([i (in-range s e)]) (word? i)) (cons s e))]))

(define (word-bounds text i)
  (define n (string-length text))
  (define (word? j) (and (>= j 0) (< j n) (not (char-whitespace? (string-ref text j)))))
  (cons (let loop ([j i]) (if (word? (sub1 j)) (loop (sub1 j)) j))
        (let loop ([j i]) (if (word? j) (loop (add1 j)) j))))

;; A piece of the paragraph: the run it comes from (`orig`, by identity), the run that gives it its
;; look, its text, and whether the command touched it ('selected for the words it changes).
(struct piece (orig run text touched?))

;; `change`: (run -> run) applied to the selected words' pieces; `decide`: given the runs of the
;; selected words, #t if they are to be changed (a toggle turns on unless all have it already; the
;; caller supplies this). Returns the new runs, or `runs` itself when nothing is selected.
(define (format-runs runs a b change [on? (lambda (selected) #t)])
  (define text (paragraph-text runs))
  (define range (word-range text a b))
  (cond
    [(not range) runs]
    [else
     (define-values (ra rb) (values (car range) (cdr range)))
     ;; split each run into before / selected / after, by offsets in the paragraph text
     (define pieces
       (let loop ([rs runs] [s 0] [acc '()])
         (cond
           [(null? rs) (reverse acc)]
           [else
            (define r (car rs))
            (define t (run-text r))
            (define e (+ s (string-length t)))
            (define x (max ra s))
            (define y (min rb e))
            (define-values (x1 y1)                  ; the selected part without edge whitespace
              (if (< x y)
                  (values (let l ([i x]) (if (and (< i y) (char-whitespace? (string-ref t (- i s)))) (l (add1 i)) i))
                          (let l ([i y]) (if (and (> i x) (char-whitespace? (string-ref t (sub1 (- i s))))) (l (sub1 i)) i)))
                  (values 0 0)))
            ;; a run splits only at a plain space (U+0020), which becomes the join: where the selected
            ;; words meet a tab, a no-break space or a line break, the part widens to the nearest plain
            ;; space (or the run's edge), so that character stays in the text
            (define-values (x2 y2)
              (if (< x1 y1)
                  (values (let l ([i x1]) (if (and (> i s) (not (char=? (string-ref t (sub1 (- i s))) #\space))) (l (sub1 i)) i))
                          (let l ([i y1]) (if (and (< i e) (not (char=? (string-ref t (- i s)) #\space))) (l (add1 i)) i)))
                  (values x1 y1)))
            (loop (cdr rs) (add1 e)
                  (append
                   (reverse
                    (cond
                      [(>= x2 y2) (list (piece r r t #f))]
                      [else
                       (define before (and (> x2 s) (substring t 0 (- x2 s 1))))       ; the space before becomes the join
                       (define after (and (< y2 e) (substring t (add1 (- y2 s)))))      ; and the one after
                       (append (if before (list (piece r r before #t)) '())
                               (list (piece r r (substring t (- x2 s) (- y2 s)) 'selected))
                               (if after (list (piece r r after #t)) '()))]))
                   acc))])))
     (define selected (for/list ([p (in-list pieces)] #:when (eq? (piece-touched? p) 'selected)) (piece-run p)))
     (cond
       [(null? selected) runs]
       [else
        (define turn-on? (on? selected))
        (define changed
          (for/list ([p (in-list pieces)] [i (in-naturals)])
            (cond
              [(eq? (piece-touched? p) 'selected) (piece (piece-orig p) (change (piece-run p) turn-on?) (piece-text p) #t)]
              [else p])))
        (merge changed)])]))

;; New runs from pieces: a piece of a run that was not touched is that run itself; the first piece
;; of a split run keeps the run's reference; touched pieces that look alike and are neighbours
;; are one run, with the join between them become a space.
(define (merge pieces)
  (define built
    (let loop ([ps pieces] [seen (hasheq)] [acc '()])
      (cond
        [(null? ps) (reverse acc)]
        [else
         (define p (car ps))
         (define r (piece-run p))
         (define first? (not (hash-ref seen (piece-orig p) #f)))
         (define out
           (if (piece-touched? p)
               (struct-copy run r [text (piece-text p)] [ref (and first? (run-ref r))])
               r))
         (loop (cdr ps) (hash-set seen (piece-orig p) #t) (cons (cons out (and (piece-touched? p) #t)) acc))])))
  (let loop ([bs built] [acc '()])
    (cond
      [(null? bs) (reverse (map car acc))]
      [(and (pair? acc) (or (cdr (car bs)) (cdr (car acc)))
            (same-look? (car (car acc)) (car (car bs))))
       (define prev (car (car acc)))
       (loop (cdr bs)
             (cons (cons (struct-copy run prev [text (string-append (run-text prev) " " (run-text (car (car bs))))]) #t)
                   (cdr acc)))]
      [else (loop (cdr bs) (cons (car bs) acc))])))
