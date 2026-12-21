#lang racket/base
;; Where the caret may stop in a view whose text has hidden characters (view-kinds.rkt's
;; hidden-style: Markdown's markup in the Formatted view, md-engine-styles.rkt). GUI-free, read
;; from any provider's `mark` decorations of the state, so the view (arrows, Home and End, words,
;; clicks, drags) and the shared document's dispatch (doc-dispatch!) agree.
;;
;; A run of hidden characters on one line (a cluster: `**` and `*` that meet are one) is drawn at
;; one x, so its two ends look like one place. The rules (docs/PRODUCT.md, "Two views of a Markdown document", "Editing in Formatted"):
;;   - the caret never stops strictly inside a cluster;
;;   - arriving by a move (an arrow, a click, Home or End, a word move, a line up or down), it stops
;;     before a cluster, with the text on its left: at the end of a bold word, inside the `**`, so
;;     typing continues bold; before a bold word, outside it, so typing is plain. At a line's start
;;     it stops after the cluster: after a heading's `## `, a bullet's `- `, a quote's `> `, and
;;     after a bold first word's `**`, as Word's caret at a paragraph's start takes the first
;;     character's format;
;;   - a change to the text leaves the caret where the change put it (after a `**` just typed, it
;;     stays outside, so what follows is plain); only a caret left strictly inside a cluster moves;
;;   - a skip line (a code fence, a setext underline, a rule) is passed over whole: moving forward
;;     onto it goes to the next line's start, backward to the previous line's end.
(require "../text-lib.rkt" "view-kinds.rkt")
(provide hidden-at state-hidden? hidden-cluster line-start? caret-stop caret-inside-stop
         visible-step visible-before visible-after state-skip-line?)

;; The hidden-style over the character at p, or #f.
(define (hidden-at s p)
  (and (>= p 0) (< p (editor-state-length s))
       (for/or ([pr (in-list (state-decorations s))])
         (for/or ([d (in-list (decorations-in (cdr pr) p (add1 p)))])
           (and (eq? (decoration-kind d) 'mark) (hidden-style? (decoration-spec d))
                (<= (decoration-from d) p) (< p (decoration-to d))
                (decoration-spec d))))))
;; Whether the state has any hidden characters' provider at all is not cheap to ask; this is.
(define (state-hidden? s p) (and (hidden-at s p) #t))

(define (char-at s p) (text-char-ref (editor-state-text s) p))
;; Whether p is at its line's start, or only hidden characters and replaced ranges (a checkbox) lie
;; between the line's start and p: a line's block prefix (`## `, `- [ ] `, `> `).
(define (line-start? s p)
  (let loop ([q p])
    (cond
      [(zero? q) #t]
      [(char=? (char-at s (sub1 q)) #\newline) #t]
      [(hidden-at s (sub1 q)) (loop (sub1 q))]
      [(replaced-at s (sub1 q)) => (lambda (from) (loop from))]
      [else #f])))
;; The start of a replaced range over the character at p, or #f.
(define (replaced-at s p)
  (for*/first ([pr (in-list (state-decorations s))]
               [d (in-list (decorations-in (cdr pr) p (add1 p)))]
               #:when (and (eq? (decoration-kind d) 'replace) (<= (decoration-from d) p) (< p (decoration-to d))))
    (decoration-from d)))

;; The cluster that has p strictly inside or at an end: (values a b), or (values #f #f).
(define (hidden-cluster s p)
  (define len (editor-state-length s))
  (define (h? q) (and (>= q 0) (< q len) (not (char=? (char-at s q) #\newline)) (hidden-at s q)))
  (cond
    [(or (h? p) (h? (sub1 p)))
     (define a (let loop ([q (if (h? p) p (sub1 p))]) (if (h? (sub1 q)) (loop (sub1 q)) q)))
     (define b (let loop ([q (if (h? p) p (sub1 p))]) (if (h? q) (loop (add1 q)) q)))
     (values a b)]
    [else (values #f #f)]))

;; Whether the line holding p is a skip line: its first character is hidden with skip?.
(define (state-skip-line? s p)
  (define t (editor-state-text s))
  (define ls (text-line->offset t (text-offset->line t p)))
  (define le (text-line-end t (text-offset->line t p)))
  (and (< ls le)
       (let ([h (hidden-at s ls)]) (and h (hidden-style-skip? h)))))

;; Where the caret stops arriving at p by a move in direction dir (+1 forward, -1 backward).
(define (caret-stop s p [dir 1])
  (define len (editor-state-length s))
  (define t (editor-state-text s))
  (let loop ([p (max 0 (min len p))] [dir dir] [n 0])
    (cond
      [(and (< n 200) (state-skip-line? s p))
       (define ln (text-offset->line t p))
       (define ls (text-line->offset t ln))
       (define le (text-line-end t ln))
       (cond
         [(and (> dir 0) (< le len)) (loop (add1 le) dir (add1 n))]
         [(> ls 0) (loop (sub1 ls) -1 (add1 n))]
         [(< le len) (loop (add1 le) 1 (add1 n))]
         [else p])]
      [else
       (define-values (a b) (hidden-cluster s p))
       (cond
         [(not a) p]
         [(line-start? s a) (line-text-start s b)]
         [else a])])))

;; A caret after a change: moved only when strictly inside a cluster (or on a skip line), by
;; caret-stop's rule; #f when it may stay.
;; edited?: the change edited the text. Then only a caret strictly inside a cluster moves: typing
;; `-` under a paragraph makes a setext underline for a moment (a skip line), and the caret must
;; stay to type the `- [ ]` that follows. caret?: p is a caret, not one end of a range.
(define (caret-inside-stop s p #:edited? [edited? #f] #:caret? [caret? #t])
  (define-values (a b) (hidden-cluster s p))
  (cond
    [(and (not edited?) (state-skip-line? s p)) (let ([q (caret-stop s p 1)]) (and (not (= q p)) q))]
    [(and a (< a p b)) (if (line-start? s a) (line-text-start s b) a)]
    ;; a caret before a line's hidden prefix (at the line's very start): after it, as typing there
    ;; would go before the `## ` or the `- ` and undo the block
    [(and caret? (not edited?) a (= p a) (< a b) (line-start? s a) (not (= (line-text-start s b) p))) (line-text-start s b)]
    ;; just after a line's hidden prefix, before a task's checkbox: past the box
    [(and caret? (not edited?) a (= p b) (< a b) (line-start? s a) (> (line-text-start s b) p)) (line-text-start s b)]
    ;; between a task's checkbox and the hidden space after it
    [(and caret? (not edited?) a (= p a) (< a b) (box-before s a) (line-start? s a) (not (= (line-text-start s b) p))) (line-text-start s b)]
    [else #f]))

;; Where a line's text starts after its hidden run [a, b) at the line's start: past the block prefix and
;; a task's checkbox (prefix-end), but before an escape's `\` that ends the run (`\- 2026`, `- \- b`, an
;; escape put there so the line stays text): typed text after the `\` would show it.
(define (line-text-start s b)
  (define pe (prefix-end s b))                 ; past a task's checkbox and the space after it, too
  (if (and (> pe 0) (char=? (char-at s (sub1 pe)) #\\) (hidden-at s (sub1 pe))) (sub1 pe) pe))

;; A task's checkbox ends at p: a three-character replace `[?]` right after hidden text. Its start,
;; or #f. (An image or other replace after a list marker is not one: the caret may stop before it.)
(define (box-before s p)
  (define from (and (> p 0) (replaced-at s (sub1 p))))
  (and from (= (- p from) 3) (char=? (char-at s from) #\[) (char=? (char-at s (sub1 p)) #\])
       (> from 0) (hidden-at s (sub1 from))
       from))
;; Past the rest of a line's prefix from p, the end of its hidden part: a task's checkbox and the
;; hidden space after it, so the caret never stops before the box (typing there breaks the `[ ]`).
(define (prefix-end s p)
  (define len (editor-state-length s))
  (define r (for*/first ([pr (in-list (state-decorations s))]
                         [d (in-list (decorations-in (cdr pr) p (add1 p)))]
                         #:when (and (eq? (decoration-kind d) 'replace) (= (decoration-from d) p)))
              (decoration-to d)))
  (cond
    [(and r (eqv? (box-before s r) p))
     (define-values (a b) (hidden-cluster s r))
     (if (and a (= a r)) b r)]
    [else p]))

;; The first visible character at or after p (its position), skipping hidden ones: len at the end.
(define (visible-after s p)
  (define len (editor-state-length s))
  (let loop ([q p]) (if (and (< q len) (not (char=? (char-at s q) #\newline)) (hidden-at s q)) (loop (add1 q)) q)))
;; The last visible character before p (its position), skipping hidden ones: -1 at the start.
(define (visible-before s p)
  (let loop ([q (sub1 p)]) (if (and (>= q 0) (not (char=? (char-at s q) #\newline)) (hidden-at s q)) (loop (sub1 q)) q)))

;; One visible character left (dir -1) or right (+1) from p, then to its stop.
(define (visible-step s p dir)
  (define len (editor-state-length s))
  ;; a replace (a checkbox) is one character: step over it whole. When the stop is where the caret
  ;; was (Left from a task's text passes the box and lands back after it), go on from there.
  (let loop ([p0 p] [n 0])
    (define r
      (cond
        [(> dir 0)
         (define q (visible-after s p0))
         (define q1 (if (< q len) (or (replaced-end s q) (add1 q)) q))
         (if (>= q len) (caret-stop s len -1) (caret-stop s q1 1))]
        [else
         (define q (visible-before s p0))
         (define q1 (if (>= q 0) (or (replaced-at s q) q) q))
         (if (< q 0) (caret-stop s 0 1) (values (caret-stop s q1 -1)))]))
    (define landed
      (if (> dir 0)
          (let ([q (visible-after s p0)]) (if (< q len) (or (replaced-end s q) (add1 q)) len))
          (let ([q (visible-before s p0)]) (if (>= q 0) (or (replaced-at s q) q) 0))))
    (if (and (= r p) (not (= landed p0)) (< n 4)) (loop landed (add1 n)) r)))
;; The end of a replaced range over the character at p, or #f.
(define (replaced-end s p)
  (for*/first ([pr (in-list (state-decorations s))]
               [d (in-list (decorations-in (cdr pr) p (add1 p)))]
               #:when (and (eq? (decoration-kind d) 'replace) (<= (decoration-from d) p) (< p (decoration-to d))))
    (decoration-to d)))
