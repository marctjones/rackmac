#lang racket/base
;; Where the caret may stop in a view whose text has hidden characters (view-kinds.rkt's
;; hidden-style: Markdown's markup in the Formatted view, md-engine-styles.rkt). GUI-free, read
;; from any provider's `mark` decorations of the state, so the view (arrows, Home and End, words,
;; clicks, drags) and the shared document's dispatch (doc-dispatch!) agree.
;;
;; A run of hidden characters on one line (a cluster: `**` and `*` that meet are one) is drawn at
;; one x, so its two ends look like one place. The rules (UI-DESIGN §2.2.1, "Editing in Formatted"):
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
         [(line-start? s a) b]
         [else a])])))

;; A caret after a change: moved only when strictly inside a cluster (or on a skip line), by
;; caret-stop's rule; #f when it may stay.
(define (caret-inside-stop s p)
  (define-values (a b) (hidden-cluster s p))
  (cond
    [(state-skip-line? s p) (let ([q (caret-stop s p 1)]) (and (not (= q p)) q))]
    [(and a (< a p b)) (if (line-start? s a) b a)]
    [else #f]))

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
  (cond
    [(> dir 0)
     (define q (visible-after s p))
     (if (>= q len) (caret-stop s len -1) (caret-stop s (add1 q) 1))]
    [else
     (define q (visible-before s p))
     (if (< q 0) (caret-stop s 0 1) (caret-stop s q -1))]))
