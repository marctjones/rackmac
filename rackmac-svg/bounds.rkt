#lang racket/base
;; The box round what is drawn. Pure. How wide words are is known only where there are fonts, so theirs is a guess.
(require racket/contract/base racket/list racket/match "drawing.rkt" "steps.rkt" "values.rkt")
(provide
 (contract-out
  ;; guess?: whether words count, with a box that is about right; else what has words in it has no box that is known, and is #f, as is nothing at all.
  [ops-box (->* (list?) (#:guess? boolean?) (or/c #f bounds/c))]
  [pieces-width (-> (listof piece?) flonum?)]))      ; about, before they are moved

(define wide 0.52)       ; of a letter, in sizes of the font
(define (letter-width c) (cond [(memv c '(#\i #\l #\. #\, #\' #\space #\: #\;)) 0.28] [(or (char-upper-case? c) (memv c '(#\m #\w))) 0.7] [(char>? c #\u2E80) 1.0] [else wide]))
(define (pieces-width ps)
  (real->double-flonum (for/sum ([p (in-list ps)]) (+ (piece-dx p) (* (piece-size p) (for/sum ([c (in-string (piece-text p))]) (letter-width c)))))))

(define (join boxes)
  (and (pair? boxes) (list (apply min (map first boxes)) (apply min (map second boxes)) (apply max (map third boxes)) (apply max (map fourth boxes)))))
(define (common a b)
  (match* (a b)
    [((list l t r d) (list L T R D)) (let ([left (max l L)] [top (max t T)]) (list left top (max left (min r R)) (max top (min d D))))]
    [(_ _) (or a b)]))
(define (words-box o)
  (match-define (words m x y anchor fit ps) o)
  (define w (let ([w (pieces-width ps)]) (if fit (min w fit) w)))
  (define size (apply max (map piece-size ps)))
  (define left (case anchor [(start) x] [(middle) (- x (/ w 2))] [else (- x w)]))
  (steps-box (moved-steps m (box-steps left (- y (* 0.78 size)) (max w 1e-3) size))))

(define (ops-box ops #:guess? [guess? #f])
  (let/ec give-up
    (let of ([ops ops])
      (join
       (filter values
               (for/list ([o (in-list ops)])
                 (match o
                   [(fill _ steps) (steps-box steps)]
                   [(photo m (list l t r b) _ _ _) (if (and (> r l) (> b t)) (steps-box (moved-steps m (box-steps l t (- r l) (- b t)))) (if guess? #f (give-up #f)))]
                   [(? words?) (if guess? (words-box o) (give-up #f))]
                   [(group _ clip cover _ ops)
                    (define round (common clip (and cover (if guess? (of cover) (ops-box cover)))))
                    (define its (if (and round (not guess?)) (ops-box ops) (of ops)))
                    (common its round)]
                   [(mixed _ ops) (of ops)]
                   [(filtered _ box _ _ _) box])))))))
