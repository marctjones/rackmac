#lang racket/base
;; How large a picture is of its own, by the dots in an inch that its file says; 96 where it says none. Only its head is read.
(require racket/contract/base "../rackmac-svg/main.rkt")
(provide (contract-out [picture-points (-> bytes? (or/c #f (cons/c real? real?)))]))      ; width and height in points

(define (picture-points bs)
  (define n (bytes-length bs))
  (define (whole at size big?) (for/fold ([v 0]) ([i (in-range size)]) (let ([b (bytes-ref bs (+ at (if big? i (- size i 1))))]) (+ (* 256 v) b))))
  (define (sized w h across down) (and (positive? w) (positive? h) (cons (/ (* 72.0 w) across) (/ (* 72.0 h) down))))       ; across, down: dots in an inch
  (define usual 96.0)
  (cond
    [(looks-like-svg? bs) (with-handlers ([exn:fail:user? (lambda (_) #f)]) (let ([d (read-svg bs)]) (sized (drawing-width d) (drawing-height d) usual usual)))]
    [(and (regexp-match? #rx#"^\211PNG" bs) (>= n 24))
     (define dots (regexp-match-positions #rx#"pHYs" bs 0 (min n 4096)))
     (define at (and dots (cdar dots)))
     (define-values (across down)
       (if (and at (<= (+ at 9) n) (= (bytes-ref bs (+ at 8)) 1) (positive? (whole at 4 #t)) (positive? (whole (+ at 4) 4 #t)))
           (values (* 0.0254 (whole at 4 #t)) (* 0.0254 (whole (+ at 4) 4 #t)))
           (values usual usual)))
     (sized (whole 16 4 #t) (whole 20 4 #t) across down)]
    [(and (regexp-match? #rx#"^GIF8" bs) (>= n 10)) (sized (whole 6 2 #f) (whole 8 2 #f) usual usual)]
    [(and (regexp-match? #rx#"^BM" bs) (>= n 26)) (let ([h (whole 22 4 #f)]) (sized (whole 18 4 #f) (if (> h #x7fffffff) (- #x100000000 h) h) usual usual))]
    [(regexp-match? #rx#"^\377\330" bs)
     (let on ([at 2] [across usual] [down usual])
       (cond
         [(> (+ at 9) n) #f]
         [(not (= (bytes-ref bs at) 255)) #f]
         [else
          (define mark (bytes-ref bs (add1 at)))
          (define long (whole (+ at 2) 2 #t))
          (cond [(= mark 255) (on (add1 at) across down)]
                [(and (<= #xC0 mark #xCF) (not (memv mark '(#xC4 #xC8 #xCC)))) (sized (whole (+ at 7) 2 #t) (whole (+ at 5) 2 #t) across down)]
                [(and (= mark #xE0) (<= (+ at 16) n) (equal? (subbytes bs (+ at 4) (+ at 8)) #"JFIF"))
                 (define-values (unit x y) (values (bytes-ref bs (+ at 11)) (whole (+ at 12) 2 #t) (whole (+ at 14) 2 #t)))
                 (define k (case unit [(1) 1.0] [(2) 2.54] [else #f]))
                 (if (and k (positive? x) (positive? y)) (on (+ at 2 long) (* k x) (* k y)) (on (+ at 2 long) across down))]
                [else (on (+ at 2 (max 2 long)) across down)])]))]
    [else #f]))
