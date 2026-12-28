#lang racket/base
;; The pixels of a picture that was changed (picture-change.rkt), and the file that holds them. Rally writes PNG and JPEG, so only those can be changed.
(require racket/contract/base racket/match
         (only-in "../rally/rally/draw.rkt" draw-image! draw-image-scaled! picture-pixels picture-size picture? pixels->picture render-picture write-picture)
         "picture-change.rkt" "photo-facts.rkt" "picture-colors.rkt" "shown-picture.rkt")
(provide
 (contract-out
  [changed-picture (-> picture? picture-change? picture?)]
  ;; The file's bytes with the change made, in the same format. It takes its time. exn:fail:user says why it cannot be.
  ;; facts?: whether a photo keeps what its camera wrote of the time, the camera and the place, as the person's own file does.
  [changed-file (->* (bytes? (or/c 'png 'jpeg) picture-change?) (#:facts? any/c) bytes?)]))

(define (changed-picture whole change)
  (match-define (picture-change crop turns size) change)
  (define-values (wide high) (picture-size whole))
  (match-define (list x y w h) (or crop (list 0 0 wide high)))
  (define part (if crop (render-picture w h (lambda (g) (draw-image! g whole 0 0 #:part crop))) whole))
  (define-values (to-w to-h) (cond [(not size) (values w h)] [(odd? turns) (values (cadr size) (car size))] [else (apply values size)]))
  (quarter-turned (scaled part w h to-w to-h) turns))

;; Rally looks at four pixels for each one it draws, so what gets much smaller is halved first.
(define (scaled p w h to-w to-h)
  (define (drawn w h) (render-picture w h (lambda (g) (draw-image-scaled! g p 0 0 w h))))
  (cond [(and (= w to-w) (= h to-h)) p]
        [(and (>= w (* 2 to-w)) (>= h (* 2 to-h))) (let ([half-w (quotient (add1 w) 2)] [half-h (quotient (add1 h) 2)]) (scaled (drawn half-w half-h) half-w half-h to-w to-h))]
        [else (drawn to-w to-h)]))

;; Rally draws nothing turned (0.11), so the pixels are put in their new places here.
(define (quarter-turned p turns)
  (cond
    [(zero? turns) p]
    [else
     (define-values (w h from) (picture-pixels p))
     (define-values (wide high) (if (odd? turns) (values h w) (values w h)))
     ;; which pixel comes first, and how far it is to the one that goes right of it and the one below
     (define-values (start right down)
       (case turns
         [(1) (values (* (sub1 h) w) (- w) 1)]
         [(2) (values (sub1 (* w h)) -1 (- w))]
         [else (values (sub1 w) w -1)]))
     (define to (make-bytes (* 4 w h)))
     (for ([y (in-range high)])
       (for ([at (in-range (* 4 y wide) (* 4 (add1 y) wide) 4)]
             [source (in-range (* 4 (+ start (* y down))) (* 4 (+ start (* y down) (* wide right))) (* 4 right))])
         (bytes-set! to at (bytes-ref from source))
         (bytes-set! to (+ at 1) (bytes-ref from (+ source 1)))
         (bytes-set! to (+ at 2) (bytes-ref from (+ source 2)))
         (bytes-set! to (+ at 3) (bytes-ref from (+ source 3)))))
     (pixels->picture wide high to)]))

(define (changed-file bytes format change #:facts? [facts? #f])
  (define now (changed-picture (read-whole bytes) change))
  (define made (with-colors-of bytes format (write-picture now format)))
  (define-values (wide high) (picture-size now))
  (if (and facts? (eq? format 'jpeg)) (with-facts-of bytes made (cons wide high)) made))
