#lang racket/base
;; Study (a) of docs/REDESIGN.md section 11: what entering a part costs.
;; No window, no Rally. Run: racket studies/redesign/a-crossing.rkt
;; Each way of entering calls the same small pure function, as a part on the typing path would be called.
(require racket/list)

(define n 20000)

;; The part's work at a key, kept tiny so that the crossing is what is measured.
(define (part-work x) (add1 x))

;; microseconds per call, best of five runs, each after a major collection
(define (per-call thunk)
  (define (run)
    (collect-garbage)
    (define t0 (current-inexact-milliseconds))
    (for ([i (in-range n)]) (thunk i))
    (/ (* 1000.0 (- (current-inexact-milliseconds) t0)) n))
  (apply min (for/list ([_ (in-range 5)]) (run))))

(define part-custodian (make-custodian))

;; 1. A plain call: what the old kernel paid for trusted code.
(define (direct i) (part-work i))

;; 2. The loop thread itself, with the part's custodian as current: remedy 1 of section 3.6.
(define (on-loop i) (parameterize ([current-custodian part-custodian]) (part-work i)))

;; 3. A nested thread under the part's custodian: section 3.6, "Entering a part".
(define (nested i)
  (parameterize ([current-custodian part-custodian])
    (call-in-nested-thread (lambda () (part-work i)))))

;; 4. The same, with a note of when the call began, which a watchdog thread reads for the deadline.
(define entered (box #f))
(define (nested+deadline i)
  (set-box! entered (current-inexact-milliseconds))
  (begin0 (nested i) (set-box! entered #f)))

;; 5. A thread the part keeps, asked over channels: a round trip instead of a new thread.
(define ask (make-channel))
(define answer (make-channel))
(define worker
  (parameterize ([current-custodian part-custodian])
    (thread (lambda () (let loop () (channel-put answer (part-work (channel-get ask))) (loop))))))
(define (kept-thread i) (channel-put ask i) (channel-get answer))

;; 6. As 5, but the caller also waits on a deadline, as the kernel must.
(define (kept-thread+deadline i)
  (channel-put ask i)
  (sync/timeout 0.05 answer))

;; 7. A fresh custodian for each call, shut down after: the most that entering could cost.
(define (fresh-custodian i)
  (define c (make-custodian part-custodian))
  (begin0 (parameterize ([current-custodian c]) (call-in-nested-thread (lambda () (part-work i))))
          (custodian-shutdown-all c)))

(define ways
  (list (cons "plain call" direct)
        (cons "loop thread, part's custodian" on-loop)
        (cons "nested thread" nested)
        (cons "nested thread, deadline noted" nested+deadline)
        (cons "kept thread, channels" kept-thread)
        (cons "kept thread, channels, timed wait" kept-thread+deadline)
        (cons "nested thread, fresh custodian" fresh-custodian)))

(module+ main
  (printf "Racket ~a, ~a calls each, best of 5\n" (version) n)
  (for ([w (in-list ways)])
    (define us (per-call (cdr w)))
    (printf "~a  ~a us a call, ~a ms for six crossings\n"
            (let ([s (car w)]) (string-append s (make-string (max 0 (- 36 (string-length s))) #\space)))
            (/ (round (* 100 us)) 100.0)
            (/ (round (* 6 us)) 1000.0))))
