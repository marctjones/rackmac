#lang racket/base
;; Which parts run in a program of their own, in the system's sandbox (docs/PARTS-APART.md): those that somebody else made. The kernel has no such programs. The program with the window
;; says how one is started (run-apart-with!), and until then each part runs in Rackmac.
;;
;; In that program there is a kernel too, which loads the part. Its doors and what it asks to have run go to Rackmac (doors-elsewhere!).
(require racket/match "ambient.rkt" "errors.rkt" "grant.rkt")
(provide run-apart-with! apart-problem starts-apart lacks-apart runs-apart? inside-request let-inside?
         doors-elsewhere! elsewhere door-elsewhere)

(define (only-kernel who) (when (held? (current-owner)) (raise-refused "~a: ~a may not" who (owner-id (current-owner)))))

;; problem: gives why this system has no such programs, or #f. start: (owner path hash requests enter) starts the one for a part that is loaded under this owner, and returns. requests: what the
;; part was given. enter: calls a procedure as the part, as its own start is called.
(struct starter (problem start))
(define how (box #f))
(define (run-apart-with! #:problem problem #:start start) (only-kernel 'run-apart-with!) (set-box! how (starter problem start)))
;; Why a stranger's part cannot run apart here, in words, or #f when it does.
(define (apart-problem)
  (define s (unbox how))
  (if s ((starter-problem s)) "this program starts no others for parts"))
(define (starts-apart) (starter-start (unbox how)))

;; Those of the requests that nothing in another program can be given.
(define (lacks-apart requests)
  (filter (match-lambda
            [(list (or 'file 'folder 'network 'program 'environment 'clipboard-read 'open-with-system) _ ...) #f]
            ['(view data) #f]
            [_ #t])
          requests))

;; What an approval has beside the requests when the person said that the part may run inside Rackmac all the same.
(define inside-request '(inside))
(define (let-inside? grants) (and (member inside-request grants) #t))
;; place: what its manifest says. own?: it is the person's own, which runs apart only when its manifest says so.
(define (runs-apart? place own? grants)
  (and (or (eq? place (quote process)) (not (or own? (let-inside? grants))))
       (not (apart-problem))))

;; ---- in the program of a part's own ------------------------------------------------------------------

;; Called with a door's name and its arguments in place of what the door does, or with 'ask-for-command.
(define there (box #f))
(define (doors-elsewhere! f) (only-kernel 'doors-elsewhere!) (set-box! there f))
(define (elsewhere) (unbox there))
(define-syntax-rule (door-elsewhere (name argument ...) body ...)
  (let ([f (unbox there)]) (if f (f 'name argument ...) (let () body ...))))
