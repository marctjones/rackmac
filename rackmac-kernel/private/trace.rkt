#lang racket/base
;; Following one command (rackmac #686): each call from one owner's code into another's that it makes, how long each took, and in which functions the time went.
;; The invoker tells of the calls (invoker.rkt) and the loop of the command (loop.rkt). Nothing is kept, and a call costs one look into a box, while none is followed.
(require racket/list "ambient.rkt")
(provide (struct-out traced-call) (struct-out traced-place) (struct-out trace) follow-next! stop-following! call-followed following call-traced noting-thread)

;; owner: an id. role: as in invoker.rkt. subject: what was called, a symbol or #f. depth: 0 for what the command's run called itself.
;; own-ms: without the calls it made. failed?: it raised, or was ended.
(struct traced-call (owner role subject depth ms own-ms failed?) #:transparent)
;; A function that was seen running. ms: how long about, from the share of the looks that found it innermost; all-ms: also with what it called.
(struct traced-place (name site ms all-ms) #:transparent)
;; calls: in the order they began. left-out: how many more there were.
(struct trace (command ms calls left-out places) #:transparent)

(define most-calls 5000)
(define between-looks 0.001)     ; seconds

;; run: the id of the run. thread: the one it runs on. state: a box of a state. done: posted when the run has ended.
(struct followed (run thread state done) #:authentic)
;; open: the calls that have not ended, the innermost first. ended: from its number to a traced-call. next: the number of the next call. threads: on which each open one runs, the innermost
;; first, each in a list of its own. looks: how many. seen: from a function to how often it was innermost, and how often it was there at all.
(struct state (open ended next threads looks seen) #:authentic)
(struct open-call (number began inner-ms) #:authentic)

(define wanted (box #f))         ; for the next command: (cons which? tell), or #f
(define now-followed (box #f))   ; a followed, or #f

(define (ms-now) (current-inexact-monotonic-milliseconds))
;; The one update of a box. change: gives the new value, and what is answered.
(define (update! b change)
  (define old (unbox b))
  (define-values (new answer) (change old))
  (if (box-cas! b old new) answer (update! b change)))

;; which?: from a command's name to whether it is the one. tell: given the trace, on a thread of its own, when the command has ended.
(define (follow-next! which? tell) (update! wanted (lambda (_) (values (cons which? tell) (void)))))
(define (stop-following!) (update! wanted (lambda (_) (values #f (void)))))

;; Runs the thunk, which is the run of the command, and follows it when that was asked for.
(define (call-followed run command thunk)
  (define tell (and (unbox wanted) (update! wanted (lambda (w) (if (and w ((car w) command)) (values #f (cdr w)) (values w #f))))))
  (cond
    [tell
     (define f (followed run (current-thread) (box (state '() (hasheqv) 0 '() 0 (hash))) (make-semaphore)))
     (define began (ms-now))
     (update! now-followed (lambda (_) (values f (void))))
     (call-in-kernel (lambda () (thread (lambda () (look-on f) (tell (made f command began))))))
     (dynamic-wind void thunk (lambda () (semaphore-post (followed-done f))))]
    [else (thunk)]))

;; What the current code is followed by, or #f.
(define (following)
  (define f (unbox now-followed))
  (and f (eqv? (current-run-id) (followed-run f)) f))

;; Makes the call that the thunk is, and keeps how long it took.
(define (call-traced f owner role subject thunk)
  (define began (ms-now))
  (define number
    (update! (followed-state f)
             (lambda (s) (values (struct-copy state s [open (cons (open-call (state-next s) began 0.0) (state-open s))] [next (add1 (state-next s))]) (state-next s)))))
  (define (end! failed?)
    (define ms (- (ms-now) began))
    (update! (followed-state f)
             (lambda (s)
               (define mine (findf (lambda (c) (eqv? number (open-call-number c))) (state-open s)))
               (define others (remq mine (state-open s)))
               (define outer (if (pair? others) (cons (struct-copy open-call (car others) [inner-ms (+ ms (open-call-inner-ms (car others)))]) (cdr others)) '()))
               (define its (traced-call owner role subject (length others) ms (max 0.0 (- ms (open-call-inner-ms mine))) failed?))
               (values (struct-copy state s [open outer] [ended (if (< number most-calls) (hash-set (state-ended s) number its) (state-ended s))]) (void)))))
  (define results (with-handlers ([(lambda (_) #t) (lambda (e) (end! #t) (raise e))]) (call-with-values thunk list)))
  (end! #f)
  (apply values results))

;; A thunk that does the same, on whichever thread, and says meanwhile that this thread is where the work is.
(define ((noting-thread f thunk))
  (define mine (list (current-thread)))
  (define (change-threads! change) (update! (followed-state f) (lambda (s) (values (struct-copy state s [threads (change (state-threads s))]) (void)))))
  (dynamic-wind
   (lambda () (change-threads! (lambda (all) (cons mine all))))
   thunk
   (lambda () (change-threads! (lambda (all) (remq mine all))))))

;; ---- in which functions -----------------------------------------------------------------------------

;; Looks again and again at what the innermost thread is doing, until the run has ended or was stopped, which kills its thread.
(define (look-on f)
  (cond
    [(sync/timeout between-looks (followed-done f) (thread-dead-evt (followed-thread f)))
     (update! now-followed (lambda (now) (values (if (eq? now f) #f now) (void))))]
    [else
     ;; one that was ended with its part does not say so
     (define working (or (for/first ([t (in-list (state-threads (unbox (followed-state f))))] #:unless (thread-dead? (car t))) (car t)) (followed-thread f)))
     (define functions (continuation-mark-set->context (continuation-marks working)))
     (when (pair? functions)
       (update! (followed-state f)
                (lambda (s)
                  (define seen
                    (for/fold ([seen (state-seen s)]) ([p (in-list (remove-duplicates functions))])
                      (define before (hash-ref seen p '(0 . 0)))
                      (hash-set seen p (cons (+ (car before) (if (eq? p (car functions)) 1 0)) (add1 (cdr before))))))
                  (values (struct-copy state s [looks (add1 (state-looks s))] [seen seen]) (void)))))
     (look-on f)]))

(define (made f command began)
  (define ms (- (ms-now) began))
  (define s (unbox (followed-state f)))
  (define each (if (zero? (state-looks s)) 0.0 (/ ms (state-looks s))))
  (trace command ms
         (map cdr (sort (hash->list (state-ended s)) < #:key car))
         (max 0 (- (state-next s) most-calls))
         (sort (for/list ([(p n) (in-hash (state-seen s))]) (traced-place (car p) (cdr p) (* each (car n)) (* each (cdr n))))
               > #:key traced-place-ms)))
