#lang racket/base
;; Who is running, for whom, and in which run (docs/KERNEL.md §2 rule 4, §9.1). Only kernel modules can set any of it: the
;; public modules export readers.
(require (only-in "awake.rkt" awake-ms))
(provide background (struct-out owner) (struct-out limits) default-limits kernel-custodian kernel-owner person-owner
         held? same-owner? owner-ended? owner-rank current-owner keep-for kept-value
         (struct-out active-run) current-run run-stopped-evt call-in-kernel
         (struct-out visit) current-visit visit-now caller-now call-on-loop-thread loop-thread? on-loop? call-abandoned?
         make-clock clock-ms clock-longest clock-worked clock-passed clock-left clock-running? clock-rest! clock-go-on!
         (struct-out provenance) current-provenance current-run-id commit-depth filtering? in-report? in-clock? carrying)

;; id: symbol; a part's is its manifest's. from: 'kernel, 'person, 'installed or 'shipped: where the code came from, which
;; orders entries and is no measure of power. source: a path or #f. custodian: owns every thread and port of the owner's
;; code. grants: request -> grant (grant.rkt). enter: the one way into a part's code, (thunk milliseconds subject) -> any;
;; #f for the kernel and the person, which are not held to a list. ended: posted when it is ended on purpose, which tells
;; that from the memory limit.
(struct owner (id from source custodian limits grants enter ended)
  #:authentic
  #:property prop:custom-write (lambda (o port mode) (fprintf port "#<owner:~a>" (owner-id o))))

;; memory: bytes. The rest are milliseconds: a callback, a command's body, loading.
(struct limits (memory callback-ms command-ms load-ms) #:transparent)
(define default-limits (limits (* 256 1024 1024) 100 2000 10000))

;; Whether the owner is a part, and so held to its grants and limits.
(define (held? o) (and (owner-enter o) #t))
;; While a part is replaced by a newer copy of itself both are loaded, under one name.
(define (same-owner? a b) (or (eq? a b) (eq? (owner-id a) (owner-id b))))
(define (owner-ended? o) (custodian-shut-down? (owner-custodian o)))

;; What the kernel holds of a part's, such as its procedures and its namespace, it holds in a box of the part's custodian. What two custodians reach
;; is charged to the one above, so by a bare reference all that the part keeps would be charged to the kernel, and to no limit (#947). The value
;; is #f once the part has ended.
(define (keep-for o v) (if (held? o) (make-custodian-box (owner-custodian o) v) v))
(define (kept-value k) (if (custodian-box? k) (custodian-box-value k) k))

;; The kernel's threads and places belong to this custodian, never to whoever first needed one (#866).
(define kernel-custodian (make-custodian))
;; What a kernel thread starts with is what held when the kernel was loaded, so none inherits a part's owner, security
;; guard or run from the caller that happened to start it.
(define kernel-parameterization (current-parameterization))
(define (call-in-kernel thunk)
  (call-with-parameterization kernel-parameterization
                              (lambda () (parameterize ([current-custodian kernel-custodian]) (thunk)))))

(define kernel-owner (owner 'kernel 'kernel #f kernel-custodian default-limits (hash) #f (make-semaphore)))
;; Whose the lines of the settings document are. No code runs as the person: a person's own code is a part.
(define person-owner (owner 'person 'person #f (make-custodian kernel-custodian) default-limits (hash) #f (make-semaphore)))

;; Who wins at equal scope (§8.4): what the person set, the person's own parts, installed ones, then shipped ones.
(define (owner-rank o)
  (cond [(eq? o person-owner) 3]
        [else (case (owner-from o) [(person) 2] [(installed) 1] [else 0])]))

(define current-owner (make-parameter kernel-owner))

;; The run in progress: its number, its command's name, 'person or #f (§4.2), its document, and an event that is
;; ready once the run has been stopped, which its tasks watch.
(struct active-run (id command event document stopped) #:authentic)
(define current-run (make-parameter #f))
(define (run-stopped-evt) (let ([r (current-run)]) (if r (active-run-stopped r) never-evt)))

;; Where a call that changes a service's cell came from: who asked, in which run, and when, in milliseconds. replayed?: whether
;; it is played again after a trial; then these are what they were the first time, so that the same calls give the same values.
(struct provenance (caller run time replayed?) #:transparent)
(define current-provenance (make-parameter #f))
(define (current-run-id) (let ([r (current-run)]) (and r (active-run-id r))))

;; ---- one call into another owner's code -----------------------------------------------------------

;; caller: the owner that called. thread: the one the callee runs on. A thread the callee starts inherits the parameter and
;; is not in the call, so what a visit says is true only on its own thread (visit-now). clock: the callee's time, or #f.
;; turn?: whether the call has the loop's turn. root: the thread that the whole chain of calls began on. depth: its length.
(struct visit (caller thread clock turn? root depth) #:authentic)
(define current-visit (make-parameter #f))
(define (visit-now)
  (define v (current-visit))
  (and v (eq? (visit-thread v) (current-thread)) v))
;; Who called the code that is running, or #f outside a call.
(define (caller-now) (let ([v (visit-now)]) (and v (visit-caller v))))

;; Which thread is the loop's: a cell no other thread inherits. What a part does in a call from the loop happens in the
;; loop's turn too, on a thread that the loop waits for.
(define loop-cell (make-thread-cell #f))
(define (loop-thread?) (thread-cell-ref loop-cell))
(define (call-on-loop-thread thunk) (thread-cell-set! loop-cell #t) (thunk))
(define (on-loop?) (let ([v (visit-now)]) (if v (visit-turn? v) (loop-thread?))))

;; Whether the thread that the chain of calls began on is gone, so that nobody waits for the code that is running.
(define (call-abandoned?) (let ([v (visit-now)]) (and v (thread-dead? (visit-root v)))))

;; The time a call has left. It rests while another owner's code runs, which has a time of its own: so nobody pays for
;; another's slowness, and no deadline ends another's work half-way. Written only by the thread of the call.
;; What counts is the time that the call's thread worked, and not that of other threads and programs that had the processor meanwhile, so that a
;; busy computer ends no call (#941). One that waits works no time at all, so it ends when `longest` has passed, by a clock that stands still while
;; the computer sleeps.
;; A collection of memory stops everything and is rarely the doing of the one who is called, so none of its time is work: one in a large program takes several times what a
;; callback has (#1023). Of what passes at least half counts, so one that does nothing but fill the memory ends when `longest` has passed twice.
(struct clock (ms longest state) #:authentic)   ; state: a box of a tally
;; thread: whose work counts, #f before there is one. passed, worked, collected: until it last rested or went on. since: the readings of then, or #f
;; while it rests.
(struct tally (thread passed worked collected since) #:authentic)
(struct reading (now work collections) #:authentic)
(define (read-now thread) (reading (awake-ms) (if thread (current-process-milliseconds thread) 0) (current-gc-milliseconds)))
(define (tally-now c)
  (define t (unbox (clock-state c)))
  (define since (tally-since t))
  (cond [since (define r (read-now (tally-thread t)))
               (tally (tally-thread t)
                     (+ (tally-passed t) (- (reading-now r) (reading-now since)))
                     (+ (tally-worked t) (- (reading-work r) (reading-work since)))
                     (+ (tally-collected t) (- (reading-collections r) (reading-collections since)))
                     r)]
        [else t]))
(define (passed-in t) (max (/ (tally-passed t) 2) (- (tally-passed t) (tally-collected t))))
;; A thread's time is the whole program's while it runs, so with places at work it can be more than what passed.
(define (worked-in t) (min (passed-in t) (max 0 (- (tally-worked t) (tally-collected t)))))

(define waiting-times 10)         ; how many times as long as it may work a call may take, when it waits
(define longest-wait-ms 10000)    ; and never longer than this, but for one that may work longer
(define (make-clock ms) (clock ms (max ms (min longest-wait-ms (* waiting-times ms))) (box (tally #f 0 0 0 (read-now #f)))))
(define (clock-worked c) (worked-in (tally-now c)))
(define (clock-passed c) (passed-in (tally-now c)))
(define (clock-left c)
  (define t (tally-now c))
  (min (- (clock-ms c) (worked-in t)) (- (clock-longest c) (passed-in t))))
(define (clock-running? c) (and (tally-since (unbox (clock-state c))) #t))
(define (clock-rest! c)
  (define t (tally-now c))
  (set-box! (clock-state c) (tally (tally-thread t) (tally-passed t) (tally-worked t) (tally-collected t) #f)))
;; Also at the start: from here on, what the current thread does counts.
(define (clock-go-on! c)
  (define t (tally-now c))
  (define mine (current-thread))
  (set-box! (clock-state c) (tally mine (tally-passed t) (tally-worked t) (tally-collected t) (read-now mine))))

;; ---- what goes along into a part ------------------------------------------------------------------

;; A part's code starts from a parameterization of its own. These still hold inside it.
(define commit-depth (make-parameter 0))   ; commits inside listeners
(define filtering? (make-parameter #f))
(define in-report? (make-parameter #f))
(define in-clock? (make-parameter #f))
;; Gives a procedure that calls a thunk with them as they are now.
(define (carrying)
  (define-values (run from depth filter? report? clock?)
    (values (current-run) (current-provenance) (commit-depth) (filtering?) (in-report?) (in-clock?)))
  (lambda (thunk)
    (parameterize ([current-run run] [current-provenance from] [commit-depth depth] [filtering? filter?] [in-report? report?] [in-clock? clock?])
      (thunk))))

;; Racket shares its processor between the threads and groups at one level, so all that works in the background on ordinary threads, a part's own threads and the
;; tasks that call its code, together takes one thread's turns from the loop, however many there are (#1085).
(define background (make-thread-group))
