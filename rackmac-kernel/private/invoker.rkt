#lang racket/base
;; The one invoker (docs/KERNEL.md §9.2, docs/REDESIGN.md §3.4): the only place an owner's code is entered. It says who is
;; running and who called, takes what crosses into and out of a part, times the call, and turns a failure into a report that
;; names the owner. How a part's code runs, on a thread and under limits of its own, is compartment.rkt's.
;;
;; Also here, because they need each other: telling the reporter, calling a service with its fallback, and unloading an
;; owner (which a part that keeps failing brings on itself).
(require (only-in "awake.rkt" awake-ms) "ambient.rkt" "cell.rkt" "errors.rkt" "grant.rkt" "log.rkt" "narrow.rkt" "registry.rkt" "resolve.rkt"
         "service.rkt" "strikes.rkt" "trace.rkt")
(provide run-outside run-outside-in! kernel-setting call-as-owner owned? owned-owner owned-proc owned-as own crossing takes? watch-call
         failure ended-early at-memory-limit! report! now-ms service-ref call-service call-operation set-provider-aside! unload! bring-in-place-of! bring-providers! turned-off? turn-on!)

;; ---- owned procedures -----------------------------------------------------------------------------

;; role: which limits apply. 'callback (a hook, predicate), 'commit (what filters or hears a change), 'command (a command's body or wrap), 'service
;; (its slot's deadline is checked by service-ref), 'data (decoding, presenting), 'task (off the loop: no limit).
;; kept: the procedure as the kernel holds it (ambient.rkt).
(struct owned (owner role kept)
  #:property prop:object-name (lambda (o) (object-name (owned-proc o)))
  #:property prop:procedure
  (make-keyword-procedure
   (lambda (ks vs self . args) (call-owned self ks vs args))
   (lambda (self . args) (call-owned self '() '() args))))

(define (owned-proc self) (kept-value (owned-kept self)))
(define (make-owned owner role proc) (owned owner role (keep-for owner proc)))
;; The same procedure in another role.
(define (owned-as self role) (owned (owned-owner self) role (owned-kept self)))

;; What a part passes is made fit to cross while its own code is still what runs; what goes into a part is cut down to what
;; that part may see.
(define (call-owned self ks vs args)
  (define o (owned-owner self))
  (define caller (current-owner))
  (define (given v)
    (define crossed (if (held? caller) (crossing v caller) v))
    (if (held? o) (narrow crossed o) crossed))
  (cond
    [(eq? o caller) (keyword-apply (owned-proc self) ks vs args)]
    [else
     (define given-vs (map given vs))
     (define given-args (map given args))
     (call-as-owner o (lambda () (keyword-apply (owned-proc self) ks given-vs given-args))
                    #:role (owned-role self) #:subject (object-name (owned-proc self)))]))

;; An owned procedure takes whatever it is given and passes it on, so what it accepts is asked of the one inside.
(define (takes? p n) (let ([proc (if (owned? p) (owned-proc p) p)]) (and proc (procedure-arity-includes? proc n))))

;; v with every procedure in it owned: v itself, or one inside a list, an immutable hash or a transparent struct. So the
;; registry holds no bare procedure, whatever shape a kind's values have. An owned one keeps its owner. Taking a struct
;; apart and making it again runs its guard, so a part's value is walked while that part's code is what runs.
(define (own v owner role) (walk v (lambda (p) (make-owned owner role p)) values))

;; A part's value as it goes to someone else: owned, and with nothing in it that can still change. A text or a vector that
;; can is copied. A hash or a box is refused: two parts would share it, and a thread that is ended while it uses such a hash
;; can lock it for good. own-it: what stands for a procedure of the part's there.
(define (crossing v owner [own-it (lambda (p) (make-owned owner 'callback p))])
  (walk v own-it
        (lambda (x)
          (cond
            [(string? x) (string->immutable-string x)]
            [(bytes? x) (bytes->immutable-bytes x)]
            [(vector? x) (vector->immutable-vector x)]
            [(or (box? x) (hash? x)) (raise-refused "~a may not hand on a ~a that can still change" (owner-id owner) (if (box? x) "box" "hash"))]
            [else x]))))

;; own-it: from a bare procedure. still: from a value that can change to one that cannot, or the value itself.
(define (walk v own-it still)
  (let walk ([v v])
    (cond
      [(owned? v) v]
      [(procedure? v) (own-it v)]
      [(pair? v)
       (define a (walk (car v)))
       (define d (walk (cdr v)))
       (if (and (eq? a (car v)) (eq? d (cdr v))) v (cons a d))]
      [(or (string? v) (bytes? v) (box? v) (hash? v) (vector? v))
       (define kept (if (immutable? v) v (still v)))
       (cond
         [(not (immutable? kept)) kept]
         [(hash? kept)
          (for/fold ([h kept]) ([(k x) (in-hash kept)])
            (define x* (walk x))
            (if (eq? x x*) h (hash-set h k x*)))]
         [(vector? kept)
          (define new (for/list ([x (in-vector kept)]) (walk x)))
          (if (for/and ([x (in-vector kept)] [y (in-list new)]) (eq? x y)) kept (apply vector-immutable new))]
         [else kept])]
      [(struct? v) (walk-struct v walk)]
      [else v])))
(define (walk-struct v walk)
  (define-values (type skipped?) (struct-info v))
  (cond
    [(or skipped? (not type)) v]   ; opaque: it cannot be taken apart, or it hides something on purpose
    [else
     (define fields (cdr (vector->list (struct->vector v))))
     (define new (map walk fields))
     (if (andmap eq? fields new) v (apply (struct-type-make-constructor type) new))]))

;; ---- calling --------------------------------------------------------------------------------------

(define (call-as-owner o thunk #:role [role 'callback] #:subject [subject #f])
  (define caller (current-owner))
  (define f (and (not (eq? o caller)) (following)))
  (if f
      (call-traced f (owner-id o) role subject (lambda () (enter-owner o caller (noting-thread f thunk) role subject)))
      (enter-owner o caller thunk role subject)))
(define (enter-owner o caller thunk role subject)
  (cond
    [(eq? o caller) (thunk)]
    [(owner-ended? o) (raise-refused "~a is not loaded" (owner-id o))]
    [else
     (define start (awake-ms))
     (define (enter)
       (cond
         [(owner-enter o) => (lambda (into) (into thunk (role-deadline o role) subject))]
         [(held? caller) (call-outside o caller thunk)]
         [else
          (with-handlers ([own-failure? (lambda (e) (raise (failure o subject (exn-message e) e)))])
            (parameterize ([current-owner o] [current-custodian (owner-custodian o)]) (thunk)))]))
     (define clock (let ([v (visit-now)]) (and v (visit-clock v))))
     (define results
       (dynamic-wind (lambda () (when clock (clock-rest! clock)))
                     (lambda () (call-with-values enter list))
                     (lambda () (when clock (clock-go-on! clock)))))
     (when (held? o) (check-time o role subject (- (awake-ms) start)))
     (apply values (if (held? caller) (for/list ([v (in-list results)]) (narrow v caller)) results))]))

;; The kernel's own code, called from a part. It runs outside the part's guard and custodian, on a thread of the kernel's
;; that the caller waits for: should the part be ended meanwhile, the thread is sent a break and not killed half-way. Stop
;; does end it.
;; run-outside: what the window's program puts round such a call, since it may know by other means than the kernel's whose code runs (rackmac-elements/owners.rkt).
(define around (box (lambda (thunk) (thunk))))
(define (run-outside-in! f) (set-box! around f))
(define (run-outside thunk) ((unbox around) thunk))
(define (call-outside o caller thunk)
  (define carry (carrying))
  (define mine (make-custodian kernel-custodian))
  (watch-call mine #:caller-ends? #f
              (lambda (_late? finish! turn? root depth)
                (call-in-kernel
                 (lambda ()
                   (call-in-nested-thread
                    (lambda ()
                      (parameterize ([current-owner o] [current-visit (visit caller (current-thread) #f turn? root depth)])
                        (dynamic-wind void (lambda () (carry (lambda () (run-outside thunk)))) finish!)))
                    mine))))))

;; Runs body, which waits for a nested thread under the custodian `mine`, and has a thread of the kernel's shut that down
;; when the clock runs out or the thread that the chain of calls began on is gone: Racket sends the nested thread no more than
;; a break then. caller-ends?: also when the thread that waits is gone, and at once when the run is stopped, since a part can
;; catch the break. The kernel's own code gets a break and the loop's patience. body is given a thunk that
;; tells whether the clock ran out, one that says the callee is done, and what the visit is made of.
(define deepest 50)
(define (watch-call mine body #:clock [clock #f] #:caller-ends? [caller-ends? #t])
  (define here (current-thread))
  (define v (visit-now))
  (define root (if v (visit-root v) here))
  (define depth (if v (add1 (visit-depth v)) 1))
  (when (> depth deepest) (raise-refused "parts called each other more than ~a deep" deepest))
  (define done (make-semaphore))
  (define late (make-semaphore))
  (define finished (make-semaphore))   ; posted by a callee that goes on without its caller
  (define (end! _) (custodian-shutdown-all mine))
  (define stopped (handle-evt (thread-dead-evt root) end!))
  (define run-stopped (if caller-ends? (handle-evt (run-stopped-evt) end!) never-evt))
  (define left-alone
    (handle-evt (thread-dead-evt here) (if caller-ends? end! (lambda (_) (sync stopped (handle-evt finished end!))))))
  (define (watch)
    (let look ()
      (define left (and clock (clock-left clock)))
      (cond
        [(and left (<= left 0)) (semaphore-post late) (custodian-shutdown-all mine)]
        [else
         ;; The clock stands still while it rests or its thread waits for the processor, so it is looked at again after some time at least.
         (sync (wrap-evt done void)
               stopped
               run-stopped
               left-alone
               (if left (handle-evt (alarm-evt (+ (current-inexact-monotonic-milliseconds) (max 1 (/ (clock-ms clock) 50) left)) #t) (lambda (_) (look))) never-evt))])))
  (call-in-kernel (lambda () (thread watch)))
  (dynamic-wind
   void
   (lambda () (body (lambda () (semaphore-try-wait? late)) (lambda () (semaphore-post finished)) (on-loop?) root depth))
   (lambda ()
     (semaphore-post done)
     (custodian-shutdown-all mine))))

;; The kernel's own exceptions pass through: a refusal is not the owner's failure, and an inner owner's was reported.
(define (own-failure? e) (and (exn:fail? e) (not (exn:fail:kernel? e))))
(define (failure o subject message cause)
  (report! (report 'error o subject message cause))
  (its-exception o message cause))
(define (its-exception o message cause) (exn:fail:kernel:owner (format "~a: ~a" (owner-id o) message) (current-continuation-marks) o cause))

(define (role-deadline o role)
  (define l (owner-limits o))
  (case role
    [(callback) (limits-callback-ms l)]
    ;; What a service does for a command is a part of that command's work, and grows with the document as it does. So does what filters or hears
    ;; its change: the part that keeps Undo was turned off for a long document's (rackmac #1015).
    [(command service commit) (limits-command-ms l)]
    [(data load) (limits-load-ms l)]
    [else #f]))

;; why: 'late or 'memory. clock: the call's, for one that was late.
(define (ended-early o subject why clock)
  (raise
   (cond
     [(eq? why 'memory)
      (unless (at-memory-limit! o subject) (sync (semaphore-peek-evt (owner-ended o))))
      (its-exception o (memory-message o) #f)]
     [else
      (define e (failure o subject (late-message clock) #f))
      (when (>= (strike! (list 'ended (owner-id o)) (now-ms) #:within #f) 3) (turn-off! o subject))
      e])))
(define (late-message clock)
  (define worked (clock-worked clock))
  (if (>= worked (clock-ms clock))
      (format "stopped after ~a ms" (clock-ms clock))
      (format "stopped after ~a ms, of which it worked ~a" (clock-longest clock) (inexact->exact (round worked)))))
(define (memory-message o) (format "stopped at its memory limit of ~a MiB" (quotient (limits-memory (owner-limits o)) (* 1024 1024))))
;; For a part whose custodian was shut down by the limit: tells of it and turns the part off, for the first that finds out, which may be a call into it
;; or the thread that watches over it (compartment.rkt). Gives #f when another did, who is turning it off. When the kernel's own custodian was shut down, all parts end with
;; it and there is nothing to tell (#1010).
(define (at-memory-limit! o subject)
  (cond [(custodian-shut-down? kernel-custodian) #t]
        [(= 1 (strike! (list 'memory o) (now-ms) #:within #f))
         (report! (report 'error o subject (memory-message o) #f))
         (turn-off! o subject)
         #t]
        [else #f]))
(define (turn-off! o subject)
  (strike! (list 'off (owner-id o)) (now-ms) #:within #f)
  (unload! o)
  (report! (report 'error o subject (format "~a was turned off" (owner-id o)) 'turned-off))
  (unless (replaying?) (bring-in-place-of! o)))   ; one that fails while it is brought is not brought again and again
;; Whether the kernel turned the part off in this session. It stays off until the person turns it on again.
(define (turned-off? id) (pair? (strikes-of (list 'off id))))
(define (turn-on! id)
  (when (held? (current-owner)) (raise-refused "~a may not turn a part on" (owner-id (current-owner))))
  (forget-strikes! (list 'off id))
  (forget-strikes! (list 'ended id))
  (forget-strikes! (list 'late-view id))
  (forget-strikes! (list 'failed-view id))
  ;; and what it provided is asked of it again
  (for* ([e (in-list (entries-of (current-registry) 'service-slot))] [key (in-value (list 'provider (entry-key e) id))])
    (forget-strikes! key)
    (forget-strikes! (cons 'set-aside key))))

;; ---- time (§10.2) ---------------------------------------------------------------------------------

(define (soft-limit role)
  (case role
    [(callback commit) (kernel-setting 'kernel.budget.callback-ms 2)]
    [(command) (kernel-setting 'kernel.budget.command-ms 50)]
    [else #f]))
(define (check-time o role subject elapsed)
  (define limit (and (> elapsed 1) (soft-limit role)))
  (when (and limit (> elapsed limit))
    (define count (strike! (list 'slow (owner-id o)) (now-ms)))
    (report! (report 'slow o subject (format "took ~a ms" (inexact->exact (round elapsed)))
                     (and (>= count 3) 'offer-turn-off)))))

;; A setting of the kernel's own, read for everywhere: no extension's narrower value can move a limit.
(define (kernel-setting name default)
  (define r (current-registry))
  (if (newest-entry r 'setting name) (setting-ref name (global-scope-chain r)) default))

;; ---- services (§7.6) ------------------------------------------------------------------------------

;; The implementation in use here, each operation guarded: a provider that raises, breaks the contract or is late gets a
;; strike and the next one answers that call: Rackmac's own for the one the person chose, and then the slot's default. Three
;; strikes in a minute, and the next one answers until the next start. Where none is next, as for a service with a cell, the
;; provider gets no strike: its caller gets the exception, and a late answer is reported.
(define (service-ref name chain)
  (define (usable chain)
    (define-values (slot offers) (offers-for name chain))
    (values slot (filter (lambda (e) (not (set-aside? name e))) offers)))
  (define-values (slot offers)
    (let-values ([(slot offers) (usable chain)])
      (cond
        [(or (pair? offers) (service-slot-default slot)) (values slot offers)]
        [else (bring-provider! name)
              (usable (struct-copy scope-chain chain [registry (current-registry)]))])))
  (define e (and (pair? offers) (car offers)))
  (define default
    (if (and e (pair? (cdr offers))) (provider-implementation (entry-value (cadr offers))) (service-slot-default slot)))
  (define implementation (if e (provider-implementation (entry-value e)) default))
  (unless implementation (raise-unknown "nothing provides the service ~a now" name))
  (define ((guarded op f fallback) . args) (call-operation name slot e op f fallback args))
  (cond
    [(procedure? implementation) (guarded name implementation default)]
    [(hash? implementation)
     (for/hasheq ([(op f) (in-hash implementation)]) (values op (guarded op f (and default (hash-ref default op #f)))))]
    [else implementation]))

;; A service that only parts provide and that none provides now, because the part was ended or never loaded, is given to the one
;; Rackmac ships. A thread of the kernel's does it, so that it is done whole when whoever needed it is stopped or late; the others wait
;; for it, and find it done. While it is done, or calls are played again, nobody waits: that would be for itself.
(define bringing (make-semaphore 1))
(define (bring-provider! name) (unless (replaying?) (cond [(start-bringing name) => sync]) (void)))
;; At once for all that lack one, and without waiting. Nobody may ever call a service whose part had the only commands that do, as Undo is.
(define (bring-providers!)
  (for ([e (in-list (entries-of (current-registry) 'shipped-provider))]) (start-bringing (entry-key e))))
;; After the kernel ended o: when that was the person's copy of a shipped part, that part is back, and what else nobody provides now.
(define (bring-in-place-of! o)
  (define e (and (not (eq? (owner-from o) 'shipped)) (newest-entry (current-registry) 'shipped-part (owner-id o))))
  (define (bring)
    (parameterize ([current-provenance (provenance 'kernel #f (current-inexact-milliseconds) #t)])
      (with-handlers ([exn:fail? (lambda (x) (report! (report 'error kernel-owner (owner-id o) (format "Rackmac's own part could not take over: ~a" (exn-message x)) x)))])
        ((entry-value e)))))
  (when e (void (call-in-kernel (lambda () (thread (lambda () (call-with-semaphore bringing bring)))))))
  (bring-providers!))
;; The thread that does it, or #f when Rackmac ships none.
(define (start-bringing name)
  (define e (newest-entry (current-registry) 'shipped-provider name))
  (define (provided?)
    (define-values (slot offers) (offers-for name (global-scope-chain (current-registry))))
    (if (service-slot-cell slot) (pair? offers) (ormap shipped-offer? offers)))
  (define (bring)
    (parameterize ([current-provenance (provenance 'kernel #f (current-inexact-milliseconds) #t)])
      (with-handlers ([exn:fail? (lambda (x)
                                   (report! (report 'error kernel-owner name (format "Rackmac's own provider could not take over: ~a" (exn-message x)) x)))])
        (unless (provided?) ((entry-value e))))))
  (and e (call-in-kernel (lambda () (thread (lambda () (call-with-semaphore bringing bring)))))))
(define (replaying?) (let ([from (current-provenance)]) (and from (provenance-replayed? from))))

;; One call. The caller's grants are looked at first, then the call is kept if a provider is on trial, before the part is
;; entered: so one that the part hangs in is kept too.
(define (call-operation name slot e op f fallback given)
  (define caller (current-owner))
  (define how (operation-of slot op))
  (define args (if (held? caller) (for/list ([v (in-list given)]) (crossing v caller)) given))
  (check-may-call caller name how op e args)
  (define cell (service-slot-cell slot))
  (define kept? (and cell (operation-kept? how)))
  ;; What a listener answered the first time was kept as well, and is played in its turn.
  (when (and kept? (replaying?)) (raise-refused "~a: earlier changes are being made again" name))
  (define from (if kept? (provenance (owner-id caller) (current-run-id) (current-inexact-milliseconds) #f) (current-provenance)))
  (when (and kept? (eq? 'ask (cell-keep-call! cell (service-call op args from))))
    (report! (report 'info (entry-owner e) name "it is still on trial: accept it, or go back to the one before" 'on-trial)))
  (cond
    [(or (not e) (set-aside? name e)) (apply (or fallback f) args)]
    [else
     ;; Only what the call itself did counts: neither the collector's time (#958), nor that of other threads and programs which ran meanwhile. One that
     ;; waits, as for a file or a lock, takes no time of its own, so it is late when it was away for many times as long.
     (define (own-time) (- (current-process-milliseconds (current-thread)) (current-gc-milliseconds)))
     (define (clock) (- (awake-ms) (current-gc-milliseconds)))
     (define-values (start own-start) (values (clock) (own-time)))
     (define outcome (with-handlers ([exn:fail? (lambda (x) x)]) (call-with-values (lambda () (if kept? (parameterize ([current-provenance from]) (apply f args)) (apply f args))) list)))
     (define deadline (service-slot-deadline slot))
     (define late? (or (> (- (own-time) own-start) deadline) (> (- (clock) start) (* 10 deadline))))
     ;; A refusal is an answer, such as that there is no such document, and no failure of the provider's.
     (define failed? (and (exn? outcome) (not (exn:fail:kernel:refused? outcome))))
     (cond
       [(not fallback) (when late? (report! (report 'slow (entry-owner e) name (format "~a was late at ~a" (provider-name (entry-value e)) op) #f)))]
       [(or late? failed?) (provider-strike! name e op (if (exn? outcome) (exn-message outcome) "it was late"))])
     (cond [(not (exn? outcome)) (apply values outcome)]
           [(and failed? fallback) (apply fallback args)]
           [else (raise outcome)])]))

;; A part may call what it was given, or what the service leaves to anyone; or it hands over, as the first argument, a handle
;; that the service made for this operation. The provider itself needs nothing.
(define (check-may-call caller name how op e args)
  (define needs (or (operation-needs how) (name-request 'call 'service name)))
  (unless (or (not (held? caller)) (eq? needs 'anyone) (holds? caller needs)
              (and e (same-owner? caller (entry-owner e)))
              (and (pair? args) (handle? (car args)) (handle-opens? (car args) name op)))
    (need! caller needs (format "ask the service ~a for ~a" name op))))

(define (provider-key name e) (list 'provider name (provider-name (entry-value e))))
(define (set-aside? name e) (pair? (strikes-of (cons 'set-aside (provider-key name e)))))

;; For the window's program, when what a provider gave cannot be used, such as a view that could not be made: the one that
;; answers there now is passed over until the next start, and the next one answers.
(define (set-provider-aside! name chain why)
  (define-values (_slot offers) (offers-for name chain))
  (define e (for/first ([e (in-list offers)] #:unless (set-aside? name e)) e))
  (when e
    (strike! (cons 'set-aside (provider-key name e)) (now-ms) #:within #f)
    (report! (report 'error (entry-owner e) name (format "~a was set aside until the next start: ~a" (provider-name (entry-value e)) why) 'set-aside))))

(define (provider-strike! name e operation why)
  (define key (provider-key name e))
  (define count (strike! key (now-ms)))
  (define set-aside? (>= count 3))
  (when set-aside? (strike! (cons 'set-aside key) (now-ms) #:within #f))
  (report! (report 'error (entry-owner e) name
                   (if set-aside?
                       (format "~a was set aside until the next start: ~a" (provider-name (entry-value e)) why)
                       (format "~a failed at ~a: ~a" (provider-name (entry-value e)) operation why))
                   (and set-aside? 'set-aside))))

;; Runs what the kernel asks for by itself, while a part's code is what runs.
(define (as-kernel thunk) (call-as-owner kernel-owner thunk #:subject 'kernel))

(define (global-service name)
  (service-ref name (global-scope-chain (current-registry))))
;; Asks a service for one of its operations, or for the only thing it does.
(define (call-service service operation . arguments)
  (define implementation (global-service service))
  (define f (if (hash? implementation)
                (hash-ref implementation operation (lambda () (raise-unknown "the service ~a has no operation ~a" service operation)))
                implementation))
  (apply f arguments))

;; Milliseconds, from the clock service. Before the slots are registered, and inside a failing clock, the machine's.
(define (now-ms)
  (if (or (in-clock?) (not (newest-entry (current-registry) 'service-slot 'clock)))
      (current-inexact-milliseconds)
      (as-kernel (lambda () (parameterize ([in-clock? #t]) ((global-service 'clock)))))))

;; Tells the reporter. A reporter that fails, or a report made while reporting, goes to the kernel's log. It is the kernel
;; that tells, whoever was running.
;; keep?: whether recent-reports has it, where what went wrong in a part is looked up.
(define (report! r #:keep? [keep? #t])
  (when keep? (keep-report! r))
  (cond
    [(or (in-report?) (not (newest-entry (current-registry) 'service-slot 'reporter))) (log-report r)]
    [else
     (with-handlers ([exn:fail? (lambda (e) (log-report r) (log-kernel-problem "the reporter failed: ~a" (exn-message e)))])
       ;; Telling is no part of the run, which may be the one that was stopped.
       (as-kernel (lambda () (parameterize ([in-report? #t] [current-run #f]) ((global-service 'reporter) r)))))])
  (void))
(define (log-report r)
  (log-kernel-problem "~a: ~a~a: ~a" (report-level r) (owner-id (report-owner r))
                      (if (report-subject r) (format " (~a)" (report-subject r)) "") (report-message r)))

;; ---- unloading (§9.3) -----------------------------------------------------------------------------

;; Undo actions run first, newest first, while the owner can still run. The rest is done by a thread of the kernel's, also when
;; whoever asked is ended meanwhile, so no owner is left half unloaded: its entries and those of the kinds it defined go in
;; one step; then its tasks are told (task.rkt); then its custodian ends its threads, ports and timers. A second call finds
;; nothing to do.
;;
;; No parallel thread is ever under an owner's custodian: shutting one down under such a thread can stop Racket for good, and
;; a memory limit does it with no warning (#935, rally #396).
(define (unload! o)
  (define asker (current-thread))
  (define undone (make-semaphore))
  (define finisher
    (call-in-kernel (lambda () (thread (lambda () (sync undone (thread-dead-evt asker)) (finish-unloading! o))))))
  (dynamic-wind
   void
   (lambda () (unless (owner-ended? o) (run-undo-actions o)))
   (lambda () (semaphore-post undone)))
  (void (sync finisher)))

(define (run-undo-actions o)
  (for ([e (in-list (owner-entries-in (current-registry) o))] #:when (eq? (entry-kind e) 'undo-action))
    (with-handlers ([exn:fail:kernel:owner? void]   ; reported by the invoker
                    [exn:fail? (lambda (x) (report! (report 'error o (entry-key e) (format "undo failed: ~a" (exn-message x)) x)))])
      ((entry-value e)))))

(define (finish-unloading! o)
  (define orphans
    (registry-swap!
     (lambda (r)
       (define mine (owner-entries-in r o))
       (define kinds (for/list ([e (in-list mine)] #:when (eq? (entry-kind e) 'kind)) (entry-key e)))
       (define others (for*/list ([k (in-list kinds)] [e (in-list (entries-of r k))] #:unless (eq? (entry-owner e) o)) e))
       (values (if (and (null? mine) (null? others)) r (registry-remove r (append mine others))) others))))
  (semaphore-post (owner-ended o))
  (custodian-shutdown-all (owner-custodian o))
  (for ([e (in-list orphans)])
    (report! (report 'info (entry-owner e) (entry-key e)
                     (format "~a ~a was removed: ~a, which defined ~a, was unloaded" (entry-kind e) (entry-key e) (owner-id o) (entry-kind e))
                     e))))
