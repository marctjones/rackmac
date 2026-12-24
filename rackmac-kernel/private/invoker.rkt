#lang racket/base
;; The one invoker (docs/KERNEL.md §9.2, docs/TRUST.md §10.1): the only place an owner's code is entered. It sets who is
;; running and whose custodian pays, times the call, and turns a failure into a report that names the owner. A confined
;; owner's code runs on a thread of its own, which a deadline, Stop or the memory limit ends whatever it does.
;;
;; Also here, because they need each other: telling the reporter, calling a service with its fallback, and unloading an
;; owner (which a confined owner that keeps failing brings on itself).
(require racket/match (only-in racket/path normalize-path) racket/string
         "ambient.rkt" "errors.rkt" "log.rkt" "registry.rkt" "resolve.rkt" "kstate.rkt" "service.rkt" "strikes.rkt" "library-roots.rkt")
(provide kernel-setting call-as-owner (struct-out owned) own takes? current-door door-call
         failure ended-early report! now-ms service-ref unload! turned-off?)

;; ---- owned procedures -----------------------------------------------------------------------------

;; role: which limits apply. 'callback (a listener, filter, hook, predicate), 'command (a command's body or wrap), 'service
;; (its slot's deadline is checked by service-ref), 'data (decoding, presenting), 'task (off the loop: no limit).
(struct owned (owner role proc)
  #:property prop:object-name (lambda (o) (object-name (owned-proc o)))
  #:property prop:procedure
  (make-keyword-procedure
   (lambda (ks vs self . args) (call-as-owner (owned-owner self) (lambda () (keyword-apply (owned-proc self) ks vs args))
                                              #:role (owned-role self) #:subject (object-name (owned-proc self))))
   (lambda (self . args) (call-as-owner (owned-owner self) (lambda () (apply (owned-proc self) args))
                                        #:role (owned-role self) #:subject (object-name (owned-proc self))))))

;; An owned procedure takes whatever it is given and passes it on, so what it accepts is asked of the one inside.
(define (takes? p n) (procedure-arity-includes? (if (owned? p) (owned-proc p) p) n))

;; v with every procedure in it owned: v itself, or one inside a list, an immutable hash or a transparent struct. So the
;; registry holds no bare procedure, whatever shape a kind's values have. An owned one keeps its owner.
(define (own v owner role)
  (let walk ([v v])
    (cond
      [(owned? v) v]
      [(procedure? v) (owned owner role v)]
      [(pair? v)
       (define a (walk (car v)))
       (define d (walk (cdr v)))
       (if (and (eq? a (car v)) (eq? d (cdr v))) v (cons a d))]
      [(and (hash? v) (immutable? v))
       (for/fold ([h v]) ([(k x) (in-hash v)])
         (define x* (walk x))
         (if (eq? x x*) h (hash-set h k x*)))]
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

;; While a confined body runs on its own thread, the thread that waits for it serves its requests, so that commit! still
;; happens on the loop's thread. The door is the channel; #f means there is nobody to ask.
(define current-door (make-parameter #f))
(define (door-call door thunk)
  (define answer (make-channel))
  (channel-put door (cons thunk answer))
  (match (channel-get answer)
    [(cons 'values vs) (apply values vs)]
    [(cons 'raise e) (raise e)]))
(define (outcome-of thunk)
  (with-handlers ([(lambda (e) (not (exn:break? e))) (lambda (e) (cons 'raise e))])
    (cons 'values (call-with-values thunk list))))

(define (call-as-owner o thunk #:role [role 'callback] #:subject [subject #f])
  (cond
    [(eq? o (current-owner)) (thunk)]
    [(custodian-shut-down? (owner-custodian o)) (raise-refused "~a is not loaded" (owner-id o))]
    ;; Another owner's code, called from a confined one, runs where the caller waits: not under the caller's guard,
    ;; memory limit and deadline, which are not its own.
    [(current-door) => (lambda (door) (door-call door (lambda () (call-as-owner o thunk #:role role #:subject subject))))]
    [(eq? o kernel-owner) (parameterize ([current-owner o] [current-custodian kernel-custodian]) (thunk))]
    [else
     (define start (current-inexact-monotonic-milliseconds))
     (define (guarded)
       (with-handlers ([own-failure? (lambda (e) (raise (failure o subject (exn-message e) e)))])
         (if (eq? (owner-layer o) 'confined)
             (call-confined o thunk role subject)
             (parameterize ([current-owner o] [current-custodian (owner-custodian o)]) (thunk)))))
     (call-with-values guarded
                       (lambda results
                         (check-time o role subject (- (current-inexact-monotonic-milliseconds) start))
                         (apply values results)))]))

;; The kernel's own exceptions pass through: a refusal is not the owner's failure, and an inner owner's was reported.
(define (own-failure? e) (and (exn:fail? e) (not (exn:fail:kernel? e))))
(define (failure o subject message cause)
  (report! (report 'error o subject message cause))
  (exn:fail:kernel:owner (format "~a: ~a" (owner-id o) message) (current-continuation-marks) o cause))

;; ---- confined owners ------------------------------------------------------------------------------

;; The caller waits; a guard thread of the kernel's watches the worker. It ends the worker at the deadline, when the caller
;; is stopped (a break posts `cancel`) and when the caller itself is killed. kill-thread cannot be caught or disabled.
(define (call-confined o thunk role subject)
  (define door (make-channel))
  (define result (make-channel))
  (define cancel (make-semaphore))
  (define caller (current-thread))
  (define deadline (role-deadline o role))
  (define run (current-run))   ; the worker's thread starts from the kernel's own parameters
  (define (work)
    (parameterize ([current-owner o] [current-run run] [current-door door] [current-security-guard (confined-guard o role)])
      (define outcome (outcome-of thunk))
      (channel-put result outcome)))
  (define (guard-worker)
    (define worker (parameterize ([current-custodian (owner-custodian o)]) (thread work #:pool (and (eq? role 'task) 'own))))
    (define ended
      (sync (handle-evt (thread-dead-evt worker) (lambda (_) 'ended))
            (handle-evt (thread-dead-evt caller) (lambda (_) 'cancelled))
            (handle-evt cancel (lambda (_) 'cancelled))
            (if deadline (handle-evt (alarm-evt (+ (current-inexact-milliseconds) deadline)) (lambda (_) 'late)) never-evt)))
    (kill-thread worker)
    (define why (cond [(custodian-shut-down? (owner-custodian o)) 'memory] [else ended]))
    (unless (eq? ended 'cancelled) (sync result-taken (channel-put-evt result (cons 'ended why)) (thread-dead-evt caller))))
  (define result-taken (make-semaphore))
  (call-in-kernel (lambda () (thread guard-worker)))
  (define outcome
    (with-handlers ([exn:break? (lambda (e) (semaphore-post cancel) (raise e))])
      (let serve ()
        (match (sync door result)
          [(cons (? procedure? request) answer) (channel-put* answer (outcome-of request)) (serve)]
          [outcome outcome]))))
  (semaphore-post result-taken)
  (match outcome
    [(cons 'values vs) (apply values vs)]
    [(cons 'raise e) (raise e)]
    [(cons 'ended why) (ended-early o subject why deadline)]))
;; The one asking may have been killed while its request was served.
(define (channel-put* ch v) (call-in-kernel (lambda () (thread (lambda () (sync/timeout 5 (channel-put-evt ch v)))))))

(define (role-deadline o role)
  (define l (owner-limits o))
  (case role
    [(callback service) (limits-callback-ms l)]
    [(command) (limits-command-ms l)]
    [(data load) (limits-load-ms l)]
    [else #f]))

;; Under the restricted language and the capabilities (Core 4), confined code reaches no primitive this guard sees. It is
;; the second net.
(define (confined-guard o role)
  (define (refuse what) (raise-refused "~a is confined and was not given access to ~a" (owner-id o) what))
  ;; Loading reads the unit's own modules and Racket's own collections, and nothing else.
  (define folders (if (eq? role 'load) (map folder-string (load-folders o)) '()))
  (define files (if (eq? role 'load) (map path->string (map real-path (resolver-files))) '()))
  (define probes (if (eq? role 'load) (map path->string (map real-path (resolver-probes))) '()))
  (define outer (current-security-guard))   ; following links asks the file system, which is not the owner's asking
  (define (loading? path modes)   ; no path: asking for the current directory, which resolving a module does
    (and (eq? role 'load) (andmap (lambda (m) (memq m '(read exists))) modes)
         (or (not path)
             (let* ([p (parameterize ([current-security-guard outer]) (real-path path))] [as-folder (path->string (path->directory-path p))])
               (or (for/or ([f (in-list folders)]) (string-prefix? as-folder f))
                   (and (member (path->string p) files) #t)
                   ;; That a folder above one of these exists is asked too, and says nothing its own path does not.
                   (and (equal? modes '(exists))
                        (for/or ([r (in-list (append folders files probes))])
                          (or (string=? r (path->string p)) (string-prefix? r as-folder)))))))))
  (make-security-guard outer
                       (lambda (who path modes) (unless (loading? path modes) (refuse (or path "the file system"))))
                       (lambda (who host port mode) (refuse (or host "the network")))
                       (lambda (who from to) (refuse from))))

;; Every link followed (docs/TRUST.md §9.5), as far as the path exists: normalize-path takes no other.
(define (real-path p)
  (let loop ([p (path->complete-path p)])
    (define-values (base name _dir?) (split-path p))
    (cond
      [(or (file-exists? p) (directory-exists? p)) (simplify-path (normalize-path p) #f)]
      [(path? base) (simplify-path (build-path (loop base) name) #f)]
      [else p])))
;; With its separator at the end, so that "a/lib" is not a prefix of "a/lib-private".
(define (folder-string p) (path->string (path->directory-path (real-path p))))
(define (load-folders o)
  (define source (owner-source o))
  (define unit
    (and (path? source)
         (if (directory-exists? source) source (let-values ([(base _n _d) (split-path (path->complete-path source))]) base))))
  (append (if unit (list unit) '()) (library-folders)))

(define (ended-early o subject why deadline)
  (define message
    (case why
      [(late) (format "stopped after ~a ms" deadline)]
      [(memory) (format "stopped at its memory limit of ~a MiB" (quotient (limits-memory (owner-limits o)) (* 1024 1024)))]
      [else "its thread ended before it answered"]))
  (define e (failure o subject message #f))
  (when (or (eq? why 'memory) (>= (strike! (list 'ended (owner-id o)) (now-ms) #:within #f) 3))
    (strike! (list 'off (owner-id o)) (now-ms) #:within #f)
    (unload! o)
    (report! (report 'error o subject (format "~a was turned off" (owner-id o)) 'turned-off)))
  (raise e))
;; Whether the kernel turned the owner off in this session (§10.1 of TRUST.md: until the person turns it on again).
(define (turned-off? id) (pair? (strikes-of (list 'off id))))

;; ---- time (§10.2) ---------------------------------------------------------------------------------

(define (soft-limit role)
  (case role
    [(callback) (kernel-setting 'kernel.budget.callback-ms 2)]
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
  (if (newest-entry r 'setting name) (setting-ref name (global-scope-chain (current-workspace) r)) default))

;; ---- services (§7.6) ------------------------------------------------------------------------------

;; The implementation in use here, each operation guarded: a provider that raises, breaks the contract or is late gets a
;; strike and the default answers that call. Three strikes in a minute, and the default answers until the next start.
(define (service-ref name chain)
  (define-values (slot chosen) (choose-provider name chain))
  (cond
    [(or (not chosen) (set-aside? name chosen)) (service-slot-default slot)]
    [else (guard-implementation name slot chosen)]))

(define (provider-key name e) (list 'provider name (provider-name (entry-value e))))
(define (set-aside? name e) (pair? (strikes-of (cons 'set-aside (provider-key name e)))))

(define (guard-implementation name slot e)
  (define implementation (provider-implementation (entry-value e)))
  (define default (service-slot-default slot))
  (define ((guarded operation f fallback) . args)
    (cond
      [(set-aside? name e) (apply fallback args)]
      [else
       (define start (current-inexact-monotonic-milliseconds))
       (define outcome (with-handlers ([exn:fail? (lambda (x) x)]) (call-with-values (lambda () (apply f args)) list)))
       (define late? (> (- (current-inexact-monotonic-milliseconds) start) (service-slot-deadline slot)))
       (when (or late? (exn? outcome)) (provider-strike! name e operation (if late? "it was late" (exn-message outcome))))
       (if (exn? outcome) (apply fallback args) (apply values outcome))]))
  (cond
    [(procedure? implementation) (guarded name implementation default)]
    [(hash? implementation)
     (for/hasheq ([(operation f) (in-hash implementation)]) (values operation (guarded operation f (hash-ref default operation))))]
    [else implementation]))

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

(define (global-service name)
  (service-ref name (global-scope-chain (current-workspace) (current-registry))))

;; Milliseconds, from the clock service. Before the slots are registered, and inside a failing clock, the machine's.
(define in-clock? (make-parameter #f))
(define (now-ms)
  (if (or (in-clock?) (not (newest-entry (current-registry) 'service-slot 'clock)))
      (current-inexact-milliseconds)
      (parameterize ([in-clock? #t]) ((global-service 'clock)))))

;; Tells the reporter. A reporter that fails, or a report made while reporting, goes to the kernel's log.
(define in-report? (make-parameter #f))
(define (report! r)
  (keep-report! r)
  (cond
    [(or (in-report?) (not (newest-entry (current-registry) 'service-slot 'reporter))) (log-report r)]
    [else
     (with-handlers ([exn:fail? (lambda (e) (log-report r) (log-kernel-problem "the reporter failed: ~a" (exn-message e)))])
       (parameterize ([in-report? #t]) ((global-service 'reporter) r)))])
  (void))
(define (log-report r)
  (log-kernel-problem "~a: ~a~a: ~a" (report-level r) (owner-id (report-owner r))
                      (if (report-subject r) (format " (~a)" (report-subject r)) "") (report-message r)))

;; ---- unloading (§9.3) -----------------------------------------------------------------------------

;; Undo actions run first, newest first, while the owner can still run; then its entries and those of the kinds it defined
;; go in one step; then its custodian ends its threads, ports and timers. A second call finds nothing to do.
(define (unload! o)
  (for ([e (in-list (owner-entries-in (current-registry) o))] #:when (eq? (entry-kind e) 'undo-action))
    (with-handlers ([exn:fail:kernel:owner? void]   ; reported by the invoker
                    [exn:fail? (lambda (x) (report! (report 'error o (entry-key e) (format "undo failed: ~a" (exn-message x)) x)))])
      ((entry-value e))))
  (define orphans
    (registry-swap!
     (lambda (r)
       (define mine (owner-entries-in r o))
       (define kinds (for/list ([e (in-list mine)] #:when (eq? (entry-kind e) 'kind)) (entry-key e)))
       (define others (for*/list ([k (in-list kinds)] [e (in-list (entries-of r k))] #:unless (eq? (entry-owner e) o)) e))
       (values (if (and (null? mine) (null? others)) r (registry-remove r (append mine others))) others))))
  (for ([e (in-list orphans)])
    (report! (report 'info (entry-owner e) (entry-key e)
                     (format "~a ~a was removed: ~a, which defined ~a, was unloaded" (entry-kind e) (entry-key e) (owner-id o) (entry-kind e))
                     e)))
  (custodian-shutdown-all (owner-custodian o)))
