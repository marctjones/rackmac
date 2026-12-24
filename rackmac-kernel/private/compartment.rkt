#lang racket/base
;; What a part runs in (docs/REDESIGN.md §3.5): the compartment inside Racket. A part has a namespace, a custodian with a
;; memory limit, a guard and a weaker code inspector of its own; each call into it has a deadline; and its threads are
;; handed out here, counted and with a budget. The first line of defence is not here but in the part language, which
;; names only what is harmless (part/language.rkt). This stops mistakes and ordinary bad behaviour, not an attacker.
(require (only-in racket/port open-output-nowhere) (only-in racket/string string-prefix?)
         "ambient.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "library-roots.rkt" "service.rkt")
(provide make-compartment compartment? compartment-owner compartment-namespace
         call-in-compartment call-on-account start-work)

;; owner: who the part's code runs as; it has the custodian, the limits and the grants. parameterization: what its code
;; starts with, made once.
(struct compartment (owner namespace parameterization) #:authentic)

;; from: 'person, 'installed or 'shipped. asked, approved: requests; what is in both is granted (grant.rkt).
(define (make-compartment id source namespace limits #:from [from 'installed] #:asked [asked '()] #:approved [approved '()])
  (define custodian (make-custodian kernel-custodian))
  (custodian-limit-memory custodian (limits-memory limits) custodian)
  (define (enter thunk ms subject) (call-in-compartment c thunk #:deadline-ms ms #:subject subject))
  (define o (owner id from source custodian limits (make-grants asked approved id custodian) enter (make-semaphore)))
  (define crew (make-crew o))
  (define c (compartment o namespace (call-in-kernel (lambda () (part-parameterization o namespace crew)))))
  c)

(define (part-parameterization o namespace crew)
  (define (refuse what) (raise-refused "~a was not given access to ~a" (owner-id o) what))
  (parameterize ([current-owner o]
                 [current-crew crew]
                 [current-namespace namespace]
                 [current-code-inspector (make-inspector (current-code-inspector))]
                 [current-security-guard
                  (make-security-guard (current-security-guard)
                                       (lambda (who path modes)
                                         (unless (and (equal? modes '(exists)) (or (not path) (about-libraries? path)))
                                           (refuse (or path "the file system"))))
                                       (lambda (who host port mode) (refuse (or host "the network")))
                                       (lambda (who from to) (refuse from)))]
                 [current-environment-variables (make-environment-variables)]
                 [current-input-port (open-input-bytes #"")]
                 [current-output-port (open-output-nowhere)]
                 [current-error-port (open-output-nowhere)]
                 [exit-handler (lambda (_) (refuse "ending Rackmac"))])
    (current-parameterization)))

;; Starting a part's modules, Racket asks where its own libraries are, though they are loaded. It may ask whether something
;; exists in the libraries' folders, and nothing more.
(define library-prefixes (for/list ([folder (in-list (library-folders))]) (path->string (path->directory-path folder))))
(define (about-libraries? path)
  (define asked (path->string (path->directory-path (simplify-path (path->complete-path path) #f))))
  (for/or ([prefix (in-list library-prefixes)]) (string-prefix? asked prefix)))

;; ---- calls ----------------------------------------------------------------------------------------

;; Runs the thunk as the part, and gives what it gave, fit to cross. Raises exn:fail:kernel:owner, already reported, when the
;; part's code fails or is ended. ms: #f for no deadline.
(define (call-in-compartment c thunk #:deadline-ms ms #:subject [subject #f])
  (define o (compartment-owner c))
  (define (work)
    (call-with-values thunk (lambda results (apply values (for/list ([v (in-list results)]) (crossing v o))))))
  (bounded c ms subject (compartment-parameterization c) work))

;; Runs the kernel's own work for a part, such as compiling it, with the part's memory limit and a deadline, and
;; without its guard: a macro of the part's that never ends its expansion is the part's doing.
(define (call-on-account c thunk #:deadline-ms ms #:subject [subject #f])
  (bounded c ms subject (call-in-kernel current-parameterization) thunk))

;; The thunk runs on a nested thread under a custodian for this call, so what it allocates is charged to the part, it ends
;; with the thread that waits for it, and shutting that custodian down ends it whatever it does.
(define (bounded c ms subject parameterization thunk)
  (define o (compartment-owner c))
  (when (owner-ended? o) (raise-refused "~a is not loaded" (owner-id o)))
  (define caller (current-owner))
  (define carry (carrying))
  (define clock (and ms (make-clock ms)))
  (define mine (make-custodian (owner-custodian o)))
  (watch-call
   mine #:clock clock
   (lambda (late? _finish! turn? root depth)
     (define (not-ended e)
       (cond [(sync/timeout 0 (run-stopped-evt)) (raise-refused "~a was stopped by the person" (owner-id o))]
             [(late?) (ended-early o subject 'late ms)]
             [(sync/timeout 0 (semaphore-peek-evt (owner-ended o))) (raise-refused "~a was ended" (owner-id o))]
             [(owner-ended? o) (ended-early o subject 'memory ms)]
             [(exn:fail:kernel? e) (raise e)]   ; a refusal, or another owner's failure, which was reported
             [else (raise (failure o subject (message-of e) e))]))
     (define (work)
       (parameterize ([current-visit (visit caller (current-thread) clock turn? root depth)])
         (carry thunk)))
     (with-handlers ([(lambda (e) (not (exn:break? e))) not-ended])
       (call-with-parameterization
        parameterization
        (lambda () (parameterize ([current-custodian mine]) (call-in-nested-thread work mine))))))))

;; A value that is no exception is not printed: printing a value with much sharing in it can take for ever.
(define (message-of e) (if (exn? e) (exn-message e) "it raised something that is not an exception"))

;; ---- threads --------------------------------------------------------------------------------------

;; What a part's threads are taken from. seats: how many more it may have. group: its share among all parts' threads.
(struct crew (owner seats group) #:authentic)
(define current-crew (make-parameter #f))   ; not exported, so only the language's start-work sees it
(define most-threads 4)
(define (make-crew o) (crew o (make-semaphore most-threads) (make-thread-group background)))

;; Racket shares its processor between the threads and groups at one level, so all threads of all parts together take one
;; thread's turns from the loop, however many they are.
(define background (make-thread-group))

;; Beyond that, a thread may use a quarter of the processor's time: after a burst it rests in proportion. One that waits is
;; looked at less and less often. Milliseconds.
(define look-ms 10)
(define longest-look-ms 160)
(define share 1/4)

;; For a part: runs the thunk on a thread of the part's that outlives the call, and gives an event that is ready when it has
;; ended. Stop ends it with the run it was started in. Refused when the part has as many as it may.
(define (start-work thunk)
  (unless (and (procedure? thunk) (procedure-arity-includes? thunk 0)) (raise-argument-error 'start-work "(-> any)" thunk))
  (define mine (current-crew))
  (unless mine (raise-refused "start-work: only a part's own code may use it"))
  (define parameterization (current-parameterization))
  (define caller (current-thread))
  (define stopped (run-stopped-evt))
  (define reply (make-channel))
  ;; The caller may be ended while it waits, and then nobody takes the answer.
  (define (answer v) (sync (channel-put-evt reply v) (thread-dead-evt caller)))
  (define (supervise)
    (cond
      [(semaphore-try-wait? (crew-seats mine))
       (define worker (start-worker mine parameterization thunk))
       (answer (and worker (wrap-evt (thread-dead-evt worker) void)))
       (when worker
         (keep-to-share worker stopped)
         (kill-thread worker))
       (semaphore-post (crew-seats mine))]
      [else (answer #f)]))
  (call-in-kernel (lambda () (thread supervise)))
  (or (channel-get reply)
      (raise-refused "~a may have ~a threads at a time" (owner-id (crew-owner mine)) most-threads)))

;; #f when the part was ended meanwhile.
(define (start-worker mine parameterization thunk)
  (define o (crew-owner mine))
  (define (work)
    (with-handlers ([exn:fail:kernel:owner? void]   ; reported
                    [(lambda (e) (not (exn:break? e)))
                     (lambda (e) (report! (report 'error o 'start-work (message-of e) e)))])
      (thunk)))
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (call-with-parameterization
     parameterization
     (lambda ()
       (parameterize ([current-custodian (owner-custodian o)] [current-thread-group (crew-group mine)]) (thread work))))))

;; Until it has ended or its run is stopped.
(define (keep-to-share worker stopped)
  (define (ended-within? ms) (sync/timeout (/ ms 1000.0) (thread-dead-evt worker) stopped))
  (let loop ([used 0] [look look-ms])
    (unless (ended-within? look)
      (define now (current-process-milliseconds worker))
      (define spent (- now used))
      (define rest (- (/ spent share) look))
      (cond
        [(positive? rest)
         (thread-suspend worker)
         (define ended? (ended-within? rest))
         (thread-resume worker)
         (unless ended? (loop now look-ms))]
        [else (loop now (if (zero? spent) (min longest-look-ms (* 2 look)) look-ms))]))))
