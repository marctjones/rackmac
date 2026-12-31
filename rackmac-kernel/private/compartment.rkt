#lang racket/base
;; What a part runs in (docs/REDESIGN.md §3.5): the compartment inside Racket. A part has a namespace, a custodian with a
;; memory limit, a guard and a weaker code inspector of its own; each call into it has a deadline; and its threads are
;; handed out here, counted and with a budget. The first line of defence is not here but in the part language, which
;; names only what is harmless (part/language.rkt). This stops mistakes and ordinary bad behaviour, not an attacker.
(require (only-in racket/port open-output-nowhere) (only-in racket/string string-prefix?)
         "ambient.rkt" "errors.rkt" "grant.rkt" "invoker.rkt" "library-roots.rkt" "narrow.rkt" "service.rkt" "space.rkt" "strikes.rkt")
(provide make-compartment compartment? compartment-owner compartment-space
         call-in-compartment call-on-account start-work
         in-place? in-place-ended? hand-over call-window call-view in-window-call? may-run-in-place? call-in-place call-placed rallys-values-in! hand)

;; owner: who the part's code runs as; it has the custodian, the limits and the grants. parameterization: what its code
;; starts with, made once.
(struct compartment (owner kept) #:authentic)   ; kept: both, as the kernel holds them (ambient.rkt)
(define (compartment-space c) (car (kept-value (compartment-kept c))))
(define (compartment-parameterization c) (cdr (kept-value (compartment-kept c))))

;; from: 'person, 'installed or 'shipped. asked, approved: requests; what is in both is granted. asks?, own?: as make-grants has them (grant.rkt).
(define (make-compartment id source space limits #:from [from 'installed] #:asked [asked '()] #:approved [approved '()] #:asks? [asks? #f] #:own? [own? #f])
  (define custodian (make-custodian kernel-custodian))
  (custodian-limit-memory custodian (limits-memory limits) custodian)
  (define enter (entrance (lambda (thunk ms subject) (call-in-compartment c thunk #:deadline-ms ms #:subject subject)) (lambda () settings)))
  (define o (owner id from source custodian limits (make-grants asked approved id custodian #:asks? asks? #:own? own?) enter (make-semaphore)))
  (define settings (call-in-kernel (lambda () (if (holds? o '(full)) (open-settings o space) (part-settings o space)))))
  (define c (compartment o (keep-for o (cons space (call-in-kernel (lambda () (call-with-settings settings current-parameterization)))))))
  (watch-memory o)
  c)
;; What a part's owner has for `enter` (ambient.rkt). settings: gives those that its code runs with, for a call in place.
(struct entrance (call settings) #:property prop:procedure 0)
;; A part can reach its limit when nobody has called it, by what a thread of its own does or by what it keeps.
(define (watch-memory o)
  (define until-shut-down (make-custodian-box (owner-custodian o) #t))
  (define (watch)
    (sync until-shut-down)
    (unless (sync/timeout 0 (semaphore-peek-evt (owner-ended o))) (at-memory-limit! o #f)))
  (void (call-in-kernel (lambda () (thread watch)))))

;; What holds while an owner's code runs: made once, and put on whole. space: where its code finds modules (space.rkt). crew: what its threads are taken from, or #f. lists: the files that say where
;; installed libraries are.
(struct settings (owner crew space inspector guard environment in out errors exit lists) #:authentic)
(define current-settings (make-parameter #f))   ; not exported
(define (call-with-settings s thunk)
  (define space (kept-value (settings-space s)))
  (parameterize ([current-settings s]
                 [current-owner (settings-owner s)]
                 [current-namespace (space-namespace space)]
                 [current-module-name-resolver (space-resolver space)]
                 [current-code-inspector (settings-inspector s)]
                 [current-security-guard (settings-guard s)]
                 [current-environment-variables (settings-environment s)]
                 [current-input-port (settings-in s)]
                 [current-output-port (settings-out s)]
                 [current-error-port (settings-errors s)]
                 [exit-handler (settings-exit s)]
                 [current-library-collection-links (settings-lists s)])
    (thunk)))

(define (part-settings o space)
  (define (refuse what) (raise-refused "~a was not given access to ~a" (owner-id o) what))
  (settings o (make-crew o) (keep-for o space)
            (make-inspector (current-code-inspector))
            (make-security-guard (current-security-guard)
                                 (lambda (who path modes)
                                   (unless (and (equal? modes '(exists)) (or (not path) (about-libraries? path)))
                                     (refuse (or path "the file system"))))
                                 (lambda (who host port mode) (refuse (or host "the network")))
                                 (lambda (who from to) (refuse from)))
            (make-environment-variables)
            (open-input-bytes #"") (open-output-nowhere) (open-output-nowhere)
            (lambda (_) (refuse "ending Rackmac"))
            '(#f)))   ; Racket's own folder alone: a part names no other library, and its guard would refuse to read the lists

;; For a part with the grant (full): what Rackmac itself has. It is still a part, with an owner, a custodian and deadlines, but
;; nothing here keeps it from what is not on its list.
(define (open-settings o space)
  (settings o (make-crew o) (keep-for o space) (current-code-inspector) (current-security-guard) (current-environment-variables)
            (current-input-port) (current-output-port) (current-error-port) (exit-handler) (current-library-collection-links)))
(define kernel-settings
  (call-in-kernel
   (lambda ()
     (settings kernel-owner #f (current-space) (current-code-inspector) (current-security-guard) (current-environment-variables)
               (current-input-port) (current-output-port) (current-error-port) (exit-handler) (current-library-collection-links)))))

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
  (bounded c ms subject (lambda () (compartment-parameterization c)) work))

;; Runs the kernel's own work for a part, such as compiling it, with the part's memory limit and a deadline, and
;; without its guard: a macro of the part's that never ends its expansion is the part's doing.
(define (call-on-account c thunk #:deadline-ms ms #:subject [subject #f])
  (bounded c ms subject (lambda () (call-in-kernel current-parameterization)) thunk))

;; The thunk runs on a nested thread under a custodian for this call, so what it allocates is charged to the part, it ends
;; with the thread that waits for it, and shutting that custodian down ends it whatever it does. parameterization: gives what the thunk runs with; only
;; the nested thread has it, since the one that waits is charged to somebody else.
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
             [(late?) (ended-early o subject 'late clock)]
             [(sync/timeout 0 (semaphore-peek-evt (owner-ended o))) (raise-refused "~a was ended" (owner-id o))]
             [(owner-ended? o) (ended-early o subject 'memory clock)]
             [(exn:fail:kernel? e) (raise e)]   ; a refusal, or another owner's failure, which was reported
             [else (raise (failure o subject (message-of e) e))]))
     (define (work)
       (when clock (clock-go-on! clock))
       (parameterize ([current-visit (visit caller (current-thread) clock turn? root depth)])
         (carry thunk)))
     (with-handlers ([(lambda (e) (not (exn:break? e))) not-ended])
       (call-in-nested-thread
        (lambda () (call-with-parameterization (parameterization) (lambda () (parameterize ([current-custodian mine]) (work)))))
        mine)))))

;; A value that is no exception is not printed: printing a value with much sharing in it can take for ever.
(define (message-of e) (if (exn? e) (exn-message e) "it raised something that is not an exception"))

;; ---- on the window's thread -------------------------------------------------------------------------

;; A part with the grant (view elements) gives Rally procedures, and Rally takes changes on the window's thread alone. So these
;; are not run as `bounded` runs a call: they run on the thread that calls them, with the part's settings put over the ones that
;; hold there, so that what Rally keeps in parameters, such as which signals a computed one has read, goes on. One that was late is
;; reported when it has returned, and one that holds the window for much longer is ended (stuck calls, below). After three in a minute
;; that were late, or three that failed, the part is turned off. What it keeps counts as the part's memory, and not what it uses on the way; the time
;; of what it has Rally or another owner do is not its own either.

(define view-request '(view elements))
;; What a view starts, such as a thread or a timer, belongs to the grant's custodian: it ends when the grant is taken back.
(define (view-grant o)
  (define g (hash-ref (owner-grants o) view-request #f))
  (and g (grant-live? g) g))
(define (view-custodian o)
  (define g (view-grant o))
  (unless g (raise-refused "~a has no views of its own, or is not loaded" (owner-id o)))
  (grant-custodian g))

;; A procedure of a part's that runs in place. enter: what calling it does, which takes as many arguments as proc. Two for one
;; procedure are equal, so that giving an element the same one again is no change.
(struct in-place (settings kept enter)
  #:property prop:procedure (struct-field-index enter)
  #:property prop:object-name (lambda (p) (object-name (in-place-proc p)))
  #:property prop:equal+hash
  (list (lambda (a b _) (and (eq? (in-place-settings a) (in-place-settings b)) (eq? (in-place-proc a) (in-place-proc b))))
        (lambda (a _) (eq-hash-code (in-place-proc a)))
        (lambda (a _) (eq-hash-code (in-place-settings a)))))
(define (in-place-proc p) (kept-value (in-place-kept p)))

;; Whether calling it is refused from now on, since the part has ended or its grant was taken back.
(define (in-place-ended? p) (not (view-grant (settings-owner (in-place-settings p)))))

;; What it gives is handed over in its turn, as a computed signal's value or a menu made when it is opened.
(define (make-in-place s proc as-it-is?)
  (define (give thunk)
    (call-with-values thunk (lambda results (apply values (for/list ([v (in-list results)]) (hand-over-as s v as-it-is?))))))
  (define kept (keep-for (settings-owner s) proc))   ; what Rally holds is the window's (ambient.rkt)
  (define enter
    (make-keyword-procedure
     (lambda (ks vs . args) (run-in-place s kept (lambda () (give (lambda () (keyword-apply (kept-value kept) ks vs args))))))
     (lambda args (run-in-place s kept (lambda () (give (lambda () (apply (kept-value kept) args))))))))
  (define-values (required allowed) (procedure-keywords proc))
  (define mask (procedure-arity-mask proc))
  (in-place s kept (if (null? allowed)
                       (procedure-reduce-arity-mask enter mask)   ; allowed is #f when it takes any
                       (procedure-reduce-keyword-arity-mask enter mask required allowed))))

;; v as the running part hands it to Rally: every procedure in it, itself or in a list, a vector or an immutable hash, runs in
;; place. as-it-is?: tells the values that are procedures too and are Rally's own, such as an action. v itself when it has none.
(define (hand-over v as-it-is?)
  (define s (current-settings))
  (if (and s (held? (settings-owner s))) (hand-over-as s v as-it-is?) v))
(define (hand-over-as s v as-it-is?)
  (let walk ([v v])
    (cond
      [(pair? v)
       (define a (walk (car v)))
       (define d (walk (cdr v)))
       (if (and (eq? a (car v)) (eq? d (cdr v))) v (cons a d))]
      [(procedure? v) (if (or (in-place? v) (owned? v) (as-it-is? v)) v (make-in-place s v as-it-is?))]
      [(and (vector? v) (immutable? v))
       (define new (for/list ([x (in-vector v)]) (walk x)))
       (if (for/and ([x (in-vector v)] [y (in-list new)]) (eq? x y)) v (apply vector-immutable new))]
      [(and (hash? v) (immutable? v))
       (for/fold ([h v]) ([(k x) (in-hash v)])
         (define x* (walk x))
         (if (eq? x x*) h (hash-set h k x*)))]
      [else v])))

(define (run-in-place s kept thunk)
  (if (eq? (settings-owner s) (current-owner))
      (thunk)
      (enter-in-place s (object-name (kept-value kept)) (limits-callback-ms (owner-limits (settings-owner s))) thunk)))

(define (enter-in-place s subject ms thunk)
  (define o (settings-owner s))
  (define custodian (view-custodian o))
  (define caller (current-owner))
  (define v (visit-now))
  (define outer (and v (visit-clock v)))
  (define clock (make-clock ms))
  (clock-go-on! clock)
  (define call (window-call (current-thread) clock (max ms stuck-ms) (make-semaphore 1) (make-semaphore 0)))
  (define here (visit caller (current-thread) clock (on-loop?) (if v (visit-root v) (current-thread))
                      (if v (add1 (visit-depth v)) 1)))
  (define (used) (inexact->exact (round (clock-passed clock))))
  (define (failed e)
    (cond [(exn:break? e)
           (define x (failure o subject (format "was ended after ~a ms, since it held the window" (used)) #f))
           (view-strike! o 'late-view subject late-too-often)
           (raise x)]
          [(exn:fail:kernel? e) (raise e)]   ; a refusal, or a failure that was counted where it happened
          [else (define x (failure o subject (message-of e) e))
                (view-strike! o 'failed-view subject "its views failed too often")
                (raise x)]))
  (dynamic-wind
   (lambda () (when outer (clock-rest! outer)))
   (lambda ()
     (begin0
       (with-handlers ([(lambda (e) (or (not (exn:break? e)) (sent-break? call))) failed])
         (call-with-settings s (lambda () (parameterize ([current-custodian custodian] [current-visit here] [current-window-call call]) (call-watched call thunk)))))
       (when (negative? (clock-left clock))
         (report! (report 'slow o subject (format "took ~a ms on the window's thread" (used)) #f))
         (view-strike! o 'late-view subject late-too-often))))
   (lambda () (when outer (clock-go-on! outer)))))
(define late-too-often "its views took too long too often")

(define (view-strike! o what subject why)
  (when (= 3 (strike! (list what (owner-id o)) (now-ms)))
    (strike! (list 'off (owner-id o)) (now-ms) #:within #f)
    (report! (report 'error o subject (format "~a was turned off: ~a" (owner-id o) why) 'turned-off))
    ;; Not here: Rally may be in the middle of its layout, and unloading waits for the part's undo actions.
    (void (call-in-kernel (lambda () (thread (lambda () (unload! o) (bring-in-place-of! o))))))))

;; For what goes round a function that deals with elements or signals (live.rkt). Whether the code that runs was called in place, on the thread that called it.
(define (in-window-call?) (and (window-call-now) #t))
(define (may-run-in-place? o) (and (held? o) (not (owner-ended? o)) (view-grant o) #t))
;; Runs the thunk as the part, in place, with the limits of a callback.
(define (call-in-place o subject thunk)
  (if (eq? o (current-owner))
      (thunk)
      (enter-in-place ((entrance-settings (owner-enter o))) subject (limits-callback-ms (owner-limits o)) thunk)))
;; Calls proc, which is o's, in place, with what the part that runs gives it, and gives back what it gave. Both ways a value is made fit to cross, as everywhere, but a
;; procedure in it runs in place too, as the part whose it is.
(define (call-placed proc o subject keywords keyword-values args)
  (define caller (current-owner))
  (cond
    [(eq? o caller) (keyword-apply proc keywords keyword-values args)]
    [else
     (define (given v) (narrow (cross-in-place v) o))
     (define their-values (map given keyword-values))
     (define their-args (map given args))
     (define results
       (call-in-place o subject (lambda () (call-with-values (lambda () (keyword-apply proc keywords their-values their-args)) (lambda vs (map cross-in-place vs))))))
     (apply values (if (held? caller) (for/list ([v (in-list results)]) (narrow v caller)) results))]))
(define (cross-in-place v)
  (define s (current-settings))
  (define o (current-owner))
  (define rallys? (unbox rallys-values))
  (if (and s (held? o))
      (crossing v o (lambda (p) (if (or (in-place? p) (rallys? p)) p (make-in-place s p rallys?))))
      v))
;; What tells the values that are procedures too and are Rally's own, such as an action. The kernel knows nothing of Rally, so the elements give it (rackmac-elements/handed.rkt).
(define rallys-values (box (lambda (_) #f)))
(define (rallys-values-in! f) (set-box! rallys-values f))
;; hand-over, by what the elements said.
(define (hand v) (hand-over v (unbox rallys-values)))

;; ---- stuck calls ----

;; A call that is still at work when it has used this many milliseconds, or all that it was given when that is more, is sent a break. The
;; part's own code hears breaks and nothing that it calls does (call-window), so what is broken off is the part's; it fails then as any
;; call that raises. One that catches the break and goes on is sent another at the next look. A foreign call that does not return is not ended.
(define stuck-ms 2000)
(define watch-ms 250)
;; longest: how much may have passed on its clock before it is stuck. own-code: a semaphore with a post while the part's own code runs. The watcher holds
;; it to send a break, and the call takes it to leave that code, so that none is sent to what runs next. broken: posted before a break is sent.
(struct window-call (thread clock longest own-code broken) #:authentic)
(define current-window-call (make-parameter #f))
(define (window-call-now) (let ([c (current-window-call)]) (and c (eq? (window-call-thread c) (current-thread)) c)))   ; a thread inherits the parameter
(define (sent-break? c) (and (sync/timeout 0 (semaphore-peek-evt (window-call-broken c))) #t))

(define watched (box 'asleep))     ; the calls at work, on any thread, or that the watcher waits for one
(define (change-watched! f)
  (let retry ()
    (define old (unbox watched))
    (if (box-cas! watched old (f old)) old (retry))))
(define (call-watched c thunk)
  (parameterize-break #f
    (dynamic-wind
     (lambda ()
       (when (eq? 'asleep (change-watched! (lambda (all) (if (eq? all 'asleep) (list c) (cons c all))))) (semaphore-post watcher-wake)))
     (lambda () (parameterize-break #t (thunk)))
     (lambda ()
       (semaphore-wait (window-call-own-code c))
       (change-watched! (lambda (all) (if (pair? all) (remq c all) all)))
       ;; one that was sent as the call returned is not left for what runs next
       (when (sent-break? c) (with-handlers ([exn:break? void]) (parameterize-break #t (void))))))))
;; Runs thunk, which is not the part's own code, without breaks.
(define (call-unbroken thunk)
  (define c (window-call-now))
  (define own-code (if c (window-call-own-code c) (make-semaphore 1)))
  ;; a break that was sent before this comes as the second procedure begins, and so in the part's code
  (dynamic-wind (lambda () (semaphore-wait own-code))
                (lambda () (parameterize-break #f (parameterize ([current-window-call #f]) (thunk))))
                (lambda () (semaphore-post own-code))))

;; It looks now and then, and not at each call, of which there are thousands in a second; without calls for a while it sleeps.
(define watcher-wake (make-semaphore 0))
(define (watch-window-calls)
  (semaphore-wait watcher-wake)
  (let look ([idle 0])
    (sleep (/ watch-ms 1000.0))
    (define calls (unbox watched))
    (for ([c (in-list calls)] #:when (semaphore-try-wait? (window-call-own-code c)))
      (define clock (window-call-clock c))
      (when (and (clock-running? clock) (>= (clock-passed clock) (window-call-longest c)))
        (semaphore-post (window-call-broken c))
        (break-thread (window-call-thread c)))
      (semaphore-post (window-call-own-code c)))
    (cond [(pair? calls)
           ;; a thread that was killed did not take its call away
           (for ([c (in-list calls)] #:when (thread-dead? (window-call-thread c))) (change-watched! (lambda (all) (remq c all))))
           (look 0)]
          [(< idle 20) (look (add1 idle))]
          [(box-cas! watched '() 'asleep) (watch-window-calls)]
          [else (look 0)])))
(void (call-in-kernel (lambda () (thread watch-window-calls))))

;; For the part that runs: does Rally's own work, with the kernel's settings and not the part's, on the same thread. What it
;; opens or starts belongs to the part's views, and its time is not the part's. within: what is put round the thunk, there.
(define (call-window thunk #:within [within run-outside])
  (define o (current-owner))
  (cond
    [(held? o)
     (define custodian (view-custodian o))
     (define v (visit-now))
     (define clock (and v (visit-clock v)))
     (define (work)
       (call-unbroken (lambda () (call-with-settings kernel-settings (lambda () (parameterize ([current-custodian custodian]) (within thunk)))))))
     (if clock
         ;; What is called in turn does not find the clock, so that nothing sets it going before this is done.
         (dynamic-wind (lambda () (clock-rest! clock))
                       (lambda () (parameterize ([current-visit (struct-copy visit v [clock #f])]) (work)))
                       (lambda () (clock-go-on! clock)))
         (work))]
    [else (thunk)]))

;; For the window's program: makes a part's view, which may take as long as loading does. make: a procedure that was handed over.
(define (call-view make)
  (unless (in-place? make) (raise-argument-error 'call-view "a view's procedure, which was handed over" make))
  (define s (in-place-settings make))
  (enter-in-place s 'view (limits-load-ms (owner-limits (settings-owner s))) (in-place-proc make)))

;; ---- threads --------------------------------------------------------------------------------------

;; What a part's threads are taken from. seats: how many more it may have. group: its share among all parts' threads.
(struct crew (owner seats group) #:authentic)
(define (current-crew) (let ([s (current-settings)]) (and s (settings-crew s))))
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
  (define kept (keep-for (crew-owner mine) (cons (current-parameterization) thunk)))   ; for the kernel's thread that supervises
  (define caller (current-thread))
  (define stopped (run-stopped-evt))
  (define reply (make-channel))
  ;; The caller may be ended while it waits, and then nobody takes the answer.
  (define (answer v) (sync (channel-put-evt reply v) (thread-dead-evt caller)))
  (define (supervise)
    (cond
      [(semaphore-try-wait? (crew-seats mine))
       (define worker (start-worker mine kept))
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
(define (start-worker mine kept)
  (define o (crew-owner mine))
  (define (work)
    (with-handlers ([exn:fail:kernel:owner? void]   ; reported
                    [(lambda (e) (not (exn:break? e)))
                     (lambda (e) (report! (report 'error o 'start-work (message-of e) e)))])
      ((cdr (kept-value kept)))))
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (call-with-parameterization
     (car (kept-value kept))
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
