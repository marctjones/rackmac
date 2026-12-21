#lang racket/base
;; The loader's safe reads and actions, for core code that may not require eval.rkt (fast-path rule 1: eval.rkt is on
;; the private list). Base's Reload Extensions, List Extensions, Run Selection and Run Document use this.
;; Nothing here returns an extension record: owner.rkt is public and exports `unload-extension!` and the record's
;; mutators, so a record in a person's hands could unload anything. What comes back are immutable copies.
(require racket/contract racket/list "eval.rkt" "owner.rkt"
         (only-in "extension-budget.rkt" report-extension-problem! blocking-ms)
         (only-in (submod "extension-budget.rkt" for-loader) set-slow-extension-handler!))
(provide (contract-out
          [extension-infos (-> (listof extension-info/c))]
          [turn-off-extension! (-> string? boolean?)]
          [builtin-extension? (-> string? boolean?)]
          [reload-extensions! (-> void?)]
          [eval-string (-> string? any)]))

;; name, path, meta, counts and whether it uses internals (#843) of one loaded extension, as an immutable hash with immutable copies inside.
(define extension-info/c (and/c hash? immutable?))

;; Copies all the way down: a hash inside is copied too, so no table of the record's own is shared.
(define (deep-copy v)
  (cond [(hash? v) (for/hasheq ([(k x) (in-hash v)]) (values k (deep-copy x)))]
        [(pair? v) (cons (deep-copy (car v)) (deep-copy (cdr v)))]
        [(string? v) (string->immutable-string v)]
        [else v]))

(define (extension-infos)
  (for/list ([e (in-list (loaded-extensions))])
    (hasheq 'name (extension-name e)
            'path (extension-path e)
            'meta (deep-copy (extension-meta e))
            'counts (deep-copy (extension-counts e))
            'uses-internals? (extension-uses-internals? (extension-name e)))))

;; Reload Extensions. An init.rkt that called this at its top level would reload itself without end, so it is refused
;; while an extension is loading (current, and not yet in the loaded list). Since a command runs as its extension
;; (hardening item 10), Base's Reload Extensions and Developer Tools' reload on save arrive with their extension
;; current; the reload runs as the loader's own, outside it, so the person's files are not that extension's work.
(define app-custodian (current-custodian))
(define (reload-extensions!)
  (define e (current-extension))
  (when (and e (not (memq e (loaded-extensions))))
    (error 'reload-extensions! "cannot reload extensions while one is loading"))
  (parameterize ([current-extension #f] [current-custodian app-custodian])
    (load-init!))
  (void))

;; ---- typing never waits (stage A3) ---------------------------------------------------------------------------------
;; Turns the loaded extension named `name` off until Rackmac restarts or Reload Extensions runs: it unloads, with the
;; extensions that need it. #f when none by that name is loaded.
(define (turn-off-extension! name)
  (define e (findf (lambda (e) (equal? (extension-name e) name)) (loaded-extensions)))
  (and e (begin (unload-extension/dependents! e) #t)))
(define (builtin-extension? name) (and (member name (builtin-extension-names)) #t))

;; Each time an extension holds typing up (extension-budget.rkt's strikes): the first time, and once per report
;; interval after, the person is offered Turn Off Extension; at the third, a person's own extension is turned off
;; for the session and they are told. A built-in is only ever offered: Rackmac's own features are not removed for them.
(define strikes-to-turn-off 3)
(set-slow-extension-handler!
 (lambda (who n item ms)
   (cond
     [(and (>= n strikes-to-turn-off) (not (builtin-extension? who)) (turn-off-extension! who))
      (report-extension-problem!
       'turned-off who item
       (format "~a held up typing ~a times (the last for ~a ms over ~a), so it is off until Rackmac restarts or Reload Extensions runs."
               who n (real->decimal-string ms 0) item))]
     [else
      (report-extension-problem!
       'blocked who item
       (format "~a held up typing for ~a ms (~a). Run Turn Off Extension to stop it for this session."
               who (real->decimal-string ms 0) item))])))
