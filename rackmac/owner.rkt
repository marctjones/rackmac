#lang racket/base
;; Extension bookkeeping. While an extension file loads, everything it registers
;; (commands, hooks, key bindings, modes) records an "undo" here, so the extension can
;; be unloaded and a reload replaces it instead of piling up duplicates. Pure (no GUI).
(require racket/contract/base "version.rkt")
(provide (struct-out extension) current-extension make-extension extension-loaded?
         (contract-out [extension-uses-internals? (-> string? boolean?)])
         register-undo! unload-extension! declare-extension! call-as-extension
         make-chain chain-add! chain-values chain-first
         make-registry registry? registry-set! registry-ref registry-keys registry->list)

;; custodian: what its threads, ports and subprocesses started while loading belong to (eval.rkt sets it), or #f.
;; unloaded?: set by `unload-extension!`; an unloaded record is never loaded again (a reload makes a new one).
(struct extension (name path [meta #:mutable] [undos #:mutable] [counts #:mutable]
                        [custodian #:mutable] [unloaded? #:mutable]))

(define current-extension (make-parameter #f))

(define (make-extension name [path #f]) (extension name path (hasheq) '() (hasheq) #f #f))
(define (extension-loaded? e) (not (extension-unloaded? e)))

;; Runs thunk as e's work (hardening 10): what it registers and starts is e's, undone and shut down at e's unload.
;; Hooks, commands and wraps run as the extension that added them; e #f is the core's (or live code's) work.
(define (call-as-extension e thunk)
  (cond [(not e) (thunk)]
        [(extension-unloaded? e) (error 'call-as-extension "~a was unloaded, so its code no longer runs" (extension-name e))]
        [else (parameterize ([current-extension e] [current-custodian (or (extension-custodian e) (current-custodian))]
                             [current-security-guard (hash-ref guards e (lambda () (current-security-guard)))])
                (thunk))]))
;; A third-party extension's security guard (A6, capabilities.rkt): its calls run under it. Set by the loader only.
(define guards (make-weak-hasheq))
(define (set-extension-guard! e g) (hash-set! guards e g))

;; Called by the registries. A no-op outside extension loading (e.g. for built-ins). Registering under a record that
;; was unloaded raises: unload-extension! runs once per record, so what it registered now could never be undone
;; (lang-pollen re-used one record across an off/on toggle). Make a new record instead (make-extension).
(define (register-undo! kind thunk)
  (define e (current-extension))
  (when (and e (extension-unloaded? e))
    (error 'register-undo! "~a: registering under an unloaded extension record; make a new one (make-extension)"
           (extension-name e)))
  (when e
    (set-extension-undos! e (cons thunk (extension-undos e)))      ; newest first
    (set-extension-counts! e (hash-update (extension-counts e) kind add1 0))))

;; Unloads `e`: every undo, newest first, then its custodian is shut down (its threads stop, its ports close). A
;; second call does nothing. No check of who calls: extensions run with the editor's full privileges (eval.rkt's
;; restriction is hygiene, not a sandbox), and a record is reached only by making it, reading current-extension
;; while loading, or being handed it (docs/EXT-LOADER-DESIGN.md §3).
(define (unload-extension! e)
  (unless (extension-unloaded? e)
    (set-extension-unloaded?! e #t)
    (for ([undo (in-list (extension-undos e))])
      (with-handlers ([exn:fail? (lambda (x) ((undo-error-reporter) (extension-name e) x))]) (undo)))
    (set-extension-undos! e '())
    (set-extension-counts! e (hasheq))
    (let ([c (extension-custodian e)])
      (when c (custodian-shutdown-all c) (set-extension-custodian! e #f)))))

;; Who hears of an undo that raised (the rest still run): eval.rkt sets it to the Activity log. Not public. A slot,
;; not a parameter: set once at load, it must reach every thread (the GUI's was made before eval.rkt ran).
(define undo-error-proc (lambda (name e) (eprintf "unloading ~a: ~a\n" name (if (exn? e) (exn-message e) e))))
(define (undo-error-reporter) undo-error-proc)
(define (set-undo-error-reporter! f) (set! undo-error-proc f))
(module+ for-loader (provide set-undo-error-reporter! set-extension-guard! mark-uses-internals! record-uses-internals?))

;; #843: the person's own extensions that required one of Rackmac's internal modules while loading (the setting
;; own-extensions-use-internals, eval.rkt). The loader marks a record; the extension list and Explain read the mark by
;; name, so nothing outside the loader holds a record. Weak: a record unloaded and dropped leaves no entry.
(define internals-users (make-weak-hasheq))
(define (mark-uses-internals! e) (hash-set! internals-users e #t))
(define (record-uses-internals? e) (hash-ref internals-users e #f))
;; Whether a loaded extension of that name uses internals (rackmac/api's door to the mark).
(define (extension-uses-internals? name)
  (for/or ([e (in-hash-keys internals-users)])
    (and (extension-loaded? e) (equal? (extension-name e) name))))

;; Runtime half of (extension-info ...): records metadata and re-checks the API version.
(define (declare-extension! #:name [name #f] #:version [version #f]
                            #:requires-api [requires #f] #:doc [doc ""])
  (when (and requires (> requires api-version))
    (error 'extension-info "this extension needs Rackmac API ~a, but this is API ~a" requires api-version))
  (define e (current-extension))
  (when e
    (set-extension-meta! e (hasheq 'name name 'version version 'requires-api requires 'doc doc))))

;; A chain (hardening 3): what was one slot that a second extension replaced, now an ordered list, the
;; newest (innermost) first, as key bindings are. Each entry goes at its own extension's unload, whatever
;; was added before or after it, so unloading one extension never drops or brings back another's entry.
;; kind names the undo, for extension-counts.
(struct chain (kind [entries #:mutable]))
(define (make-chain kind) (chain kind '()))
(define (chain-add! c v)
  (define entry (mcons v #f))                ; its own identity, so the same value added twice goes twice
  (set-chain-entries! c (cons entry (chain-entries c)))
  (register-undo! (chain-kind c) (lambda () (set-chain-entries! c (remq entry (chain-entries c))))))
(define (chain-values c) (map mcar (chain-entries c)))
;; The innermost entry, or #f when the chain is empty.
(define (chain-first c) (and (pair? (chain-entries c)) (mcar (car (chain-entries c)))))

;; A registry (idiom review C1): a table whose every key is a chain. registry-set! puts a value over the key's
;; current one; unloading the extension that set it takes only that entry away, so what another extension set
;; before or after comes back or stays, whatever order they unload in. (A hand-rolled table that saves the old
;; value and restores it at unload brings back a value whose extension has already gone.) The new registries
;; are made on it; the older hand-rolled ones move onto it one at a time.
(struct registry (kind table))   ; table: key -> list of entries, newest first; an entry is (mcons value #f)
(define (make-registry kind) (registry kind (make-hash)))
(define (registry-set! r key v)
  (define entry (mcons v #f))
  (define t (registry-table r))
  (hash-set! t key (cons entry (hash-ref t key '())))
  (register-undo! (registry-kind r)
                  (lambda ()
                    (define left (remq entry (hash-ref t key '())))
                    (if (null? left) (hash-remove! t key) (hash-set! t key left)))))
;; The value set last for key, or default (a value, or a thunk called) when none is.
(define (registry-ref r key [default #f])
  (define es (hash-ref (registry-table r) key '()))
  (cond [(pair? es) (mcar (car es))]
        [(procedure? default) (default)]
        [else default]))
(define (registry-keys r) (hash-keys (registry-table r)))
;; (key . value) for every key, each with its current value.
(define (registry->list r)
  (for/list ([(k es) (in-hash (registry-table r))]) (cons k (mcar (car es)))))
