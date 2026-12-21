#lang racket/base
;; Loading an extension (docs/KERNEL.md §9.3, docs/TRUST.md §5): its manifest is read as data, its owner and limits are
;; made, and only then is anything of it read, expanded or run, all of it as that owner.
(require racket/match racket/path
         "ambient.rkt" "data-reader.rkt" "errors.rkt" "register.rkt")
(provide (struct-out manifest) (struct-out exn:fail:rackmac:manifest) read-manifest parse-manifest capability-request?
         load-unit!)

(struct exn:fail:rackmac:manifest exn:fail (field))
;; requests: what the unit asks for, as data. Nothing is granted here (docs/TRUST.md §9).
(struct manifest (name id version api main layer requests source) #:transparent)

(define (bad field fmt . args)
  (raise (exn:fail:rackmac:manifest (format "extension.rktd: ~a: ~a" field (apply format fmt args)) (current-continuation-marks) field)))

(define (read-manifest file)
  (define datum
    (with-handlers ([exn:fail:read? (lambda (e) (bad 'file "it cannot be read: ~a" (exn-message e)))]
                    [exn:fail:filesystem? raise]
                    [exn:fail? (lambda (e) (bad 'file "~a" (exn-message e)))])
      (call-with-input-file file read-data)))
  (parse-manifest datum))

(define (capability-request? v)
  (match v
    [(list 'folder (? string?) (or 'read 'read-write)) #t]
    [(list 'network (? string?) (? (lambda (p) (and (exact-positive-integer? p) (< p 65536))))) #t]
    [(list 'program (? string?)) #t]
    [_ #f]))
;; A module inside the unit: no root, and no way up.
(define (inside? s)
  (and (string? s) (relative-path? s) (not (string=? s ""))
       (for/and ([part (in-list (explode-path s))]) (path? part))))

(define known-fields '(name id version api main layer capabilities source))
(define (parse-manifest datum)
  (define fields
    (match datum
      [(list 'extension (cons (? symbol? names) values) ...) (map cons names values)]
      [_ (bad 'file "it is not (extension (field value ...) ...)")]))
  (for ([f (in-list fields)])
    (unless (memq (car f) known-fields) (bad (car f) "there is no such field"))
    (when (> (length (filter (lambda (g) (eq? (car g) (car f))) fields)) 1) (bad (car f) "it is given twice")))
  (define (field name ok? expected [default (lambda () (bad name "it is missing"))])
    (match (assq name fields)
      [#f (default)]
      [(list _ v) #:when (ok? v) v]
      [(cons _ vs) (bad name "expected ~a, got ~s" expected vs)]))
  (define (text? v) (and (string? v) (not (string=? v ""))))
  (manifest (field 'name text? "a string")
            (field 'id (lambda (v) (and (string? v) (regexp-match? #px"^[a-z0-9][a-z0-9-]*$" v))) "small letters, digits and hyphens, in quotes")
            (field 'version text? "a string")
            (field 'api exact-positive-integer? "a whole number")
            (field 'main inside? "a file inside the extension's folder" (lambda () "main.rkt"))
            (field 'layer (lambda (v) (memq v '(confined trusted))) "confined or trusted" (lambda () 'confined))
            (match (assq 'capabilities fields)
              [#f '()]
              [(cons _ requests)
               (for ([q (in-list requests)] #:unless (capability-request? q)) (bad 'capabilities "~s is not a request Rackmac knows" q))
               requests])
            (field 'source text? "a string" (lambda () #f))))

;; ---- loading --------------------------------------------------------------------------------------

;; A namespace, and a module registry, of the unit's own: loading it again loads its file as it is then. The kernel and
;; everything it requires are attached from the running one, in their own phases, so the unit registers in this registry
;; (#781), and no file of the kernel's is read or run on the unit's account, wherever the kernel is installed (#922).
;; main.rkt, which has every public module, requires this one, so it is named here and not required.
(define kernel-main
  (module-path-index-join "../main.rkt" (variable-reference->module-path-index (#%variable-reference))))
(define kernel-name (resolved-module-path-name (module-path-index-resolve kernel-main)))
(define ours (variable-reference->empty-namespace (#%variable-reference)))

;; Racket does not guard a module's instantiation: a second thread that needs the module meanwhile sees it half made, and
;; a thread killed meanwhile leaves it so for good (#923). Units are safe from each other, each in a module registry of
;; its own. What they share is the kernel, so one thread, which nobody can stop, sees that all of it is there first.
(define asked (make-semaphore))
(define whole (make-semaphore))
(define (load-kernel)
  (semaphore-wait asked)
  (dynamic-wind void
                (lambda () (parameterize ([current-namespace ours]) (dynamic-require kernel-name #f)))
                (lambda () (semaphore-post whole))))   ; if it failed, attaching it says so
(void (call-in-kernel (lambda () (thread load-kernel))))

(define (unit-namespace)
  (semaphore-post asked)
  (sync (semaphore-peek-evt whole))
  (define fresh (parameterize ([current-namespace ours]) (make-empty-namespace)))
  (namespace-attach-module ours kernel-name fresh)
  fresh)

;; file: a module file, or a folder with extension.rktd. The layer is the caller's decision, never the manifest's: a
;; manifest's `layer` is a request (docs/TRUST.md §7). Gives (values owner 'loaded) or (values owner (list 'failed why)).
(define (load-unit! file #:layer [layer 'confined] #:limits [limits default-limits] #:id [id #f])
  (unless (memq (owner-layer (current-owner)) '(kernel service))
    (raise-refused "~a may not load an extension" (owner-id (current-owner))))
  (define unit (simplify-path (path->complete-path file)))
  (define m (and (directory-exists? unit) (read-manifest (build-path unit "extension.rktd"))))
  (define main (if m (build-path unit (manifest-main m)) unit))
  (define name (or id (string->symbol (string-append "ext:" (if m (manifest-id m) (path->string (path-replace-extension (file-name-from-path unit) #"")))))))
  (define o (make-owner name layer unit #:limits limits))
  (define namespace (unit-namespace))
  (define status
    (load-owner! o
                 (lambda ()
                   ;; Only source is loaded: no compiled file of the unit's, and none written beside it. A reader the
                   ;; source names is found and run here, inside the owner and its limits.
                   (parameterize ([current-namespace namespace]
                                  [current-load/use-compiled (source-only unit (current-load/use-compiled))]
                                  [read-accept-compiled #f])
                     (dynamic-require main #f)))))
  (values o status))

(define ((source-only unit default) path expected)
  (define folder (path->string (path->directory-path (if (directory-exists? unit) unit (path-only unit)))))
  (define p (path->string (simplify-path (path->complete-path path))))
  (define ours? (and (>= (string-length p) (string-length folder)) (string=? (substring p 0 (string-length folder)) folder)))
  (define (from-source)
    (define-values (base _name _dir?) (split-path path))
    (parameterize ([current-load-relative-directory base]) ((current-load) path expected)))
  (cond [(not ours?) (default path expected)]
        [(file-exists? path) (from-source)]
        ;; No file: Racket asks for submodules this way too, and a missing file is reported by the loader itself.
        [(and (pair? expected) (not (car expected))) (void)]
        [else (from-source)]))
