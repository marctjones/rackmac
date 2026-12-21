#lang racket/base
;; Capabilities for third-party extensions (A6, #656; owner decision 2026-12-20: "yes, with a grant in Settings").
;;
;; A third-party extension declares the files, network hosts and programs it uses, in a `capabilities` submodule of
;; its main file. The declaration is read, not run: nothing of the extension executes before its limits are known.
;;
;;   (module capabilities racket/base
;;     (provide files network programs)
;;     (define files '("~/Documents/Invoices" (write "~/Documents/Invoices/out")))  ; read, or (write path)
;;     (define network '("api.example.com"))                                       ; host names
;;     (define programs '("git")))                                                 ; names on PATH, or full paths
;;
;; The loader runs the extension's load, and every call made as it (owner.rkt's call-as-extension: its commands,
;; hooks and wraps), under a security guard (Racket's `current-security-guard`) built from that declaration plus what
;; the person granted (`grant-capability!`, kept in <config>/extension-grants.rktd, which a third-party extension can
;; neither read nor write). A refused access raises, names the extension and what it reached, and is kept in
;; `recent-refusals` so a grant command can offer it. Built-ins are trusted: they get no guard.
;;
;; What every guarded extension may do without declaring it: read Racket's installation and Rackmac's own code (it
;; must load), read and write its own folder (compiled code) and the temporary folder, read and write Rackmac's
;; config folder except the grants file (its settings and state), and open the documents the person has open.
(require racket/contract/base racket/list racket/path racket/string racket/file setup/dirs
         "platform.rkt")
(provide
 (contract-out
  [struct capability ([reads (listof path?)] [writes (listof path?)] [hosts (listof string?)]
                      [programs (listof path?)])]
  [no-capabilities capability?]
  [read-capabilities (-> path-string? capability?)]
  [capability-union (-> capability? capability? capability?)]
  [extension-grant (-> string? capability?)]
  [grant-capability! (-> string? (or/c 'read 'write 'network 'program) (or/c path-string? string?) void?)]
  [revoke-grants! (-> string? void?)]
  [make-extension-guard (->* (string? capability? (or/c #f path?))
                             (#:open-documents (-> (listof path?)) #:code (listof path?))
                             security-guard?)]
  [struct refusal ([extension string?] [kind (or/c 'read 'write 'execute 'network)] [target string?])]
  [recent-refusals (-> (listof refusal?))]
  [refusal-description (-> refusal? string?)]
  [grants-file (-> path?)]))

(struct capability (reads writes hosts programs) #:transparent)
(define no-capabilities (capability '() '() '() '()))
(define (capability-union a b)
  (capability (remove-duplicates (append (capability-reads a) (capability-reads b)))
              (remove-duplicates (append (capability-writes a) (capability-writes b)))
              (remove-duplicates (append (capability-hosts a) (capability-hosts b)))
              (remove-duplicates (append (capability-programs a) (capability-programs b)))))

;; ---- paths ----------------------------------------------------------------------------------------------------------

(define (expand p)
  (define s (if (path? p) (path->string p) p))
  (simplify-path
   (path->complete-path
    (cond [(equal? s "~") (find-system-path 'home-dir)]
          [(string-prefix? s "~/") (build-path (find-system-path 'home-dir) (substring s 2))]
          [else (string->path s)]))))
;; whether p is root or below it (both complete, simplified)
(define (under? p root)
  (define ps (explode-path p))
  (define rs (explode-path root))
  (and (<= (length rs) (length ps)) (equal? (take ps (length rs)) rs)))
(define (program-path p)
  (define s (if (path? p) (path->string p) p))
  (if (or (absolute-path? s) (regexp-match? #rx"[/\\\\]" s))
      (expand s)
      (let ([found (find-executable-path s)]) (if found (simplify-path found) (expand s)))))

;; ---- the declaration, read as data ------------------------------------------------------------------------------

;; The `capabilities` submodule's three literals. A file without one declares nothing. A malformed entry is
;; ignored: declaring less only means more is refused.
(define (read-capabilities file)
  (define forms
    (with-handlers ([exn:fail? (lambda (e) '())])
      (call-with-input-file file
        (lambda (in)
          (port-count-lines! in)
          (parameterize ([read-accept-reader #t] [read-accept-lang #t])
            (define m (syntax->datum (read-syntax file in)))
            (if (and (pair? m) (eq? (car m) 'module) (>= (length m) 3))
                (let ([body (cdddr m)])
                  (if (and (= 1 (length body)) (pair? (car body)) (eq? (caar body) '#%module-begin))
                      (cdar body)
                      body))
                '()))))))
  (define sub
    (for/first ([f (in-list forms)]
                #:when (and (pair? f) (memq (car f) '(module module*)) (pair? (cdr f)) (eq? (cadr f) 'capabilities)))
      f))
  (define (literal name)
    (or (and sub
             (for/first ([f (in-list (cdddr sub))]
                         #:when (and (list? f) (= 3 (length f)) (eq? (car f) 'define) (eq? (cadr f) name)
                                     (let ([v (caddr f)]) (and (pair? v) (eq? (car v) 'quote) (pair? (cdr v))
                                                               (list? (cadr v))))))
               (cadr (caddr f))))
        '()))
  (define files (literal 'files))
  (capability (for/list ([e (in-list files)] #:when (string? e)) (expand e))
              (for/list ([e (in-list files)]
                         #:when (and (list? e) (= 2 (length e)) (eq? (car e) 'write) (string? (cadr e))))
                (expand (cadr e)))
              (filter string? (literal 'network))
              (for/list ([p (in-list (literal 'programs))] #:when (string? p)) (program-path p))))

;; ---- grants, kept by the core ------------------------------------------------------------------------------------

(define (grants-file) (build-path (config-dir) "extension-grants.rktd"))
;; name -> (hash 'read (paths as strings) 'write ... 'network (hosts) 'program (paths as strings))
(define (read-grants)
  (define f (grants-file))
  (define v (with-handlers ([exn:fail? (lambda (e) #f)])
              (and (file-exists? f) (call-with-input-file f read))))
  (if (hash? v) v (hash)))
(define (write-grants! h)
  (make-directory* (config-dir))
  (call-with-output-file (grants-file) (lambda (out) (write h out)) #:exists 'truncate/replace))

(define (extension-grant name)
  (define g (hash-ref (read-grants) name (hash)))
  (define (strings k) (filter string? (hash-ref g k '())))
  (capability (map expand (strings 'read)) (map expand (strings 'write)) (strings 'network)
              (map program-path (strings 'program))))

;; The person's grant, from the core only (a grant command): a write includes reading.
(define (grant-capability! name kind what)
  (define s (if (path? what) (path->string what) what))
  (define value (case kind
                  [(read write) (path->string (expand s))]
                  [(program) (path->string (program-path s))]
                  [else s]))
  (define all (read-grants))
  (define g (hash-ref all name (hash)))
  (write-grants! (hash-set all name (hash-update g kind (lambda (l) (remove-duplicates (append l (list value))))
                                                 '()))))
(define (revoke-grants! name) (write-grants! (hash-remove (read-grants) name)))

;; ---- refusals ----------------------------------------------------------------------------------------------------

(struct refusal (extension kind target) #:transparent)
(define refusals '())                       ; newest first, at most 20
(define (recent-refusals) refusals)
(define (note-refusal! r)
  (set! refusals (cons r (take (remove r refusals) (min 19 (length (remove r refusals)))))))
(define (refusal-description r)
  (format "~a may not ~a ~a: it did not declare it, and it is not granted"
          (refusal-extension r)
          (case (refusal-kind r)
            [(read) "read"] [(write) "write"] [(execute) "run"] [(network) "connect to"])
          (refusal-target r)))
(define (refuse! r)
  (note-refusal! r)
  (raise (exn:fail:filesystem (string-append (refusal-description r)
                                             ". Grant it with the command Grant Extension Permission.")
                              (current-continuation-marks))))

;; ---- the guard ---------------------------------------------------------------------------------------------------

;; What every guarded extension may read, and write, without a declaration.
(define (always-readable dir code)
  (append code
          (filter path? (list (find-config-dir) (find-collects-dir) (find-pkgs-dir) (find-user-pkgs-dir) (find-share-dir)
                              (find-lib-dir) (find-user-collects-dir)))
          (list (find-system-path 'collects-dir) (find-system-path 'addon-dir) (find-system-path 'temp-dir)
                (simplify-path (path->complete-path (find-system-path 'pref-dir))))
          (current-library-collection-paths)
          (current-library-collection-links)
          (map (lambda (p) (simplify-path (path->complete-path p)))
               (filter path? (list (find-system-path 'exec-file))))
          (if dir (list dir) '())
          (list (config-dir))))
(define (always-writable dir)
  (append (list (find-system-path 'temp-dir) (config-dir)) (if dir (list dir) '())))

;; name: the extension's; dir: its own folder (#f for none); open-documents: the paths of the documents open now;
;; code: Rackmac's own code (the checkout, or the app's folder), which it must read to load.
(define (make-extension-guard name declared dir #:open-documents [open-documents (lambda () '())] #:code [code '()])
  (define cap (capability-union declared (extension-grant name)))
  (define (norm l) (for/list ([p (in-list l)] #:when (path? p)) (simplify-path (path->complete-path p))))
  (define read-roots (norm (append (always-readable dir code) (capability-reads cap) (capability-writes cap))))
  (define write-roots (norm (append (always-writable dir) (capability-writes cap))))
  (define programs (capability-programs cap))
  (define hosts (map string-downcase (capability-hosts cap)))
  (define grants (simplify-path (path->complete-path (grants-file))))
  (define (document? p) (for/or ([d (in-list (open-documents))]) (equal? (simplify-path (path->complete-path d)) p)))
  (make-security-guard
   (current-security-guard)
   (lambda (who path modes)
     (when path
       (define p (simplify-path (path->complete-path path)))
       (define writes? (or (memq 'write modes) (memq 'delete modes)))
       (cond
         [(equal? p grants) (refuse! (refusal name (if writes? 'write 'read) (path->string p)))]
         [(memq 'execute modes)
          (unless (member p programs) (refuse! (refusal name 'execute (path->string p))))]
         [writes?
          (unless (or (ormap (lambda (r) (under? p r)) write-roots) (document? p))
            (refuse! (refusal name 'write (path->string p))))]
         [(memq 'read modes)
          (unless (or (ormap (lambda (r) (under? p r)) read-roots) (document? p))
            (refuse! (refusal name 'read (path->string p))))]
         [else (void)])))                       ; 'exists: whether a file is there is not its content
   (lambda (who host port mode)
     (define h (and host (string-downcase host)))
     (unless (and h (eq? mode 'client)
                  (for/or ([allowed (in-list hosts)])
                    (or (equal? allowed h)
                        (and (string-prefix? allowed "*.") (string-suffix? h (substring allowed 1))))))
       (refuse! (refusal name 'network (if host (format "~a:~a" host port) (format "a server on port ~a" port))))))
   (lambda (who a b) (void))))
