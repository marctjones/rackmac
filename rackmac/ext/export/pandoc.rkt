#lang racket/base
;; Finding pandoc (#278), which converts notes to and from Word (#280, #281). A double-clicked
;; Rackmac.app does not inherit the shell's PATH, so the usual install locations are tried by
;; absolute path first, then PATH. Pandoc 3.0 or later is required. The answer is cached until
;; reset-pandoc! (after the user installs pandoc). Nothing here raises: a missing or broken
;; pandoc is a status, and the Export/Import commands grey out with a hint.
(require racket/list racket/string racket/port racket/system "../../smoke-registry.rkt")
(provide find-pandoc pandoc-status pandoc-available? pandoc-version-of reset-pandoc!
         pandoc-candidates pandoc-minimum pandoc-install-hint)

(define pandoc-minimum '(3 0))

(define pandoc-install-hint
  (format "Word export and import need pandoc 3 or later. Install it from pandoc.org, or with ~a."
          (case (system-type 'os)
            [(macosx) "Homebrew: brew install pandoc"]
            [(windows) "winget: winget install JohnMacFarlane.Pandoc"]
            [else "your system's package manager, for example: sudo apt install pandoc"])))

;; Where to look, in order: each system's installers' absolute places first (an app started from the
;; Dock, the Start menu or a desktop launcher may have no shell PATH), then PATH. A parameter of thunks
;; so tests can supply their own; a thunk may answer #f.
(define (under-env var . parts) (lambda () (let ([d (getenv var)]) (and d (apply build-path d parts)))))
(define pandoc-candidates
  (make-parameter
   (append
    (case (system-type 'os)
      [(macosx) (list (lambda () (string->path "/opt/homebrew/bin/pandoc"))   ; Homebrew on Apple silicon
                      (lambda () (string->path "/usr/local/bin/pandoc")))]    ; Homebrew on Intel, the installer
      [(windows) (list (under-env "LOCALAPPDATA" "Pandoc" "pandoc.exe")       ; the installer, for one person
                       (under-env "ProgramFiles" "Pandoc" "pandoc.exe"))]     ; the installer, for everyone
      [else (list (lambda () (string->path "/usr/bin/pandoc"))               ; the distribution's package
                  (lambda () (string->path "/usr/local/bin/pandoc")))])
    (list (lambda () (find-executable-path "pandoc"))))))                     ; PATH, when there is one

;; "pandoc 3.1.2" (first line of --version) -> '(3 1 2); #f when it can't be read. Waits at
;; most two seconds, so a hung binary can't stall the app.
(define (pandoc-version-of path)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (define-values (sp out in err) (subprocess #f #f #f path "--version"))
    (close-output-port in)
    (define result (sync/timeout 2 sp))
    (define text (if result (port->string out) ""))
    (unless result (subprocess-kill sp #t))
    (close-input-port out) (close-input-port err)
    (define m (regexp-match #px"^pandoc(?:\\.exe)? ([0-9]+(?:\\.[0-9]+)*)" text))
    (and m (map string->number (string-split (cadr m) ".")))))

(define (version>=? v min)
  (let loop ([v v] [m min])
    (cond [(null? m) #t]
          [(null? v) (loop '(0) m)]
          [(> (car v) (car m)) #t]
          [(< (car v) (car m)) #f]
          [else (loop (cdr v) (cdr m))])))

;; RACKMAC_PANDOC, when set, is the only place looked: a pandoc outside the usual locations (any platform), and the
;; smoke test's fake one (the loader gives each built-in its own namespace, so a test cannot reach this module's
;; parameter). The cache holds the value it was computed for, so changing the variable is seen at once.
(define (env-candidates)
  (define e (getenv "RACKMAC_PANDOC"))
  (and e (list (lambda () (string->path e)))))

;; 'ok with the path and version, 'too-old with the best one found, or 'missing.
(define cache #f)                       ; (cons RACKMAC_PANDOC's value status), or #f
(define (reset-pandoc!) (set! cache #f))

(define (pandoc-status)
  (define env (getenv "RACKMAC_PANDOC"))
  (unless (and cache (equal? (car cache) env))
    (set! cache
          (cons env
          (let loop ([cs (or (env-candidates) (pandoc-candidates))] [old #f])
            (cond
              [(null? cs) (or old (list 'missing))]
              [else
               (define p (with-handlers ([exn:fail? (lambda (e) #f)]) ((car cs))))
               (define v (and p (file-exists? p) (memq 'execute (file-or-directory-permissions p))
                              (pandoc-version-of p)))
               (cond
                 [(not v) (loop (cdr cs) old)]
                 [(version>=? v pandoc-minimum) (list 'ok p v)]
                 [else (loop (cdr cs) (or old (list 'too-old p v)))])])))))
  (cdr cache))

(define (pandoc-available?) (eq? (car (pandoc-status)) 'ok))
(define (find-pandoc) (and (pandoc-available?) (cadr (pandoc-status))))

;; The startup smoke's pandoc check (smoke-registry.rkt): a double-clicked app has no shell PATH, so pandoc
;; must be found by absolute path. The same line smoke.rkt's own check-pandoc prints; smoke.rkt runs this one
;; instead once Export moves to ext/ (fast path §4).
(register-smoke-check!
 "pandoc"
 (lambda ()
   (define s (pandoc-status))
   (case (car s)
     [(ok) (list (absolute-path? (cadr s))
                 (format "~a (version ~a)" (cadr s) (string-join (map number->string (caddr s)) ".")))]
     [(too-old) (list #f (format "~a is too old" (cadr s)))]
     [else (list #f "not found")])))
