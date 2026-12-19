#lang racket/base
;; Platform detection and per-platform paths. `current-platform` is a parameter so
;; tests can exercise Windows key resolution from a Mac.
(provide current-platform mac? windows? config-dir init-file-path reveal-argv launch!)

(define current-platform
  (make-parameter (case (system-type 'os)
                    [(macosx) 'mac]
                    [(windows) 'windows]
                    [else 'linux])))

(define (mac?) (eq? (current-platform) 'mac))
(define (windows?) (eq? (current-platform) 'windows))

;; The person's config folder. A smoke run (RACKMAC_SMOKE) or a test (RACKMAC_TEST) must name a throwaway one in
;; RACKMAC_HOME: without it, this raises instead of reading or writing the person's real folder (a smoke run once
;; rewrote the owner's session and recents that way). tests/isolated-home.rkt sets both.
(define (config-dir)
  (cond [(getenv "RACKMAC_HOME") => string->path]
        [(or (getenv "RACKMAC_SMOKE") (getenv "RACKMAC_TEST"))
         (error 'config-dir "~a is set but RACKMAC_HOME is not: refusing the person's real config folder; set RACKMAC_HOME to a temporary folder"
                (if (getenv "RACKMAC_SMOKE") "RACKMAC_SMOKE" "RACKMAC_TEST"))]
        [(windows?) (build-path (or (getenv "APPDATA") (find-system-path 'home-dir)) "rackmac")]
        [else (build-path (find-system-path 'home-dir) ".config" "rackmac")]))

(define (init-file-path) (build-path (config-dir) "init.rkt"))

;; The argv for showing `path` in the platform's file manager, one entry per process
;; argument (the first is the executable name, resolved with find-executable-path).
(define (reveal-argv path)
  (cond [(windows?) (list "explorer" (format "/select,~a" (path->string path)))]
        [(mac?) (list "open" "-R" (path->string path))]
        [else (list "xdg-open" (path->string (let-values ([(base name dir?) (split-path path)]) base)))]))

;; Starts the program argv names (found on the PATH) with its arguments and does not wait: #t, or #f
;; when there is no such program. Reveal in Finder, the Library and Templates open things with it.
;; subprocess returns 4 values (process, stdout, stdin, stderr); the pipes are closed right
;; away since nothing reads or writes them. Factored so a test can run it with a harmless
;; argv and prove the arity is right, without popping an actual Finder/Explorer window.
(define (launch! argv)
  (define exe (find-executable-path (string->path (car argv))))
  (cond
    [exe
     (define-values (proc out in err) (apply subprocess #f #f #f exe (cdr argv)))
     (close-input-port out) (close-output-port in) (close-input-port err)
     #t]
    [else #f]))
