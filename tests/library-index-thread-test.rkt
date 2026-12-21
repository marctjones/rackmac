#lang racket/base
;; The Library index's background thread loads no modules (#921). Racket does not guard a module's instantiation
;; between threads, so a load there could leave the window's thread with a module half instantiated: once, that broke
;; the Markdown menu commands and Return in a list for the whole session, on some launches only. This checks the cause,
;; which is the same on every run, not the collision.
(require rackunit racket/file racket/runtime-path
         (only-in "../rackmac/ext/library/index.rkt"
                  enable-library-index! disable-library-index! library-index-wait!))
(define-runtime-path database "../rackmac/ext/library/database.rkt")

(define window-thread (current-thread))
(define loaded-elsewhere '())   ; what another thread asked for that was not declared yet
(define app-resolver (current-module-name-resolver))
(define recording-resolver
  (case-lambda
    [(name from) (app-resolver name from)]
    [(path from stx load?)
     (when (and load? (not (eq? (current-thread) window-thread)))
       (define name (app-resolver path from stx #f))
       (unless (module-declared? name #f) (set! loaded-elsewhere (cons path loaded-elsewhere))))
     (app-resolver path from stx load?)]))

(define dir (make-temporary-file "rackmac-index-~a" 'directory))
(dynamic-wind
 void
 (lambda ()
   (test-case "enabling the index loads the database modules on the calling thread only"
     (check-false (module-declared? 'db/base #f) "the test must start without db/base, or it shows nothing")
     (parameterize ([current-module-name-resolver recording-resolver])   ; the index's thread inherits it
       (enable-library-index! #:file (build-path dir "index.sqlite"))
       (library-index-wait!)
       (disable-library-index!))
     (check-equal? loaded-elsewhere '())))
 (lambda () (delete-directory/files dir)))

(test-case "database.rkt exports variables, not macros, so looking one up by name expands nothing"
  (dynamic-require database (void))
  (define-values (variables macros) (module->exports database))
  (check-equal? macros '())
  (check-true (pair? variables)))
