#lang racket/base
;; Is Pollen installed? (#428, epic E22 Publishing.) Pollen is a separate Racket package that is
;; optional: Rackmac never bundles it and never installs it for the user (docs/PUBLISHING-DESIGN.md
;; principle 5), so the Pollen Languages and the server commands appear only when this says yes,
;; the same way the Word commands follow pandoc (rackmac/pandoc.rkt, #278). The answer is cached
;; until `reset-pollen!` (Get Pollen calls it, so installing Pollen is picked up without a restart).
;; Nothing here raises: a missing or unreadable Pollen is a status.
;;
;; How it is detected, and why that is safe: Pollen is "there" when its `pollen` collection can be
;; located. That is a lookup, `collection-file-path`, which only resolves a path against the
;; collection directories and the package links; it never loads or runs a module of the
;; collection. Pollen is not `require`d into Rackmac's own process (that would run its code, and
;; make the app depend on it). `raco pkg show` was rejected as the check: it starts another
;; process, takes about a second, and reads the package database rather than answering the real
;; question, which is whether `raco pollen` will work.
;;
;; One gap the in-process lookup cannot close: inside the packaged Rackmac.app the process sees the
;; collections embedded in the app, not the user's own Racket installation, which is where Pollen
;; lives and where its server runs. So when the running program is not itself a `racket`
;; executable, the same lookup is made by the user's `racket` (found as Preview finds it) in a
;; short-lived process running one fixed expression, with a time limit. Neither route has been
;; exercised against a real Pollen install (none is installed on the development machine), only
;; against the `racket` collection and a made-up one, and against stand-ins in tests/pollen-*.
(require racket/port racket/string compiler/find-exe
         (only-in "scribble-build.rkt" find-scribble-racket))
(provide pollen-status pollen-available? reset-pollen! pollen-candidates
         collection-path-in-process collection-path-via-racket
         pollen-install-command pollen-package)

(define pollen-package "pollen")
;; The exact text a person runs themselves, in Terminal. Rackmac never runs it.
(define pollen-install-command "raco pkg install pollen")

;; The directory of the `pollen` collection's info file, or #f. A file that every collection
;; has, so this does not depend on which modules a version of Pollen contains.
(define (collection-path-in-process coll)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (collection-file-path "../../info.rkt" coll #:fail (lambda (msg) #f))))

;; The same lookup made by another `racket`: prints the path, or nothing. Waits at most five
;; seconds. The expression is fixed; no document text is ever part of it.
(define (collection-path-via-racket racket coll)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (define expr
      (format "(let ([p (collection-file-path \"info.rkt\" ~s #:fail (lambda (m) #f))]) (when p (write-string (path->string p))))"
              coll))
    (define-values (sp out in err)
      (subprocess #f #f #f racket "-l" "racket/base" "-e" expr))
    (close-output-port in)
    (define done (sync/timeout 5 sp))
    (define text (if done (port->string out) ""))
    (unless done (subprocess-kill sp #t))
    (close-input-port out) (close-input-port err)
    (define t (string-trim text))
    (and done (eqv? (subprocess-status sp) 0) (not (string=? t "")) (string->path t))))

;; Is the running program a plain `racket`? Then its own collection lookup is the user's.
(define (running-plain-racket?)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (define exe (find-exe))
    (and exe
         (let-values ([(base name dir?) (split-path exe)])
           (member (path->string name) '("racket" "racket.exe" "Racket.exe")))
         #t)))

;; Where to look, in order; each thunk gives the path found or #f. A parameter so tests can fake
;; Pollen being present or absent without it being installed.
(define pollen-candidates
  (make-parameter
   (list (lambda () (collection-path-in-process pollen-package))
         (lambda () (and (not (running-plain-racket?))
                         (let ([racket (find-scribble-racket)])
                           (and racket (collection-path-via-racket racket pollen-package))))))))

;; '(ok path) or '(missing).
(define cache #f)
(define (reset-pollen!) (set! cache #f))

(define (pollen-status)
  (unless cache
    (set! cache
          (or (for/or ([c (in-list (pollen-candidates))])
                (define p (with-handlers ([exn:fail? (lambda (e) #f)]) (c)))
                (and p (list 'ok p)))
              (list 'missing))))
  cache)

(define (pollen-available?) (eq? (car (pollen-status)) 'ok))
