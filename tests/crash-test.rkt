#lang racket/base
;; #78: crash and kill test. Rackmac's editor core runs in a real subprocess -- never the GUI,
;; never main.rkt, nothing shown or focused -- driven by rackmac/recovery-worker.rkt (the
;; "headless core entry point"). It edits a document, waits for the autosave timer to write a
;; snapshot, and is then killed with a real SIGKILL (subprocess-kill's force? argument); a
;; second subprocess relaunches the same core and must recover the unsaved text from disk.
;;
;; The first two cases run with whatever engine the sweep chose (RACKMAC_TEXT_ENGINE, passed on);
;; the rest set it themselves, so a plain-text file is in the new text engine (TEXT-ENGINE-DESIGN
;; §8 Phase 3 item 4: its autosave written by a worker thread, its backup keeping the text and the
;; encoding apart) whatever the sweep, and the worker says which engine each tab really used.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/port racket/runtime-path racket/string)

(define-runtime-path worker-path "../rackmac/recovery-worker.rkt")
;; Not (find-system-path 'run-file): under `raco test` that names the `raco` launcher, not a
;; plain `racket` that can run a single .rkt file as a script.
(define racket-exe (or (find-executable-path (string->path "racket"))
                       (error 'crash-test "could not find the racket executable on PATH")))

(define dir (make-temporary-file "rackmac-crash~a" 'directory))
(define autosave-deadline-seconds (if (getenv "CI") 20 10))

(define (with-home thunk #:engine [engine 'inherit])
  (define envs (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! envs #"RACKMAC_HOME" (path->bytes dir))
  (unless (eq? engine 'inherit)
    (environment-variables-set! envs #"RACKMAC_TEXT_ENGINE" (if engine #"1" #"0")))
  ;; As CI runs it (.github/workflows/test.yml): with this set, rackmac/no-front.rkt once
  ;; printed a stray "#f" ahead of "autosaved", which failed this test only on CI.
  (environment-variables-set! envs #"RACKMAC_NO_FRONT" #"1")
  (parameterize ([current-environment-variables envs]) (thunk)))

;; Runs the worker in "edit" mode, waits for it to print "autosaved" (proof the debounced
;; autosave timer actually fired), then kills it with a real SIGKILL -- no cleanup, no
;; graceful shutdown, exactly what a crash looks like.
;; -> the kind of tab the worker edited: "engine" or "text".
(define (edit-then-kill! path text interval #:engine [engine 'inherit])
  (define kind #f)
  (with-home
   #:engine engine
   (lambda ()
     (define-values (sp out in err)
       (subprocess #f #f #f racket-exe worker-path "edit" path text (number->string interval)))
     (close-output-port in)
     ;; Returns as soon as the line arrives, so the deadline only matters when something is
     ;; wrong -- or on a slow CI runner, where starting Racket and racket/gui alone can take
     ;; several seconds, hence the longer budget there (as in pathological-test.rkt). The line
     ;; must be the FIRST one: anything else on stdout would break the worker protocol.
     (define line (sync/timeout autosave-deadline-seconds (read-line-evt out)))
     (define m (and (string? line) (regexp-match #px"^autosaved (engine|text)$" line)))
     (unless m (subprocess-kill sp #t) (subprocess-wait sp))
     (check-not-false m
                   (format "the worker's autosave timer fired before it was killed (waited up to ~a s; got ~s; stderr: ~a)"
                           autosave-deadline-seconds line
                           (if m "" (port->string err))))
     (set! kind (and m (cadr m)))
     (subprocess-kill sp #t)               ; force? = #t: SIGKILL on Unix/macOS
     (subprocess-wait sp)))
  kind)

;; Relaunches the worker in "recover" mode and returns the list of recovered documents' text.
(define (recover! #:engine [engine 'inherit])
  (map cdr (recover/kinds! #:engine engine)))
;; The same, as (kind . text) pairs.
(define (recover/kinds! #:engine [engine 'inherit])
  (with-home
   #:engine engine
   (lambda ()
     (define-values (sp out in err) (subprocess #f #f #f racket-exe worker-path "recover"))
     (close-output-port in)
     (define output (port->string out))
     (subprocess-wait sp)
     (define stderr-text (port->string err))
     (check-equal? (subprocess-status sp) 0 (format "recovery subprocess failed: ~a" stderr-text))
     (for/list ([m (in-list (regexp-match* #px"(?s:---RECOVERED---\n(engine|text)\n(.*?)\n---END---)" output
                                           #:match-select values))])
       (cons (cadr m) (caddr m))))))

;; A fresh RACKMAC_HOME's recovery folder for the cases below, so each sees only its own backup.
(define (clear-recovery!)
  (define r (build-path dir "recovery"))
  (when (directory-exists? r) (delete-directory/files r)))

(test-case "kill -9 while autosaved, then relaunch: the text comes back"
  (define path (path->string (build-path dir "crashed.md")))
  (edit-then-kill! path "text that must survive a crash" 0.2)
  (define recovered (recover!))
  (check-equal? (length recovered) 1 "exactly one document had unsaved work to recover")
  (check-true (string-contains? (car recovered) "text that must survive a crash")))

(test-case "recovering twice in a row is safe (idempotent once discarded/restored)"
  ;; The first recover! in the previous test-case restored and left the snapshot on disk
  ;; (restore keeps the file, matching #76's "Don't Save keeps it" rule) -- so recovering
  ;; again must still find it and must not error.
  (define recovered (recover!))
  (check-equal? (length recovered) 1 "the still-unsaved restored document is offered again"))

(test-case "the new engine: kill -9 after an autosave written by the worker, then relaunch"
  (clear-recovery!)
  (define path (path->string (build-path dir "engine.txt")))
  (call-with-output-file path (lambda (o) (write-string "first line\n" o)) #:exists 'truncate)
  (check-equal? (edit-then-kill! path "typed in the new engine " 0.2 #:engine #t) "engine"
                "the plain-text file opened in the new engine")
  (define recovered (recover/kinds! #:engine #t))
  (check-equal? (length recovered) 1)
  (check-equal? (car (car recovered)) "engine" "restored into the new engine")
  (check-equal? (cdr (car recovered)) "typed in the new engine first line\n"))

(test-case "the new engine: a Latin-1 file holding a character Latin-1 lacks still has a backup"
  (clear-recovery!)
  (define path (path->string (build-path dir "latin1.txt")))
  (call-with-output-file path (lambda (o) (write-bytes #"Caf\351 cr\350me\n" o)) #:exists 'truncate)
  (check-equal? (edit-then-kill! path "契約書 — " 0.2 #:engine #t) "engine"
                "the autosave of a text its file's encoding cannot hold was written")
  (define recovered (recover/kinds! #:engine #t))
  (check-equal? (map cdr recovered) (list "契約書 — Café crème\n") "the text, not encoded as the file is"))

(test-case "a backup from the new engine comes back with the engine's setting off"
  (clear-recovery!)
  (define path (path->string (build-path dir "engine-off.txt")))
  (call-with-output-file path (lambda (o) (write-string "kept\n" o)) #:exists 'truncate)
  (check-equal? (edit-then-kill! path "written in the engine; " 0.2 #:engine #t) "engine")
  (define recovered (recover/kinds! #:engine #f))
  (check-equal? recovered (list (cons "text" "written in the engine; kept\n"))
                "restored as an ordinary plain-text tab"))
