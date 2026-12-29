#lang racket/base
;; Which program reads PDF files (docs/PDF.md): the one place that names it. The library rackmac-pdf talks to whatever is started here, and a test puts a
;; stand-in there.
(require racket/contract/base racket/path racket/runtime-path (only-in "../rally/rally/platform/processes.rkt" launch-sandboxed-worker sandbox-problem worker-kill! worker-stderr worker-stdin worker-stdout worker-subprocess) "late.rkt")
(require-late "../rackmac-pdf/main.rkt" program program?)
(provide
 (contract-out
  ;; What starts one; or, in words for the person, why no PDF file can be read here.
  [pdf-program (-> (or/c string? (-> program?)))]
  [use-pdf-program! (-> (or/c string? (-> program?)) void?)]
  ;; The one in the folder that is shipped with Rackmac, or why there is none.
  [shipped-pdf-program (-> path? (or/c string? (-> program?)))]
  ;; Such a procedure for a program and its arguments. It runs in the system's sandbox and may read those files and folders alone; where there is no sandbox it is not started.
  [sandboxed-pdf-program (->* (path? (listof string?)) (#:read (listof path?) #:environment (listof (cons/c string? string?))) (or/c string? (-> program?)))]))

;; Excise's program, where the package has put it (tools/package/pdf-program.rkt). A checkout has none.
(define-runtime-path shipped "../excise-pages")
(define (shipped-pdf-program folder)
  (define command (build-path folder (if (eq? (system-type 'os) 'windows) "excise-pages.exe" "excise-pages")))
  (if (file-exists? command)
      (sandboxed-pdf-program command '() #:read (list folder) #:environment for-its-memory)
      "This copy of Rackmac came without the program that reads PDF files."))

(define its #f)              ; looked for when the first file is opened
(define (pdf-program)
  (unless its (set! its (shipped-pdf-program (simple-form-path shipped))))
  its)
(define (use-pdf-program! p) (set! its p))

(define megabytes 1500)
;; A Linux without systemd limits the addresses that a program may take, and not the memory it uses. Excise's program is made with .NET, which takes 1.3 GB of addresses at its start, and
;; the system's allocator 64 MB for each thread, so with 200 MB in use it could draw no larger page. These are 640 MB for its heap, which a file of 500 MB fits in, and two such areas.
(define for-its-memory (if (eq? (system-type 'os*) 'linux) '(("DOTNET_GCRegionRange" . "28000000") ("MALLOC_ARENA_MAX" . "2")) '()))
(define (sandboxed-pdf-program command arguments #:read [read '()] #:environment [environment '()])
  (define problem (sandbox-problem))
  (cond
    [problem
     (log-warning "rackmac: PDF files are not read: ~a" problem)
     "Rackmac reads PDF files only where the system can keep the program that does it apart, and here it cannot."]
    [else
     (lambda ()
       (define w (launch-sandboxed-worker command arguments #:read read #:environment environment #:memory-limit megabytes))
       (program (worker-stdin w) (worker-stdout w) (worker-stderr w) (worker-subprocess w) (lambda () (worker-kill! w))))]))
