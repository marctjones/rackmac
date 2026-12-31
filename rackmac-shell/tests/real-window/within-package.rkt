#lang racket/base
;; Runs a test of rackmac-shell/tests with the files and the program of a packaged application, and with nothing else of Racket's but rackunit. So a module that the
;; application needs and does not have is missing here too, and what starts a Racket starts the application's own (rackmac #684, #939).
;;
;; package-test.rkt copies the application, puts the tests and rackunit into the copy with add-tests!, and has its program run this file, which is among them:
;;   Rackmac --racket .../rackmac-shell/tests/real-window/within-package.rkt        with the test's name in RACKMAC_TEST_WITHIN
;; The copy opens no window: every test has the windowless host.
(module+ main
  (require racket/runtime-path)
  (define-runtime-path shell "../..")
  (define test (simplify-path (build-path shell "tests" (getenv "RACKMAC_TEST_WITHIN"))))
  ;; as start.rkt says it to Rackmac. The whole application is some folders above
  (define (its file) (simplify-path (build-path shell file)))
  (define application
    (let up ([p (simplify-path (path->complete-path shell))])
      (define-values (above _name _dir?) (split-path p))
      (if (directory-exists? (build-path p (if (eq? (system-type 'os) 'macosx) "Contents" "lib/plt"))) p (up above))))
  ((dynamic-require (its "program.rkt") 'run-by!) (path->complete-path (find-system-path 'run-file) (find-system-path 'orig-dir)) '("--racket") application)
  (dynamic-require (its "tests/isolated.rkt") #f)      ; before all that is Rackmac's
  (dynamic-require (its "pictures-apart.rkt") #f)      ; which main.rkt requires: how this program is started to decode pictures
  (dynamic-require test #f)
  (define counts ((dynamic-require 'rackunit/log 'test-log) #:display? #t #:exit? #f))
  (exit (if (zero? (car counts)) 0 1)))

(require racket/contract/base racket/file racket/path racket/string racket/system)
(provide (contract-out [add-tests! (-> path? path? void?)]))     ; the repository, and the folder app of an application

(define (add-tests! repository app)
  (define (files-in folder)
    (define out (open-output-string))
    (parameterize ([current-output-port out] [current-directory folder])
      (unless (system* (find-executable-path "git") "ls-files" "-z") (error 'add-tests! "git ls-files failed in ~a" folder)))
    (string-split (get-output-string out) "\0"))
  (define (put! from to) (make-parent-directory* to) (copy-file from to #t))
  (for* ([its (in-list '("." "rally"))] [file (in-list (files-in (build-path repository its)))]
         #:when (and (regexp-match? #rx"(^|/)(tests|rally-tests)/" file) (file-exists? (build-path repository its file))))
    (put! (build-path repository its file) (build-path app its file)))
  ;; the collection of rackunit, which two of Racket's packages have parts of, and what of raco it needs
  (for* ([file (in-list '("main.rkt" "log.rkt"))] [folder (in-value (path-only (collection-file-path file "rackunit")))] [from (in-directory folder)] #:when (file-exists? from))
    (define to (build-path app "collects" "rackunit" (find-relative-path folder from)))
    (put! from to)
    (file-or-directory-modify-seconds to (file-or-directory-modify-seconds from)))
  (put! (collection-file-path "testing.rkt" "raco") (build-path app "collects" "raco" "testing.rkt")))
