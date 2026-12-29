#lang racket/base
;; The program that reads PDF files, in the system's real sandbox (pdf-program.rkt): the stand-in of rackmac-pdf, since what is tried is how it is started, talked to and
;; ended there. Where the system has no sandbox, nothing starts.
(require "isolated.rkt" rackunit compiler/find-exe racket/list racket/path setup/dirs
         (only-in "../../rally/rally/platform/processes.rkt" sandbox-problem)
         "../../rackmac-pdf/main.rkt" "../../rackmac-pdf/tests/stand-in.rkt" "../pdf-program.rkt")
(define racket (find-exe))
(define reads (remove-duplicates (filter values (list (path-only racket) (find-collects-dir) (find-config-dir) (find-lib-dir) (find-dll-dir) (path-only (path-only stand-in-program)) (simplify-path (build-path stand-in-program 'up 'up))))))
(define start (sandboxed-pdf-program racket (list (path->string stand-in-program)) #:read (filter directory-exists? reads)))
(define (drawn f . areas)
  (define got (make-channel))
  (pdf-file-draw! f areas (lambda (_a pixels) (thread (lambda () (channel-put got (and pixels (subbytes pixels 0 4)))))))
  (for/list ([_ (in-list areas)]) (sync/timeout 100 got)))

(test-case "without the program in its folder, that is what is said"
  (check-equal? (shipped-pdf-program (find-system-path 'temp-dir)) "This copy of Rackmac came without the program that reads PDF files."))

(cond
  [(sandbox-problem) => (lambda (why) (check-regexp-match #rx"^Rackmac reads PDF files only where" start) (printf "not tried, for there is no sandbox here: ~a\n" why))]
  [else
   (test-case "a file is read there, and a page that ends the program or takes all memory is given up"
     (define f (make-pdf-file (stand-in-file '(page 10 10 (color 255 0 0)) '(page 10 10 (crash)) '(page 10 10 (hog)) '(page 10 10 (color 0 0 255) (words "Hello" 5 5))) start))
     (check-equal? (pdf-opened-sizes (pdf-file-open f)) (vector-immutable '(10 . 10) '(10 . 10) '(10 . 10) '(10 . 10)))
     (check-equal? (drawn f (pdf-area 0 1 0 0 4 4) (pdf-area 1 1 0 0 4 4) (pdf-area 2 1 0 0 4 4) (pdf-area 3 1 0 0 4 4)) (list (bytes 255 0 0 255) #f #f (bytes 0 0 255 255)))
     (check-equal? (pdf-words-text (pdf-file-words f 3)) "Hello"))
   (test-case "it can write no file"
     (define mark (build-path (find-system-path 'temp-dir) (format "rackmac-pdf-~a" (current-inexact-milliseconds))))
     (define f (make-pdf-file (stand-in-file `(page 10 10 (crash-once ,(path->string mark)))) start))
     (void (pdf-file-open f))
     (void (drawn f (pdf-area 0 1 0 0 4 4)))
     (check-false (file-exists? mark)))])
