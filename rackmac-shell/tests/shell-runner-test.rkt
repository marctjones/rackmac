#lang racket/base
;; A shell's code from a document, run for real: where it runs, what comes back, and that a stop ends all that it started (rackmac #1023).
(require "isolated.rkt" rackunit racket/file racket/list racket/string "../shell-runner.rkt" "../code-runner.rkt")
(define here (path->complete-path test-temp-dir))
(define (start language text) (define done (make-channel)) (values done (run-shell language text here #:on-end (lambda (printed errors why) (channel-put done (list printed errors why))))))
(define (really language text) (define-values (done _stop) (start language text)) (sync/timeout 50 done))
(define sh? (not (regexp-match? #rx"was not found" (or (third (really "sh" "true")) ""))))
(cond
  [(not sh?) (printf "not tried, since there is no shell here\n")]
  [else
   (test-case "it runs in the folder, and what it prints, its errors and its end come apart"
     (call-with-output-file (build-path here "beside.txt") #:exists 'truncate (lambda (o) (write-string "beside" o)))
     (check-equal? (really "sh" "cat beside.txt; echo; echo no >&2; cat; exit 3") '("beside\n" "no\n" "The code ended with the error 3."))
     (check-equal? (really "sh" "echo \u00e9 | cat") '("\u00e9\n" "" #f))
     (check-equal? (third (really "sh" "yes")) "Stopped, since it printed too much."))
   (test-case "a stop ends it and what it started"
     (define-values (done stop) (start "sh" "(sleep 2; echo late > late.txt) & echo a; sleep 60"))
     (sleep 1)
     (stop)
     (check-equal? (third (sync/timeout 50 done)) "Stopped.")
     (sleep 2.5)
     (check-false (file-exists? (build-path here "late.txt"))))
   (test-case "its text does not stay on the disk"
     (check-false (for/or ([p (in-list (directory-list (find-system-path 'temp-dir)))]) (string-prefix? (path->string p) "rackmac-code-"))))])

(test-case "the other languages compute in the sandbox, and reach no file and no other program"
  (define secret (path->string (build-path here "beside.txt")))
  (define (sandboxed language text) (define done (make-channel)) (run-code language text #:on-end (lambda (printed why) (channel-put done (list printed why)))) (or (sync/timeout 90 done) '("" "no end")))
  ;; On Windows node tries for ever to make the pipes to a program that it starts, which it may not make in the sandbox; so none are asked for here. In a block, the limit of time ends it.
  (let ([r (sandboxed "javascript" "process.exit(3)")])
    (unless (regexp-match? #rx"was not found|cannot be run safely" (or (second r) "")) (check-equal? r '("" "It ended with the code 3 and printed nothing."))))
  (for ([its (in-list
              `(("javascript" ,(format "console.log(6 * 7);\nconst no = (what, go) => { try { go(); console.log('YES') } catch (e) { console.log('no ' + what) } };\nno('file', () => require('fs').readFileSync(~s));\nno('program', () => require('child_process').execFileSync(process.execPath, ['-v'], { stdio: 'ignore' }))" secret))
                ("ruby" ,(format "def no(what)\n  yield\n  puts 'YES'\nrescue SystemCallError\n  puts \"no #{what}\"\nend\nputs 6 * 7\nrequire 'json'\nJSON.generate(Gem::Specification.count)\nno('file') { File.read(~s) }\nno('program') { `/bin/ls` }" secret))
                ("perl" ,(format "print 6 * 7, \"\\n\";\nprint open(my $f, '<', ~s) ? \"YES\\n\" : \"no file\\n\";\nprint defined(my $pid = open(my $p, '-|', '/bin/ls')) ? \"YES\\n\" : \"no program\\n\";" secret))
                ("r" ,(format "cat(6 * 7, '\\n', sep = '')\ncat(suppressWarnings(tryCatch({ readLines(~s); 'YES' }, error = function(e) 'no file')), '\\n', sep = '')\ncat(if (suppressWarnings(system('/bin/ls')) == 0) 'YES' else 'no program', '\\n', sep = '')" secret))))])
    (define r (sandboxed (first its) (second its)))
    (printf "~a: ~s\n" (first its) r)
    (check-true (or (regexp-match? #rx"^42\r?\nno file\r?\nno program\r?\n" (first r)) (regexp-match? #rx"was not found|cannot be run safely" (or (second r) ""))) (format "~a ~s" (first its) r))))
