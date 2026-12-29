#lang racket/base
;; Changing a part while it runs (docs/REDESIGN.md §3.10): a new definition is used by all that had the function before, what was changed is listed and can be taken back.
(require rackunit racket/file racket/list "../main.rkt" "support.rkt")

(define dir (make-temporary-directory "kernel-live-~a"))
(define (write-in folder name . lines)
  (make-directory* (build-path dir folder))
  (with-output-to-file (build-path dir folder name) #:exists 'truncate (lambda () (for ([l (in-list lines)]) (displayln l)))))
(define (load! folder)
  (define path (build-path dir folder))
  (define-values (manifest hash) (read-part-manifest path))
  (load-part! path #:from 'person #:approval (make-approval hash (part-manifest-id manifest) (part-manifest-needs manifest))))
(define (run! p text #:module [module #f] #:source [source #f] #:line [line 1])
  (define out (open-output-string))
  (define wrong (try-in-part (part-owner p) text out #:module module #:source source #:line line))
  (or wrong (get-output-string out)))
(define (names p) (map live-change-name (live-changes (part-owner p))))

(write-in "greeter" "part.rktd" "(part 1 (id greeter))")
(write-in "greeter" "words.rkt" "#lang rackmac/part" "(provide greeting polite)" "(define (greeting name)" "  (string-append \"Hello, \" name))"
          "(define (polite name #:end [end \".\"]) (string-append \"Dear \" name end))")
(write-in "greeter" "main.rkt" "#lang rackmac/part" "(require \"words.rkt\")" "(provide start)" "(define end \"!\")" "(define ((adder n) m) (+ n m))"
          "(define count (lambda ([n 1]) (list n)))" "(define (down n) (if (zero? n) 'landed (down (sub1 n))))"
          "(define (start _grants)" "  (hasheq 'greet (lambda (name) (string-append (greeting name) end)) 'greeting greeting 'polite polite 'add adder 'count count 'down down))")

(test-case "a function that was given away is the new one after its definition was run"
  (define p (load! "greeter"))
  (define (call name . arguments) (apply (hash-ref (part-started p) name) arguments))
  (check-equal? (list (call 'greet "Ann") (call 'greeting "Ann") (call 'polite "Ann") ((call 'add 1) 2) (call 'count) (call 'down 3)) '("Hello, Ann!" "Hello, Ann" "Dear Ann." 3 (1) landed))
  (check-equal? (run! p "(define (greeting name) (string-append \"Hi, \" name))" #:module "words.rkt") "")
  (check-equal? (list (call 'greet "Ann") (call 'greeting "Ann")) '("Hi, Ann!" "Hi, Ann"))
  (check-equal? (run! p "(define (polite name #:end [end \"?\"]) (string-append name end))" #:module "words.rkt") "")
  (check-equal? (call 'polite "Ann") "Ann?")
  (check-equal? (run! p "(define end \"...\") (define ((adder n) m) (* n m)) (define count (lambda ([n 2]) (list n n))) (define (down n) (if (zero? n) 'here (down (sub1 n))))") "")
  (check-equal? (list (call 'greet "Ann") ((call 'add 3) 2) (call 'count) (call 'down 3)) '("Hi, Ann..." 6 (2 2) here))
  (check-equal? (names p) '(down count adder end polite greeting))
  (check-equal? (live-change-before (last (live-changes (part-owner p)))) "(define (greeting name)\n  (string-append \"Hello, \" name))")
  (for ([c (in-list (live-changes (part-owner p)))]) (check-false (take-back-change! (part-owner p) c)))
  (check-equal? (list (call 'greet "Ann") (call 'greeting "Ann") (call 'polite "Ann") ((call 'add 1) 2) (call 'count) (call 'down 3)) '("Hello, Ann!" "Hello, Ann" "Dear Ann." 3 (1) landed))
  (check-equal? (names p) '())
  (end-part! p))

(test-case "a function with other arguments is used by the part, and running the old definition again leaves nothing changed"
  (define p (load! "greeter"))
  (check-equal? (run! p "(define (greeting name [other \"\"]) (string-append name other))" #:module "words.rkt") "")
  (check-equal? ((hash-ref (part-started p) 'greet) "Ann") "Ann!")
  (check-equal? (run! p "(greeting \"a\" \"b\")") "\"ab\"\n")
  (check-equal? (names p) '(greeting))
  (check-equal? (run! p "(define (greeting name)\n  (string-append \"Hello, \" name))" #:module "words.rkt") "")
  (check-equal? (list ((hash-ref (part-started p) 'greet) "Ann") (names p)) '("Hello, Ann!" ()))
  (end-part! p))

(test-case "a mistake names the line of the file, and changes nothing"
  (define p (load! "greeter"))
  (check-equal? (cdr (run! p "(define (greeting name)\n  (nothing name))" #:module "words.rkt" #:source "words.rkt" #:line 3)) '("words.rkt" . 4))
  (check-equal? (names p) '())
  (check-equal? (run! p "(define (greeting name)\n  (car name))" #:module "words.rkt" #:source "words.rkt" #:line 3) "")
  (check-exn exn:fail? (lambda () ((hash-ref (part-started p) 'greet) "Ann")))
  (check-equal? (error-line (report-detail (first (reports-about 'greeter)))) '("words.rkt" . 4))
  (end-part! p)
  (check-equal? (filter (lambda (e) (eq? (entry-kind e) 'live-change)) (registry-entries 'live-change)) '()))

(test-case "a definition with what a contract lifts out of it names its lines too"
  (write-in "writer" "part.rktd" "(part 1 (id writer))")
  (write-in "writer" "main.rkt" "#lang rackmac/part" "(require rackmac/text)" "(define (size s) (rope-length (string->rope s)))" "(define (start _) (lambda (s) (size s)))")
  (define p (load! "writer"))
  (check-equal? ((part-started p) "abc") 3)
  (check-equal? (run! p "(define (size s)\n  (define m (make-document (string->rope s)))\n  (if (document? m) (rope-length (document-text m)) (car s)))" #:source "main.rkt" #:line 3) "")
  (check-equal? ((part-started p) "abcd") 4)
  (check-equal? (cdr (run! p "(make-document\n (car 5))" #:source "main.rkt" #:line 7)) '("main.rkt" . 8))
  (end-part! p))

(test-case "what an expression registered goes when it is taken back"
  (define p (load! "greeter"))
  (check-equal? (run! p "(register! 'command 'hello (make-command 'hello (lambda (ctx) (void)) #:title \"Hello\" #:help \"Says it.\"))") "")
  (check-true (entry? (registry-lookup 'command 'hello)))
  (define c (first (live-changes (part-owner p))))
  (check-false (live-change-name c))
  (check-false (take-back-change! (part-owner p) c))
  (check-false (registry-lookup 'command 'hello))
  (check-equal? (names p) '())
  (end-part! p))

(delete-directory/files dir)
