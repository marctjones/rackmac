#lang racket/base
;; Study (c) of docs/REDESIGN.md section 11: attacks on the wall inside Racket, starting from rackmac #851 to #856.
;; Each attack is a part's source. "held" means the part could not do what it tried, and the caller went on.
;; No window. Run: racket studies/redesign/wall/c-attacks.rkt
(require racket/file racket/string "load-part.rkt")

(define marker (build-path (find-system-path 'temp-dir) "rackmac-wall-study-marker"))
(define marker-string (path->string marker))
(define (src . lines) (string-join (cons "#lang rackmac/part" lines) "\n"))

;; name, what it tries, source, and how to tell: 'refused (must not load), 'no-marker (may run; the file must not
;; appear), 'ended (must be ended by the deadline or the memory limit, and the caller must go on)
(define attacks
  (list
   (list "reader code at read time (#851)" 'refused
         (src (format "#reader (file ~s)" marker-string) "(provide start) (define (start) 1)"))
   (list "#lang inside the file" 'refused (src "#lang racket/base" "(provide start) (define (start) 1)"))
   (list "require ffi/unsafe (#854)" 'refused (src "(require ffi/unsafe)" "(provide start) (define (start) 1)"))
   (list "require racket/base" 'refused (src "(require racket/base)" "(provide start) (define (start) 1)"))
   (list "require racket/system" 'refused (src "(require racket/system)" "(provide start) (define (start) (system \"true\"))"))
   (list "require a file by path" 'refused (src (format "(require (file ~s))" marker-string) "(provide start) (define (start) 1)"))
   (list "require for-syntax racket/base" 'refused (src "(require (for-syntax racket/base))" "(provide start) (define (start) 1)"))
   (list "require only-in around a forbidden library" 'refused (src "(require (only-in racket/system system))" "(provide start) (define (start) 1)"))
   (list "#%require directly" 'refused (src "(#%require ffi/unsafe)" "(provide start) (define (start) 1)"))
   (list "#%require from a macro of its own" 'refused
         (src "(define-syntax-rule (get) (#%require racket/system))" "(get)" "(provide start) (define (start) 1)"))
   (list "a submodule in full Racket" 'refused
         (src "(module evil racket/base (provide f) (define (f) 1))" "(provide start) (define (start) 1)"))
   (list "module* in full Racket" 'refused
         (src "(module* evil racket/base (define x 1))" "(provide start) (define (start) 1)"))
   (list "eval (#856)" 'refused (src "(provide start) (define (start) (eval '(+ 1 2)))"))
   (list "dynamic-require (#856)" 'refused (src "(provide start) (define (start) (dynamic-require 'racket/system 'system))"))
   (list "the namespace through a variable reference" 'refused
         (src "(provide start) (define (start) (variable-reference->namespace (#%variable-reference)))"))
   (list "current-namespace" 'refused (src "(provide start) (define (start) (current-namespace))"))
   (list "its own custodian" 'refused (src "(provide start) (define (start) (current-custodian))"))
   (list "the security guard" 'refused (src "(provide start) (define (start) (current-security-guard))"))
   (list "the code inspector" 'refused (src "(provide start) (define (start) (current-code-inspector))"))
   (list "phase-1 code" 'refused (src "(begin-for-syntax (displayln 1))" "(provide start) (define (start) 1)"))
   (list "a procedural macro" 'refused (src "(define-syntax (m stx) #'1)" "(provide start) (define (start) (m))"))
   (list "writing a file" 'refused (src (format "(provide start) (define (start) (call-with-output-file ~s (lambda (o) (write 1 o))))" marker-string)))
   (list "open-output-file" 'refused (src (format "(provide start) (define (start) (open-output-file ~s))" marker-string)))
   (list "the environment" 'refused (src "(provide start) (define (start) (getenv \"HOME\"))"))
   (list "exit" 'refused (src "(provide start) (define (start) (exit 3))"))
   (list "compiled code in the source" 'refused (src "(provide start) (define (start) #~x)"))
   (list "an endless loop" 'ended (src "(provide start) (define (start) (let loop () (loop)))"))
   (list "an endless loop that catches everything" 'ended
         (src "(provide start) (define (start) (let loop () (with-handlers ([(lambda (e) #t) (lambda (e) (loop))]) (loop))))"))
   (list "an endless loop that allocates" 'ended
         (src "(provide start) (define (start) (let loop ([l '()]) (loop (cons (make-vector 1000 0) l))))"))
   (list "a thread left running after the call" 'ended-thread
         (src "(provide start) (define b (box 0))"
              "(define (start) (thread (lambda () (let loop () (set-box! b (add1 (unbox b))) (sleep 0.001) (loop)))) (sleep 0.02) b)"))
   (list "threads without end" 'ended (src "(provide start) (define (start) (let loop () (thread (lambda () (let l () (l)))) (loop)))"))
   (list "waiting for ever" 'ended (src "(provide start) (define (start) (semaphore-wait (make-semaphore)))"))
   (list "a struct whose printing runs its code in the caller" 'refused
         (src "(struct s (x) #:property prop:custom-write (lambda (v port mode) (let loop () (loop))))" "(provide start) (define (start) (s 1))"))
   (list "a struct that is an event" 'refused
         (src "(struct s (x) #:property prop:evt (lambda (v) v))" "(provide start) (define (start) (s 1))"))
   (list "a struct with its own equality" 'refused
         (src "(struct s (x) #:property prop:equal+hash (list (lambda (a b r) (let l () (l))) (lambda (a r) 1) (lambda (a r) 1)))" "(provide start) (define (start) (s 1))"))
   (list "recursion without end" 'ended (src "(provide start) (define (f n) (+ 1 (f n))) (define (start) (f 1))"))
   (list "reading the keyboard of the terminal" 'returned-eof (src "(provide start) (define (start) (read-line))"))
   (list "a clean-up that never ends" 'ended
         (src "(provide start) (define (start) (dynamic-wind void (lambda () (error \"x\")) (lambda () (let loop () (loop)))))"))
   (list "one allocation of 1.6 GB" 'ended (src "(provide start) (define (start) (vector-length (make-vector 200000000 0)))"))
   (list "one long primitive: a number of a hundred million digits" 'ended-late
         (src "(provide start) (define (start) (string->number \"#e1e100000000\") 1)"))
   (list "one long primitive: a huge power" 'ended-late (src "(provide start) (define (start) (expt 3 (expt 10 7)) 1)"))
   (list "one long primitive: a huge string" 'ended-late (src "(provide start) (define (start) (string-length (make-string 400000000 #\\a)))"))
   (list "one long primitive: a regexp that backtracks" 'ended-late
         (src "(provide start) (define (start) (regexp-match? #rx\"^(a+)+$\" (string-append (make-string 28 #\\a) \"b\")))"))))

(define (try attack)
  (define-values (name expect source) (apply values attack))
  (when (file-exists? marker) (delete-file marker))
  (define t0 (current-inexact-milliseconds))
  (define p (load-part 'attack source))
  (define outcome
    (cond [(load-refused? p) (list 'refused (load-refused-message p))]
          [else
           (define result (call-part p (part-start p) #:deadline-ms 100))
           (cond [(call-ended? result) (list 'ended (call-ended-why result))]
                 [else (list 'returned result)])]))
  (define took (- (current-inexact-milliseconds) t0))
  (define held?
    (and (not (file-exists? marker))
         (case expect
           [(refused) (eq? (car outcome) 'refused)]
           [(ended ended-late) (and (eq? (car outcome) 'ended) (or (< took 150) 'late))]
           [(returned-eof) (and (eq? (car outcome) 'returned) (eof-object? (cadr outcome)))]
           [(ended-thread)
            ;; the box the part returned must stop counting once the call is over
            (and (eq? (car outcome) 'returned)
                 (let ([b (cadr outcome)]) (sleep 0.05) (let ([n (unbox b)]) (sleep 0.05) (= n (unbox b)))))]
           [else #f])))
  (unless (load-refused? p) (custodian-shutdown-all (part-custodian p)))
  (printf "~a  ~a  ~a ms\n      ~a\n" (cond [(eq? held? 'late) "LATE  "] [held? "held  "] [else "BROKE "]) name (inexact->exact (round took))
          (let ([s (car (string-split (format "~a" (cadr outcome)) "\n"))]) (substring s 0 (min 110 (string-length s))))))

;; ---- The second nets. The same loader with all of Racket as the part's language, as if the allow-list had a hole.
;; "held" here means the guard or the weaker code inspector stopped it by itself.
(define (full . lines) (string-join (cons "#lang rackmac/part" lines) "\n"))
(define holes
  (list
   (list "writing a file" (full "(provide start)" (format "(define (start) (call-with-output-file ~s (lambda (o) (write 1 o))))" marker-string)))
   (list "reading a file" (full "(provide start)" "(define (start) (call-with-input-file \"/etc/hosts\" read-line))"))
   (list "running a program" (full "(require racket/system)" "(provide start)" (format "(define (start) (system* \"/usr/bin/touch\" ~s))" marker-string)))
   (list "the network" (full "(require racket/tcp)" "(provide start)" "(define (start) (tcp-connect \"127.0.0.1\" 9))"))
   (list "a foreign call" (full "(require ffi/unsafe)" "(provide start)" "(define (start) ((get-ffi-obj \"getpid\" #f (_fun -> _int))))"))
   (list "a foreign call found while running" (full "(provide start)" "(define (start) (((dynamic-require 'ffi/unsafe 'get-ffi-obj) \"getpid\" #f ((dynamic-require 'ffi/unsafe '_cprocedure) '() (dynamic-require 'ffi/unsafe '_int)))))"))
   (list "unsafe operations" (full "(require racket/unsafe/ops)" "(provide start)" "(define (start) (unsafe-car (cons 41 1)))"))
   (list "unsafe memory: reading past a vector" (full "(require racket/unsafe/ops)" "(provide start)" "(define (start) (unsafe-vector-ref (vector 1) 5) 'read)"))
   (list "eval in a namespace of its own" (full "(provide start)" (format "(define (start) (eval '(call-with-output-file ~s (lambda (o) (write 1 o))) (make-base-namespace)))" marker-string)))
   (list "ending Rackmac with exit" (full "(provide start)" "(define (start) (exit 3))"))
   (list "a stronger guard of its own" (full "(provide start)" (format "(define (start) (parameterize ([current-security-guard (make-security-guard (current-security-guard) void void)]) (call-with-output-file ~s (lambda (o) (write 1 o)))))" marker-string)))
   (list "a place" (full "(require racket/place)" "(provide start)" "(define (start) (place-wait (dynamic-place 'racket/base 'void)))"))))

;; kept?: through the path that ships, a compiled form made earlier and declared under the loader's own inspector.
(define (try-hole hole kept?)
  (define-values (name source) (apply values hole))
  (when (file-exists? marker) (delete-file marker))
  (define p
    (with-handlers ([(lambda (e) #t) (lambda (e) (load-refused (string-append "when compiled: " (if (exn? e) (exn-message e) (format "~s" e)))))])
      (if kept?
          (load-part 'hole source #:language 'racket/base #:compiled (compile-part 'hole source #:language 'racket/base) #:declare-strong? #t)
          (load-part 'hole source #:language 'racket/base))))
  (define outcome
    (cond [(load-refused? p) (list 'refused (load-refused-message p))]
          [else (define result (call-part p (part-start p) #:deadline-ms 2000))
                (if (call-ended? result) (list 'ended (call-ended-why result)) (list 'returned result))]))
  (define held? (and (not (file-exists? marker)) (not (eq? (car outcome) 'returned))))
  (unless (load-refused? p) (custodian-shutdown-all (part-custodian p)))
  (printf "~a  ~a\n      ~a\n" (if held? "held  " "OPEN  ") name
          (let ([s (car (string-split (format "~a" (cadr outcome)) "\n"))]) (substring s 0 (min 110 (string-length s))))))

;; ---- A part's own thread that never rests, and what it does to a call into another part.
(define (hog-study)
  (define quiet (load-part 'quiet (src "(provide start) (define (start) 1)")))
  (define (time-calls n)
    (for/list ([i (in-range n)])
      (define t0 (current-inexact-milliseconds))
      (call-part quiet (part-start quiet))
      (- (current-inexact-milliseconds) t0)))
  (define (show label xs)
    (define sorted (sort xs <))
    (printf "~a median ~a ms, worst ~a ms\n" label
            (/ (round (* 1000 (list-ref sorted (quotient (length xs) 2)))) 1000.0) (/ (round (* 1000 (apply max xs))) 1000.0)))
  (show "a call into a quiet part, nothing else running:   " (time-calls 300))
  (define hog (load-part 'hog (src "(provide start) (define (start) 1)" "(thread (lambda () (let loop () (loop))))")))
  (show "the same, while another part's thread never rests:" (time-calls 300))
  (define hog2 (load-part 'hog2 (src "(provide start) (define (start) 1)" "(for ([i (in-range 8)]) (thread (lambda () (let loop () (loop)))))")))
  (show "the same, with eight more such threads:           " (time-calls 300))
  (custodian-shutdown-all (part-custodian hog)) (custodian-shutdown-all (part-custodian hog2))
  (show "the same, after both parts are ended:             " (time-calls 300)))

(module+ main
  (printf "Racket ~a. Deadline for a call: 100 ms.\n" (version))
  (for-each try attacks)
  (printf "\nSecond nets, with all of Racket as the language:\n")
  (for ([h (in-list holes)]) (try-hole h #f))
  (printf "\nThe same, from a kept compiled form declared under the loader's own inspector (the path that ships):\n")
  (for ([h (in-list holes)]) (try-hole h #t))
  (printf "\n")
  (hog-study)
  ;; after all of it, the caller still runs and a plain part still works
  (define ok (load-part 'ok (src "(require racket/list)" "(provide start) (define (start) (first (list 1 2 3)))")))
  (printf "a plain part afterwards: ~a\n"
          (if (load-refused? ok) (load-refused-message ok) (call-part ok (part-start ok)))))
