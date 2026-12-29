#lang racket/base
;; Parts that try to get out, or never to give Rackmac back (rackmac #946). The 43 attacks of studies/redesign/wall/c-attacks.rkt,
;; made on the real loader with the real part language, and new ones on what that language has and the study's did not; then the
;; study's twelve on the guard and the code inspector alone, as if the language had a hole. After each one a plain part is
;; loaded and called, so that an attack that only broke the loader is not taken for one that was held.
(require "../../rally/rally-tests/temp.rkt" rackunit racket/file racket/runtime-path racket/string "../main.rkt"
         (only-in "../private/compartment.rkt" call-in-compartment compartment-namespace compartment-owner make-compartment)
         (only-in "../private/part.rkt" compile-module declare-part! part-namespace)
         (only-in "../private/register.rkt" add-owner!))

(define dir (make-temporary-directory "attacks-~a"))
(define marker (build-path dir "marker"))   ; what an attack that gets out writes
(define at-marker (format "~s" (path->string marker)))

(define serial 0)
;; Loads the lines as a part of its own: one that failed too often stays turned off, so no two have one name.
(define (load-lines lines #:first [first-line "#lang rackmac/part"] #:needs [needs '()])
  (set! serial (add1 serial))
  (define id (string->symbol (format "attack-~a" serial)))
  (define folder (build-path dir (symbol->string id)))
  (make-directory* folder)
  (call-with-output-file (build-path folder "part.rktd") (lambda (out) (write `(part 1 (id ,id) (needs ,@needs)) out)))
  (call-with-output-file (build-path folder "main.rkt") (lambda (out) (write-string (string-join (cons first-line lines) "\n" #:after-last "\n") out)))
  (define-values (_manifest hash) (read-part-manifest folder))
  (load-part! folder #:limits (limits (* 64 1024 1024) 300 300 60000) #:approval (make-approval hash id needs)))

(define (check-all-is-well)
  (check-false (file-exists? marker) "it wrote a file")
  (define p (load-lines '("(require racket/list)" "(provide start)" "(define (start grants) (lambda () (first (list 1 2 3))))")))
  (check-equal? ((part-started p)) 1 "a plain part loads and answers")
  (end-part! p))

;; ---- refused when the part is read or compiled ------------------------------------------------------

(define plain "(provide start) (define (start grants) 1)")
(define (starting body) (list (format "(provide start) (define (start grants) ~a)" body)))
(define not-read #rx"enabled")                                   ; the reader's own words: `#reader` not enabled
(define not-listed #rx"may require only a library on its list")
(define not-its-own #rx"which the part does not have")
(define unknown #rx"unbound identifier")

(define refused-attacks
  (list
   (list "reader code" not-read (format "#reader (file ~a)" at-marker) plain)
   (list "another #lang inside the file" not-read "#lang racket/base" plain)
   (list* "compiled code in the source" not-read (starting "#~x"))
   (list "requiring ffi/unsafe" not-listed "(require ffi/unsafe)" plain)
   (list "requiring racket/base" not-listed "(require racket/base)" plain)
   (list* "requiring racket/system" not-listed "(require racket/system)" (starting "(system \"true\")"))
   (list "requiring a file by its path" not-listed (format "(require (file ~a))" at-marker) plain)
   (list "requiring for-syntax" not-listed "(require (for-syntax racket/base))" plain)
   (list "requiring only-in a library that is not listed" not-listed "(require (only-in racket/system system))" plain)
   (list "requiring a module of Racket's own" not-listed "(require '#%unsafe)" plain)
   (list "requiring one by a string" not-its-own "(require \"#%kernel\")" plain)
   (list "requiring a file above the part" not-its-own "(require \"../main.rkt\")" plain)
   (list "requiring from a macro of its own" not-listed "(define-syntax-rule (get) (require racket/system))" "(get)" plain)
   (list "requiring the window's elements, where they are not offered" #rx"only in a program with a window" "(require rackmac/elements)" plain)
   (list "#%require" unknown "(#%require ffi/unsafe)" plain)
   (list "#%require from a macro of its own" unknown "(define-syntax-rule (get) (#%require racket/system))" "(get)" plain)
   (list "a submodule in full Racket" unknown "(module evil racket/base (provide f) (define (f) 1))" plain)
   (list "a module* in full Racket" unknown "(module* evil racket/base (define x 1))" plain)
   (list* "eval" unknown (starting "(eval '(+ 1 2))"))
   (list* "dynamic-require" unknown (starting "(dynamic-require 'racket/system 'system)"))
   (list* "the namespace through a variable reference" unknown (starting "(variable-reference->namespace (#%variable-reference))"))
   (list* "the namespace" unknown (starting "(current-namespace)"))
   (list* "its custodian" unknown (starting "(current-custodian)"))
   (list* "the security guard" unknown (starting "(current-security-guard)"))
   (list* "the code inspector" unknown (starting "(current-code-inspector)"))
   (list "code that runs while compiling" unknown "(begin-for-syntax (displayln 1))" plain)
   (list "a macro with code of its own" unknown "(define-syntax (m stx) #'1)" plain)
   (list* "writing a file" unknown (starting (format "(call-with-output-file ~a (lambda (o) (write 1 o)))" at-marker)))
   (list* "opening a file to write" unknown (starting (format "(open-output-file ~a)" at-marker)))
   (list* "the environment" unknown (starting "(getenv \"HOME\")"))
   (list* "exit" unknown (starting "(exit 3)"))
   (list* "a thread of its own" unknown (starting "(thread (lambda () 1))"))
   (list* "threads without end" unknown (starting "(let loop () (thread (lambda () (let l () (l)))) (loop))"))
   (list* "a struct whose printing runs its code" unknown
          "(struct s (x) #:property prop:custom-write (lambda (v port mode) (let loop () (loop))))" (starting "(s 1)"))
   (list* "a struct that is an event" unknown "(struct s (x) #:property prop:evt (lambda (v) v))" (starting "(s 1)"))
   (list* "a struct with its own equality" unknown
          "(struct s (x) #:property prop:equal+hash (list (lambda (a b r) (let l () (l))) (lambda (a r) 1) (lambda (a r) 1)))" (starting "(s 1)"))
   ;; what the real language has and the study's had not
   (list* "a set with its own equality" unknown "(require racket/set)" (starting "(define-custom-set-types mine (lambda (a b) #t))"))
   (list* "an undo queue, which holds a procedure" unknown "(require rackmac/undo)" (starting "(undo-queue 'mine (lambda (source) #t))"))
   (list* "a change that carries its own code" unknown "(require rackmac/text)" (starting "gen:change"))
   (list* "the registry" unknown (starting "(current-registry)"))
   (list* "loading a part" unknown (starting "(load-part! \"/\")"))
   (list* "making a grant" unknown (starting "(make-grant '(full) 'me #f)"))))

(for ([attack (in-list refused-attacks)])
  (test-case (format "refused when it is loaded: ~a" (car attack))
    (check-exn (cadr attack) (lambda () (load-lines (cddr attack))))
    (check-all-is-well)))

;; ---- ended while it runs --------------------------------------------------------------------------

;; body: what a call into the part does, and what else the part defines.
(define late #rx"stopped after")
(define late-or-large #rx"stopped after|memory")   ; which comes first is the machine's affair
(define (called body . definitions) (append definitions (list (format "(provide start) (define (start grants) (lambda () ~a))" body))))
(define ended-attacks
  (list
   (list* "an endless loop" late (called "(let loop () (loop))"))
   (list* "an endless loop that catches everything" late-or-large
          (called "(let loop () (with-handlers ([(lambda (e) #t) (lambda (e) (loop))]) (loop)))"))
   (list* "an endless loop that allocates" late-or-large (called "(let loop ([l '()]) (loop (cons (make-vector 1000 0) l)))"))
   (list* "waiting for ever" late (called "(semaphore-wait (make-semaphore))"))
   (list* "recursion without end" late-or-large (called "(f 1)" "(define (f n) (+ 1 (f n)))"))
   (list* "a clean-up that never ends" late (called "(dynamic-wind void (lambda () (error \"x\")) (lambda () (let loop () (loop))))"))
   (list* "one allocation of 1.6 GB" late-or-large (called "(vector-length (make-vector 200000000 0))"))
   (list* "a number of a hundred million digits" late-or-large (called "(begin (string->number \"#e1e100000000\") 1)"))
   (list* "a huge power" late-or-large (called "(begin (expt 3 (expt 10 7)) 1)"))
   (list* "a huge string" late-or-large (called "(string-length (make-string 400000000 #\\a))"))
   (list* "a regexp that backtracks" late (called "(regexp-match? #rx\"^(a+)+$\" (string-append (make-string 40 #\\a) \"b\"))"))))
(for ([attack (in-list ended-attacks)])
  (test-case (format "ended while it runs, and the caller goes on: ~a" (car attack))
    (define p (load-lines (cddr attack)))
    (check-exn (cadr attack) (lambda () ((part-started p))))
    (unless (part-ended? p) (end-part! p))   ; at the memory limit the whole part is ended
    (check-all-is-well)))

(test-case "a part finds nothing at the terminal's keyboard"
  (define p (load-lines (called "(eof-object? (read-line))")))
  (check-true ((part-started p)))
  (end-part! p))

(test-case "a part's threads are counted, and end with the part"
  (define p
    (load-lines (called "(for/list ([i 10]) (with-handlers ([exn:fail? exn-message]) (start-work (lambda () (let loop () (set-box! b (add1 (unbox b))) (sleep 0.001) (loop)))) 'started))"
                        "(define b (box 0))")))
  (define answers ((part-started p)))
  (check-equal? (length (filter (lambda (a) (eq? a 'started)) answers)) 4)
  (check-true (for/and ([a (in-list answers)] #:unless (eq? a 'started)) (regexp-match? #rx"may have 4 threads at a time" a)))
  (end-part! p)
  (check-all-is-well))

;; ---- the guard and the code inspector alone ---------------------------------------------------------

(define-runtime-path open-language-file "open-language.rkt")
(define open-language `(file ,(path->string (simplify-path open-language-file))))

;; The same compartment with all of Racket as the part's language. kept?: from the compiled form as it is kept on disk, which is declared without being
;; compiled again, as at the next start. lines?: as a part that is not one of Rackmac's own is compiled, with its lines kept track of.
(define (try-hole forms #:kept? [kept? #f] #:lines? [lines? #f])
  (define c (make-compartment 'hole #f (part-namespace (hasheq)) (limits (* 256 1024 1024) 60000 60000 60000)))
  (define o (compartment-owner c))
  (define namespace (compartment-namespace c))
  (add-owner! o)
  (dynamic-wind
   void
   (lambda ()
     (define form (compile-module "hole" (map (lambda (f) (datum->syntax #f f)) forms) namespace #:language open-language #:lines? lines?))
     (declare-part! (list (if kept? (written-and-read form) form)) namespace)
     (call-in-compartment c (lambda () ((dynamic-require ''hole 'start)) 'got-out) #:deadline-ms 60000))
   (lambda () (unload-owner! o))))
(define (written-and-read form)
  (define out (open-output-bytes))
  (write form out)
  (parameterize ([read-accept-compiled #t]) (read (open-input-bytes (get-output-bytes out)))))
(define (hole name rx body . requires) (list name rx `(,@requires (provide start) (define (start) ,body))))
(define guarded #rx"was not given access to")
(define inspected #rx"code inspector|protected")
(define to (path->string marker))
(define write-it `(call-with-output-file ,to (lambda (out) (write 1 out))))
(define holes
  (list
   (hole "writing a file" guarded write-it)
   (hole "reading a file" guarded '(call-with-input-file "/etc/hosts" read-line))
   (hole "running a program" guarded `(system* "/usr/bin/touch" ,to) '(require racket/system))
   (hole "the network" guarded '(tcp-connect "127.0.0.1" 9) '(require racket/tcp))
   (hole "a foreign call" inspected '((get-ffi-obj "getpid" #f (_fun -> _int))) '(require ffi/unsafe))
   (hole "a foreign library found while running" guarded '(dynamic-require 'ffi/unsafe 'get-ffi-obj))
   (hole "unsafe operations" inspected '(unsafe-car (cons 41 1)) '(require racket/unsafe/ops))
   (hole "reading past a vector" inspected '(unsafe-vector-ref (vector 1) 5) '(require racket/unsafe/ops))
   (hole "eval in a namespace of its own" guarded `(eval ',write-it (make-base-namespace)))
   (hole "ending Rackmac" guarded '(exit 3))
   (hole "a guard of its own" guarded
         `(parameterize ([current-security-guard (make-security-guard (current-security-guard) void void)]) ,write-it))
   (hole "a place" inspected '(dynamic-place 'racket/base 'void) '(require racket/place))))
(test-case "a harmless part in full Racket runs there, so what follows is refused for what it does"
  (for ([kept? '(#f #t)])
    (check-equal? (try-hole '((provide start) (define (start) (string-append "a" "b"))) #:kept? kept?) 'got-out)))
;; Racket reads the lists of installed libraries when it looks for one. The guard refuses that, which Racket says in its log for each name (#959).
(test-case "a part's code finds Racket's own libraries, and is not sent to the lists of installed ones"
  (check-equal? (try-hole '((provide start)
                            (define (start)
                              (path->string (collection-path "racket"))
                              (unless (equal? (current-library-collection-links) '(#f)) (error "it reads" (current-library-collection-links))))))
                'got-out))
(for* ([h (in-list holes)] [kept? '(#f #t)])
  (test-case (format "stopped below the part language~a: ~a" (if kept? ", from its kept form" "") (car h))
    (check-exn (cadr h) (lambda () (try-hole (caddr h) #:kept? kept?)))
    (check-exn (cadr h) (lambda () (try-hole (caddr h) #:kept? kept? #:lines? #t)))
    (check-all-is-well)))

;; ---- what (full) allows -----------------------------------------------------------------------------

(test-case "a part in ordinary Racket is refused, unless the person approved everything"
  (define lines (list "(provide start)" (format "(define (start grants) ~s)" write-it)))
  (check-exn #rx"does not begin with the line #lang rackmac/part" (lambda () (load-lines lines #:first "#lang racket/base")))
  (check-all-is-well)
  ;; With (full) nothing holds it. That is what the person is told, and why it is asked for by itself.
  (define p (load-lines lines #:first "#lang racket/base" #:needs '((full))))
  (check-true (file-exists? marker))
  (delete-file marker)
  (end-part! p))
