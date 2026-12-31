#lang racket/base
;; What the kernel is made of (#878, docs/KERNEL.md §1 and §2): it requires no GUI and nothing of Rackmac or Rally but the
;; text package; its modules are in one order; and its state is in five boxes, the kept cells, the functions of parts that can be changed and the clock of each call, with no other mutation.
(require rackunit racket/list racket/match racket/path racket/runtime-path racket/set racket/string syntax/modcode)

(define-runtime-path package-dir "..")
(define-runtime-path text-dir "../../rally/rally-text")
(define-runtime-path text-door "../../rally/rally/text.rkt")   ; rally/text, the text package's public module

;; Lowest first: a private module requires only the text package, libraries and modules above its own line.
(define order
  '("awake" "text" "line-marks" "errors" "cell" "log" "presentable" "ambient" "documents" "value" "presented" "document-files" "scope" "registry"
    "data-reader" "settings" "service" "key-chord" "grant" "apart" "resolve" "strikes" "library-roots" "space" "context" "run-log" "narrow" "trace"
    "invoker" "compartment" "live" "line-begin" "register" "workspace" "home" "places" "whole-file" "kernel-file" "kernel-file-now" "permission" "part-kind" "provide" "person-settings" "kinds" "presentation-type" "document-services" "presentation" "hook" "command" "step" "loop"
    "place-worker" "pool" "task" "part-doors" "running" "doors" "libraries" "part-forms" "part" "unasked" "owning" "question" "trying" "loader" "start"))
(define libraries
  (list->set
   '("racket/base" "racket/async-channel" "racket/contract/base" "racket/contract/combinator" "racket/file" "racket/future" "racket/generic" "racket/lazy-require" "racket/list"
     "racket/match" "racket/path" "racket/place" "racket/port" "racket/promise" "racket/runtime-config" "racket/runtime-path" "racket/sequence" "racket/string" "racket/syntax" "racket/tcp" "racket/treelist"
     "openssl"   ; loaded by doors.rkt when a part first makes a connection with TLS
     "setup/dirs" "syntax/kerncase" "syntax/parse")))

(define (modules-in dir) (for/list ([f (in-list (directory-list dir #:build? #t))] #:when (regexp-match? #rx"[.]rkt$" (path->string f)) #:unless (regexp-match? #rx"info[.]rkt$" (path->string f))) (simple-form-path f)))
(define doors (modules-in package-dir))
(define privates (modules-in (build-path package-dir "private")))
(define (name-of p) (path->string (path-replace-extension (file-name-from-path p) #"")))
(define (inside? p dir) (string-prefix? (path->string p) (path->string (path->directory-path (simple-form-path dir)))))

;; What a module requires, at any phase, from its compiled code: complete paths, or libraries' names.
(define (requires-of p)
  (define code (parameterize ([current-namespace (make-base-namespace)]) (get-module-code p)))
  (define here (path-only p))
  (remove-duplicates
   (for*/list ([m (in-list (let submodules ([c code]) (cons c (append-map submodules (append (module-compiled-submodules c #t) (module-compiled-submodules c #f))))))]
               [group (in-list (module-compiled-imports m))]
               [mpi (in-list (cdr group))])
     (define-values (name _base) (module-path-index-split mpi))
     (match name
       [(? string?) (simple-form-path (build-path here name))]
       [(? path?) (simple-form-path name)]
       [(? symbol?) (symbol->string name)]
       [(list 'lib one) (regexp-replace #rx"[.]rkt$" one "")]
       [(list 'submod inner _ ...) (if (string? inner) (if (member inner '("." "..")) "racket/base" (simple-form-path (build-path here inner))) (format "~s" inner))]
       [_ (format "~s" name)]))))
(define (text-package? r) (or (inside? r text-dir) (equal? r (simple-form-path text-door))))
(define (library-ok? r) (or (set-member? libraries r) (regexp-match? #rx"^(\\(quote )?#%" r)))

(test-case "every private module has its place in the order"
  (check-equal? (list->set (map name-of privates)) (list->set order)))

(test-case "a private module requires only the text package, the libraries named, and modules before it"
  (for* ([p (in-list privates)] [r (in-list (requires-of p))])
    (define who (format "private/~a.rkt requires ~a" (name-of p) r))
    (cond
      [(string? r) (check-true (library-ok? r) who)]
      [(text-package? r) (void)]
      ;; A part's text library requires only the text package, and the kinds of document that parts define are made of its values.
      [(and (inside? r (build-path package-dir "part")) (equal? (name-of r) "text")) (check-not-false (member (name-of p) '("part" "part-kind" "document-files")) who)]
      ;; The language of a part is compiled into parts; only what reads them knows it. It requires compartment.rkt and part-doors.rkt.
      [(inside? r (build-path package-dir "part")) (check-equal? (name-of p) "part" who)]
      [else
       (check-true (inside? r (build-path package-dir "private")) who)
       (check-true (< (or (index-of order (name-of r)) +inf.0) (or (index-of order (name-of p)) -1)) who)])))

(test-case "a public module requires only private ones, and main.rkt only public ones"
  (for* ([p (in-list doors)] [r (in-list (requires-of p))])
    (define who (format "~a.rkt requires ~a" (name-of p) r))
    (cond
      [(string? r) (check-true (library-ok? r) who)]
      [(equal? (name-of p) "main") (check-not-false (member r doors) who)]
      [else (check-true (or (inside? r (build-path package-dir "private")) (text-package? r)) who)])))

;; ---- state and idiom ------------------------------------------------------------------------------

;; (file name count): the six boxes (what tells the toolkit's own values, the run log's, the registry's, the invoker's log, the calls that the watcher looks at, what the program puts round calls from parts), the one in each kept cell, those of
;; how a part is run in a program of its own and where doors go in such a program (apart.rkt), of
;; what the person answered about restricted permissions and is being asked (permission.rkt), how the program asks them, and what belongs to a part of the person's own (grant.rkt), and those of
;; following a command (which to follow, what is followed, and what was seen of it), each with its one update. The clock of a call is written by the thread of that call alone.
(define mutation-allowed
  '(("apart" box 2) ("apart" unbox 4) ("apart" set-box! 2)
    ("ambient" box 1) ("ambient" unbox 2) ("ambient" set-box! 2)
    ("cell" box 1) ("cell" unbox 5) ("cell" box-cas! 1)
    ("compartment" box 2) ("compartment" unbox 4) ("compartment" box-cas! 2) ("compartment" set-box! 1)
    ("invoker" box 1) ("invoker" unbox 1) ("invoker" set-box! 1)
    ("live" box 2) ("live" unbox 6) ("live" box-cas! 2) ("live" #:mutable 3)
    ("grant" box 1) ("grant" unbox 1) ("grant" set-box! 1)
    ("permission" box 8) ("permission" unbox 17) ("permission" box-cas! 1) ("permission" set-box! 2)
    ("registry" box 1) ("registry" unbox 3) ("registry" box-cas! 1)
    ("run-log" box 1) ("run-log" unbox 4) ("run-log" box-cas! 1)
    ("strikes" box 1) ("strikes" unbox 3) ("strikes" box-cas! 1)
    ("trace" box 3) ("trace" unbox 5) ("trace" box-cas! 1)))
(define mutators
  '(set! box box-cas! set-box! unbox make-hash make-hasheq make-hasheqv make-weak-hash make-weak-hasheq hash-set! hash-ref! hash-remove! hash-update!
    make-vector vector-set! #:mutable))   ; racket/class is not among the libraries

(define (words-of file)
  (define forms (parameterize ([read-accept-reader #t] [read-accept-lang #t]) (call-with-input-file file read)))
  (let walk ([f forms])
    (cond [(pair? f) (append (walk (car f)) (walk (cdr f)))] [(vector? f) (append-map walk (vector->list f))] [(or (symbol? f) (keyword? f)) (list f)] [else '()])))

(test-case "state is in five boxes, the kept cells, the functions that can be changed, the clocks and what follows a command, and nothing else is mutated"
  (define found
    (for*/list ([p (in-list (append privates doors))]
                [words (in-value (words-of p))]
                [m (in-list mutators)]
                [n (in-value (count (lambda (w) (eq? w m)) words))]
                #:when (positive? n))
      (list (name-of p) m n)))
  (check-equal? (list->set found) (list->set mutation-allowed)))
