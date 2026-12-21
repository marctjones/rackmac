#lang racket/base
;; The loader (#887): manifests are data, nothing of a unit runs outside its owner and limits, load and unload are exact.
(require rackunit racket/file racket/list racket/port racket/runtime-path "../main.rkt" "../private/data-reader.rkt" "support.rkt")

(define-runtime-path kernel-main "../main.rkt")
(define dir (make-temporary-file "kernel-loader-~a" 'directory))
(define (write-in folder name . lines)
  (make-directory* (build-path dir folder))
  (define file (build-path dir folder name))
  (with-output-to-file file #:exists 'truncate (lambda () (for ([l (in-list lines)]) (write-string l) (newline))))
  file)
(define require-kernel (format "(require (file ~s))" (path->string (simplify-path kernel-main))))

;; ---- the data reader ------------------------------------------------------------------------------

(test-case "a data file holds only plain data"
  (define (read-it s) (read-data (open-input-string s)))
  (check-equal? (read-it "(a \"b\" 1.5 #t #:k (c))") '(a "b" 1.5 #t #:k (c)))
  (for ([bad '("#s(evil 1)" "#&1" "#hash((a . 1))" "#(1 2)" "#0=(a . #0#)" "#reader racket/base 1" "#lang racket/base" "(a . b)" "1 2" "" "(a" "#~compiled" "#\\a" "#rx\"a\"")])
    (check-exn exn:fail? (lambda () (read-it bad)) bad))
  (check-exn #rx"too large" (lambda () (read-it (make-string 70000 #\a)))))

;; ---- manifests ------------------------------------------------------------------------------------

(define good "(name \"T\") (id \"t-1\") (version \"1\") (api 1)")
(define (manifest-of . fields) (read-manifest (write-in "m" "extension.rktd" (apply string-append "(extension " (append fields '(")"))))))
(define (refused-field . fields)
  (with-handlers ([exn:fail:rackmac:manifest? exn:fail:rackmac:manifest-field]) (apply manifest-of fields) #f))

(test-case "a manifest is parsed, and what is wrong names its field"
  (define m (manifest-of good "(capabilities (folder \"~/a\" read) (network \"example.com\" 443) (program \"/usr/bin/git\")) (layer trusted)"))
  (check-equal? (list (manifest-id m) (manifest-main m) (manifest-layer m) (length (manifest-requests m)) (manifest-source m)) '("t-1" "main.rkt" trusted 3 #f))
  (check-false (refused-field good))
  (check-equal? (refused-field "(name \"T\")") 'id)
  (check-equal? (refused-field good "(main \"../../x.rkt\")") 'main)
  (check-equal? (refused-field good "(main \"/etc/x.rkt\")") 'main)
  (check-equal? (refused-field good "(layer kernel)") 'layer)
  (check-equal? (refused-field good "(capabilities (folder \"~/a\" everything))") 'capabilities)
  (check-equal? (refused-field good "(colour \"red\")") 'colour)
  (check-equal? (refused-field good "(name \"again\")") 'name)
  (check-equal? (refused-field "#s(evil)") 'file))

;; ---- loading --------------------------------------------------------------------------------------

(define (greeting-unit words)
  (write-in "greet" "extension.rktd" (string-append "(extension " good ")"))
  (write-in "greet" "words.rkt" "#lang racket/base" "(provide words)" (format "(define words ~s)" words))
  (write-in "greet" "main.rkt" "#lang racket/base" require-kernel "(require \"words.rkt\")"
            "(define-command (greet) #:title words #:help \"Greets.\""
            "  (make-transaction (context-document ctx) (text-change (list (list 0 0 words))) #:base (document-record-version (context-record ctx))))"
            "(register! 'undo-action 'peek (lambda () (call-with-input-file \"/etc/hosts\" read-line)))")
  (build-path dir "greet"))

(for ([layer '(trusted confined)])
  (test-case (format "a ~a unit loads into this registry, runs, unloads exactly, and loads again as it is then" layer)
    (define before (current-registry))
    (define-values (o status) (load-unit! (greeting-unit "Hi ") #:layer layer))
    (check-equal? status 'loaded)
    (check-equal? (list (owner-id o) (owner-layer o)) (list 'ext:t-1 layer))
    (define ref (open! "you"))
    (check-equal? (run-command 'greet (context-on ref)) 'done)
    (check-equal? (text-now ref) "Hi you")
    (define peek (entry-value (registry-lookup 'undo-action 'peek)))
    (if (eq? layer 'confined) (check-exn #rx"was not given access" peek) (check-pred string? (peek)))
    (unregister! (entry-id (registry-lookup 'undo-action 'peek)))
    (unload-owner! o)
    (check-equal? (current-registry) before)
    (check-false (directory-exists? (build-path dir "greet" "compiled")))
    (define-values (again status2) (load-unit! (greeting-unit "Yo ") #:layer layer))
    (check-equal? status2 'loaded)
    (check-equal? (command-title (entry-value (registry-lookup 'command 'greet))) "Yo ")
    (unregister! (entry-id (registry-lookup 'undo-action 'peek)))
    (unload-owner! again)))

;; The unit's own reader notes who runs it, by trying to write a file: only trusted code may.
(define proof (build-path dir "proof.txt"))
(define (reader-unit)
  (write-in "read" "extension.rktd" "(extension (name \"R\") (id \"r\") (version \"1\") (api 1))")
  (write-in "read" "reader.rkt" "#lang racket/base" "(provide (rename-out [rd read] [rds read-syntax]))"
            (format "(define (note) (call-with-output-file ~s #:exists 'truncate (lambda (o) (write-string \"ran\" o))))" (path->string proof))
            "(define (rd in) (note) (read in))" "(define (rds src in) (note) (read-syntax src in))")
  (write-in "read" "main.rkt" "#reader \"reader.rkt\" (module main racket/base)")
  (build-path dir "read"))
(test-case "a unit's own reader runs inside its owner and limits, or not at all (#851)"
  (define-values (o status) (load-unit! (reader-unit) #:layer 'confined))
  (check-equal? (first status) 'failed)
  (check-false (file-exists? proof))
  (check-equal? (map report-level (reports-about 'ext:r)) '(load-failed))
  (define-values (t status2) (load-unit! (reader-unit) #:layer 'trusted))
  (check-equal? status2 'loaded)
  (check-true (file-exists? proof))
  (unload-owner! t))

(test-case "a unit that loops while loading is ended, whichever phase loops in, and leaves nothing"
  (define before (current-registry))
  (define short (limits (* 64 1024 1024) 100 400 1500))
  (for ([body '("(let loop () (loop))" "(require (for-syntax racket/base)) (begin-for-syntax (parameterize-break #f (let loop () (loop))))")])
    (write-in "." "loops.rkt" "#lang racket/base" body)
    (define-values (o status) (load-unit! (build-path dir "loops.rkt") #:limits short))
    (check-regexp-match #rx"stopped after 1500 ms" (second status))
    (check-equal? (current-registry) before)))

(test-case "compiled code a unit brings is not loaded"
  (define folder (greeting-unit "Source "))
  (make-directory* (build-path folder "compiled"))
  (for ([name '("main_rkt.zo" "words_rkt.zo")])
    (with-output-to-file (build-path folder "compiled" name) #:exists 'truncate (lambda () (write-string "not even compiled code"))))
  (define-values (o status) (load-unit! folder #:layer 'trusted))
  (check-equal? status 'loaded)
  (check-equal? (command-title (entry-value (registry-lookup 'command 'greet))) "Source ")
  (unregister! (entry-id (registry-lookup 'undo-action 'peek)))
  (unload-owner! o))

(test-case "a confined unit cannot read a file by requiring it, nor load another unit"
  (define secret (write-in "elsewhere" "secret.rkt" "#lang racket/base" "(provide s) (define s \"secret\")"))
  (write-in "nosy" "extension.rktd" "(extension (name \"N\") (id \"n\") (version \"1\") (api 1))")
  (write-in "nosy" "main.rkt" "#lang racket/base" (format "(require (file ~s))" (path->string secret)) "s")
  (define-values (o status) (load-unit! (build-path dir "nosy")))
  (check-regexp-match #rx"was not given access" (second status))
  (define greet (greeting-unit "x"))
  (define-values (p status2) (with-owner 'sneaky 'confined (lambda () (load-unit! greet #:layer 'trusted))))
  (check-regexp-match #rx"may not load" (second status2)))

;; #922: it used to depend on how, and whether, the kernel's package was linked.
(test-case "what a confined unit may load does not depend on the packages linked here, and a linked folder is not opened"
  (define library (write-in "linked/lib" "main.rkt" "#lang racket/base"))
  (define links (write-in "linked" "links.rktd" (format "((\"a-lib\" ~s) (\"b-lib\" (#\"lib\")))" (path->bytes (build-path dir "linked" "lib")))))
  (for ([linked (list '(#f) (list #f links))])
    (parameterize ([current-library-collection-links linked])
      (define-values (o status) (load-unit! (greeting-unit "Hi ") #:layer 'confined))
      (check-equal? status 'loaded)
      (unregister! (entry-id (registry-lookup 'undo-action 'peek)))
      (unload-owner! o)
      (write-in "asks" "extension.rktd" "(extension (name \"A\") (id \"a\") (version \"1\") (api 1))")
      (write-in "asks" "main.rkt" "#lang racket/base" (format "(require (file ~s))" (path->string library)))
      (define-values (_o status2) (load-unit! (build-path dir "asks")))
      (check-regexp-match #rx"was not given access" (second status2)))))

(test-case "a link in the unit's folder that leads out of it is refused"
  (define secret (write-in "out" "secret.rkt" "#lang racket/base" "(provide s) (define s 1)"))
  (write-in "links" "extension.rktd" "(extension (name \"L\") (id \"l\") (version \"1\") (api 1))")
  (write-in "links" "main.rkt" "#lang racket/base" "(require \"s.rkt\")")
  (make-file-or-directory-link secret (build-path dir "links" "s.rkt"))
  (define-values (_o status) (load-unit! (build-path dir "links")))
  (check-regexp-match #rx"was not given access" (second status)))

(test-case "a folder whose name only begins like the unit's is not the unit's"
  (define neighbour (write-in "unit-private" "secret.rkt" "#lang racket/base"))
  (write-in "unit" "extension.rktd" "(extension (name \"U\") (id \"u\") (version \"1\") (api 1))")
  (write-in "unit" "main.rkt" "#lang racket/base" (format "(require (file ~s))" (path->string neighbour)))
  (define-values (_o status) (load-unit! (build-path dir "unit")))
  (check-regexp-match #rx"was not given access" (second status)))

;; ---- one thread loads the kernel (#923) -----------------------------------------------------------

(define-runtime-path loader-door "../loader.rkt")
(test-case "the first load may be killed at any moment, or be two at once, and the kernel is whole for the next"
  (define unit (greeting-unit "Hi "))
  (for ([ms '(0 1 3 10 30)])
    ;; A kernel of its own, of which only the loader is loaded yet.
    (parameterize ([current-namespace (make-base-namespace)])
      (define load! (dynamic-require loader-door 'load-unit!))
      (define (load-as id) (let-values ([(_o status) (load! unit #:layer 'trusted #:id id)]) status))
      (define killed (thread (lambda () (load-as 'killed))))
      (sleep (/ ms 1000))
      (kill-thread killed)
      (define statuses (make-channel))
      (for ([id '(one two)]) (thread (lambda () (channel-put statuses (load-as id)))))
      (check-equal? (list (sync/timeout 20 statuses) (sync/timeout 20 statuses)) '(loaded loaded) (format "killed after ~a ms" ms)))))

(test-case "a trusted unit stopped while it loads leaves nothing"
  (define before (current-registry))
  (define file (write-in "." "forever.rkt" "#lang racket/base" require-kernel
                         "(register! 'undo-action 'half void)" "(let loop () (sleep 0.01) (loop))"))
  (define t (thread (lambda () (with-handlers ([exn:break? void]) (load-unit! file #:layer 'trusted)))))
  (check-not-false (eventually (lambda () (registry-lookup 'undo-action 'half))))
  (break-thread t)
  (thread-wait t)
  (check-equal? (current-registry) before))

(delete-directory/files dir)
