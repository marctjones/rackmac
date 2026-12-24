#lang racket/base
;; What it costs that documents can be replaced (docs/REDESIGN.md §3.6, §3.7, §3.12), on the text of 200 pages with undo in use:
;; loading Rackmac's own documents part and giving it the documents, when nobody provides them; keeping the calls of a trial;
;; and going back after one, with every call played again and heard by the history. No window. Run:
;;   racket rackmac-parts/bench/replace.rkt [KEYS]
(require racket/list racket/match racket/runtime-path
         "../../rackmac-kernel/main.rkt"
         (only-in "../../rackmac-kernel/part/text.rkt" string->rope make-document)
         (only-in "../../rackmac-kernel/part/documents.rkt" snapshot-version))
(define-runtime-path parts-dir "..")
(define keys (match (current-command-line-arguments) [(vector) 1000] [(vector k) (string->number k)]))

(define paragraph (string-append (apply string-append (for/list ([_ (in-range 100)]) "words ")) "\n"))
(define content (apply string-append (for/list ([_ (in-range 1000)]) paragraph)))
(define middle (quotient (string-length content) 2))

(define (load-owner! name)
  (define folder (build-path parts-dir (symbol->string name)))
  (define-values (manifest hash) (read-part-manifest folder))
  (define wanted (append (for/list ([p (in-list (part-manifest-provides manifest))]) (list 'provide (second p))) (part-manifest-needs manifest)))
  (part-owner (load-part! folder #:from 'shipped #:approval (make-approval hash (part-manifest-id manifest) wanted))))
(define (ask service operation . arguments)
  (apply (hash-ref (service-ref service (root-scope-chain (current-workspace) (current-registry) 'workspace)) operation) arguments))

(define (now) (current-inexact-milliseconds))
(define (timed label thunk)
  (collect-garbage)
  (define start (now))
  (define result (thunk))
  (printf "  ~a ~a ms\n" (string-append label (make-string (max 0 (- 58 (string-length label))) #\space)) (real->decimal-string (- (now) start) 3))
  result)

(module+ main
  (printf "Racket ~a, ~a characters, ~a keys in a trial.\n" (version) (string-length content) keys)
  (for ([name (in-list '(documents history))]) (ship-provider! name name (lambda () (load-owner! name))))
  (define id (timed "documents loaded from source at the first call" (lambda () (ask 'documents 'open 'text (make-document (string->rope content) '())))))
  (define d (ask 'documents 'hand id '(read commit-one)))
  (void (timed "history loaded from source at the first call" (lambda () (ask 'history 'steps d))))
  (void (load-owner! 'text))
  (start-kernel!)
  (define (type! n)
    (for ([i (in-range n)])
      (unless (eq? 'done (run-command 'type-text (make-context (current-workspace) #:source 'key) #:arguments (list d (+ middle i) (+ middle i) "x")))
        (error 'type! "key ~a was not done" i))))
  (define (version-now) (snapshot-version (ask 'documents 'read d)))
  (type! 200)
  (for ([round (in-range 3)])
    (printf "--- round ~a\n" (add1 round))
    (timed (format "~a keys" keys) (lambda () (type! keys)))
    (timed "documents ended, loaded again and given its value" (lambda () (unload-owner! (appointed-provider 'documents)) (version-now)))
    (appoint-provider! (load-owner! 'documents) 'documents)
    (timed (format "~a keys on trial, each call kept" keys) (lambda () (type! keys)))
    (define before (version-now))
    (timed (format "the same, and ~a calls played again" keys) (lambda () (unload-owner! (appointed-provider 'documents)) (version-now)))
    (unless (= before (version-now)) (error 'replace "version ~a became ~a" before (version-now)))
    (accept-provider! 'documents)
    (void (timed "undo, which the history that heard them again works out" (lambda () (run-command 'undo (make-context (current-workspace) #:source 'key) #:arguments (list d)))))
    (when (= before (version-now)) (error 'replace "there was nothing to undo")))
  (define reports (remove-duplicates (map (lambda (r) (list (report-level r) (report-subject r) (report-message r))) (recent-reports 200))))
  (printf "reports: ~s\n" reports))
