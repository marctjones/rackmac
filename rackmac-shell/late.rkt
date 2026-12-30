#lang racket/base
;; What reads a file format, loaded when a file of that format first needs it and not when Rackmac starts (#1077):
;;
;;   (require-late "../rackmac-odf/main.rkt" odt->word word->odt)
;;
;; Each name is a procedure here, which loads the module when it is first called; [name another] calls it another, as in only-in. A name that is no
;; procedure cannot be had this way, and what requires this may not call one while it is itself being loaded.
;;
;; A module whose loading is cut off, or is done by two threads at once, can stay half made (#923). So it is loaded by a thread that nobody ends, with the lock of
;; Racket's module registry, as Rally does it (its private/base/late.rkt), and whoever needs it waits, on whatever thread. That thread has what held when this
;; module was loaded: a part that calls such a procedure may not read files itself.
;;
;; A module may load a library of the system's by its name, as openssl does. Racket goes on to a file of that name in the current folder when the system has none, and a
;; program is started from any folder, so meanwhile that is a folder where only the system writes.
;;
;; The first file of a format waits for its module, some half a second. So a run notes which modules were called for, and the next one loads those once
;; its window is still (launch.rkt).
(require (for-syntax racket/base) racket/contract/base)
(provide require-late
         (contract-out
          [late-used (-> (listof string?))]                        ; the names of the modules that were called for in this run
          [load-late-soon! (-> (listof string?) thread?)]))        ; loads those of these names that there are, one after the other. What cannot be loaded says so when it is called for

(define-syntax (require-late stx)
  (syntax-case stx ()
    [(_ file wanted ...)
     (string? (syntax-e #'file))
     ;; The names are in a vector, which is a plain variable. To look up a name with a contract, Racket loads the compile-time part of every module there is.
     (with-syntax ([within (datum->syntax #'file (string->symbol (string-append "late " (syntax-e #'file))))]
                   [((its-name name) ...) (for/list ([w (in-list (syntax->list #'(wanted ...)))]) (syntax-case w () [(its-name name) w] [name #'(name name)]))]
                   [(at ...) (for/list ([i (in-range (length (syntax->list #'(wanted ...))))]) i)])
       #'(begin
           (module within racket/base
             (require (only-in file its-name ...))
             (provide procedures)
             (define procedures (vector its-name ...)))
           (define its (late-procedures (module-path-index-join '(submod "." within) (variable-reference->module-path-index (#%variable-reference)))
                                        (format "~s ~s" (variable-reference->module-source (#%variable-reference)) 'within)))
           (define name (late-procedure its at 'name)) ...))]))

(define (late-procedure its at name)
  (procedure-rename (make-keyword-procedure (lambda (keys values . arguments) (keyword-apply (vector-ref (its) at) keys values arguments))
                                            (lambda arguments (apply (vector-ref (its) at) arguments)))
                    name))
(define as-it-was (current-parameterization))
(define here (variable-reference->empty-namespace (#%variable-reference)))
;; Gives a procedure that gives the vector. Of two threads that need it at once, both ask for the module, and the second finds it loaded.
(define (late-procedures module name)       ; name: the same in every run
  (define loaded #f)
  (define (load) (loaded-outside module))
  (hash-set! all name load)
  (lambda ()
    (hash-set! used name #t)
    (or loaded
        (let ([result (load)])
          (when (exn? result) (raise result))
          (set! loaded result)
          result))))
;; The name of a module -> what loads it, and those that were called for. A module of the program is there once, so nothing is ever taken out.
(define all (make-hash))
(define used (make-hash))
(define (late-used) (sort (hash-keys used) string<?))
(define (load-late-soon! names)
  (thread (lambda () (for* ([name (in-list names)] [load (in-value (hash-ref all name #f))] #:when load) (load) (sleep 0.05)))))
(define (loaded-outside module)
  (define result (box #f))
  (define (load) (namespace-call-with-registry-lock here (lambda () (dynamic-require module 'procedures))))
  (sync (thread-dead-evt
         (call-with-parameterization as-it-was
           (lambda () (thread (lambda () (parameterize ([current-namespace here] [current-directory (find-system-path 'sys-dir)]) (set-box! result (with-handlers ([exn? values]) (load))))))))))
  (unbox result))
