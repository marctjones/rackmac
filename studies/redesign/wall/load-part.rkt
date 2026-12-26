#lang racket/base
;; A study's stand-in for the loader and the wall inside Racket (docs/REDESIGN.md sections 3.3 and 3.5).
;; A part is source text. It is read as data with every reader extension off, wrapped in the part language, and
;; declared in a namespace of its own, under the part's custodian, a guard that refuses files and the network, and a
;; weaker code inspector. A call into it runs in a nested thread under a custodian of its own, with a deadline.
(require racket/runtime-path (only-in racket/port open-output-nowhere) racket/list racket/string racket/math racket/match racket/set)
(require (only-in "part-lang.rkt"))   ; declared here so that it can be attached to each part's namespace
(provide compile-part load-part part? part-custodian part-start call-part call-ended? call-ended-why
         load-refused load-refused? load-refused-message deny-all-guard part-language-path)

(define-runtime-path part-language-path "part-lang.rkt")
(define-namespace-anchor here)
(define kernel-namespace (namespace-anchor->empty-namespace here))
(define attached '(racket/base racket/list racket/string racket/math racket/match racket/set))

(struct part (name namespace custodian guard inspector start))
(struct load-refused (message))
(struct call-ended (why))

(define (deny-all-guard parent)
  (make-security-guard parent
                       (lambda (who path modes)
                         (when (or (memq 'write modes) (memq 'delete modes) (memq 'execute modes) (memq 'read modes))
                           (raise (exn:fail (format "~a: the part was not given ~a" who path) (current-continuation-marks)))))
                       (lambda (who host port mode) (raise (exn:fail (format "~a: the part was not given the network" who) (current-continuation-marks))))
                       (lambda (who path dest) (raise (exn:fail (format "~a: the part was not given links" who) (current-continuation-marks))))))

;; The forms of a part's source. The first line must be the language line; after it no reader extension is accepted,
;; so nothing of the file runs while it is read (rackmac #851).
(define (read-part-forms source name)
  (define in (open-input-string source))
  (port-count-lines! in)
  (unless (equal? (read-line in) "#lang rackmac/part")
    (raise-user-error 'load-part "a part begins with the line #lang rackmac/part"))
  (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f]
                 [read-accept-graph #f] [read-accept-box #t] [read-accept-dot #t] [read-accept-infix-dot #f])
    (let loop ([acc '()])
      (define form (read-syntax name in))
      (if (eof-object? form) (reverse acc) (loop (cons form acc))))))

;; #:language is for the study only: the same loading with another module language, to see what the second nets
;; hold when the allow-list has a hole.
;; #:language is for the study only: the same loading with another module language, to see what the second nets
;; hold when the allow-list has a hole. #:compiled is the bytes that compile-part gave for this source earlier: the
;; loader then reads them itself, under its own inspector, and compiles nothing.
(define (load-part name source #:memory-limit [limit (* 64 1024 1024)] #:language [language `(file ,(path->string part-language-path))]
                   #:compiled [kept #f] #:declare-strong? [declare-strong? #f])
  (define custodian (make-custodian))
  (custodian-limit-memory custodian limit custodian)
  (define guard (deny-all-guard (current-security-guard)))
  (define strong (current-code-inspector))
  (define weak (make-inspector strong))
  (define ns (make-base-empty-namespace))
  (for ([m (in-list attached)]) (namespace-attach-module kernel-namespace m ns))
  (namespace-attach-module kernel-namespace part-language-path ns)
  (with-handlers ([(lambda (e) #t)
                   (lambda (e) (custodian-shutdown-all custodian)
                     (load-refused (if (exn? e) (exn-message e) (format "~s" e))))])
    (define compiled
      (if kept
          (parameterize ([read-accept-compiled #t]) (read (open-input-bytes kept)))
          (compile-part-form name source language ns weak)))
    (define start
      (parameterize ([current-namespace ns] [current-custodian custodian] [current-security-guard guard]
                     [current-code-inspector weak] [current-output-port (open-output-nowhere)]
                     [current-input-port (open-input-bytes #"")] [exit-handler (lambda (code) (error 'exit "a part cannot end Rackmac"))])
        (call-in-nested-thread
         (lambda ()
           ;; Declared under the loader's own inspector: Racket refuses compiled code that uses unsafe operations when
           ;; it is declared under a weaker one, and ordinary macros (for, match) expand to such operations. What the
           ;; part's own source may name was already checked under the weaker inspector when it was compiled.
           (if declare-strong? (parameterize ([current-code-inspector strong]) (eval compiled)) (eval compiled))
           (dynamic-require `',name 'start)))))
    (part name ns custodian guard weak start)))

;; Expanding and compiling runs no code of the part, since a part has no phase-1 code: only the macros of its
;; language and of the libraries on its list. So it is done without the part's guard, which would refuse the
;; expander its own reading of compiled libraries. Declaring and running the module is done as the part.
(define (compile-part-form name source language ns weak)
  (define forms (read-part-forms source name))
  ;; `module` is this file's own binding of it; the rest has no context, so the part sees only its language.
  (define module-form (datum->syntax #f (list* #'module name language forms)))
  ;; The expander may load more of an allowed library while it expands (the phase-1 half of racket/match, say).
  ;; Racket refuses library code that was loaded under a weaker inspector, so libraries are loaded under the
  ;; loader's own, as racket/sandbox does. The part's own source is still expanded under the weaker one.
  (define strong (current-code-inspector))
  (define load (current-load/use-compiled))
  (parameterize ([current-namespace ns] [current-code-inspector weak]
                 [current-load/use-compiled (lambda (path name) (parameterize ([current-code-inspector strong]) (load path name)))])
    (compile module-form)))

;; The compiled form of a part as bytes, to keep beside the hash of its source.
(define (compile-part name source #:language [language `(file ,(path->string part-language-path))])
  (define ns (make-base-empty-namespace))
  (for ([m (in-list attached)]) (namespace-attach-module kernel-namespace m ns))
  (namespace-attach-module kernel-namespace part-language-path ns)
  (define out (open-output-bytes))
  (write (compile-part-form name source language ns (make-inspector (current-code-inspector))) out)
  (get-output-bytes out))

;; Calls proc, a procedure of the part, as the part: its guard, a custodian for this call, and a deadline. Gives what
;; it returned, or a call-ended saying why it did not return.
(define (call-part p proc #:deadline-ms [deadline 50] . args)
  (define c (make-custodian (part-custodian p)))
  (define done (make-semaphore))
  (define ended-by-deadline? #f)
  (define watchdog
    (thread (lambda () (unless (sync/timeout (/ deadline 1000.0) done)
                         (set! ended-by-deadline? #t)
                         (custodian-shutdown-all c)))))
  (begin0
    (with-handlers ([(lambda (e) #t)
                     (lambda (e) (call-ended (cond [ended-by-deadline? 'deadline]
                                                   [(custodian-shut-down? (part-custodian p)) 'memory-limit]
                                                   [(exn? e) (exn-message e)]
                                                   [else 'raised-a-value])))])
      (parameterize ([current-custodian c] [current-security-guard (part-guard p)] [current-namespace (part-namespace p)]
                     [current-code-inspector (part-inspector p)] [current-output-port (open-output-nowhere)]
                     [current-input-port (open-input-bytes #"")] [exit-handler (lambda (code) (error 'exit "a part cannot end Rackmac"))])
        (call-in-nested-thread (lambda () (apply proc args)))))
    (semaphore-post done)
    (custodian-shutdown-all c)))
