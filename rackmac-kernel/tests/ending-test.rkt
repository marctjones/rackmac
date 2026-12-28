#lang racket/base
;; Code of a part's that does not come back, wherever it was called from, and parts that are ended while they work (rackmac #947).
;; It is always the part to blame that is named and ended, and the document and everyone else go on.
(require rackunit racket/contract/base racket/list racket/port racket/runtime-path compiler/find-exe "../main.rkt" "made-part.rkt" "support.rkt")

(define (messages id) (map report-message (reports-about id)))
(define (stops id) (length (filter (lambda (m) (regexp-match? #rx"^stopped after" m)) (messages id))))
(define forever '(define (forever . _) (forever)))

;; ---- what is told of a change, and what may refuse one ------------------------------------------------

(for ([kind '(change-listener change-filter)] [need '((documents read) (documents change))] [id '(deaf-listener stuck-filter)])
  (test-case (format "a ~a that never returns is ended each time, then its part is off, and every change is made" kind)
    (define d (open! "text"))
    (void (load-made! id #:needs (list need) forever `(define (start _grants) (register! ',kind ',id forever))))
    (for ([n '(1 2 3)])
      (check-false (turned-off? id))
      (insert! d 0 (number->string n))
      (check-equal? (stops id) n))
    (check-true (turned-off? id))
    (insert! d 0 "4")
    (check-equal? (text-now d) "4321text")
    (check-equal? (stops id) 3 "it is not called again")
    (for ([_ 4]) (undo! d))
    (check-equal? (text-now d) "text")))

;; Its limits are 200 ms for a callback and 400 for a command. It grows with the document, and Undo is kept by such a part (rackmac #1015).
(test-case "what hears a change has a command's time for it"
  (define d (open! "text"))
  (void (load-made! 'thorough #:needs '((documents read))
                    '(define (work until) (when (< (current-inexact-milliseconds) until) (work until)))
                    '(define (start _grants)
                       (register! 'change-listener 'thorough (lambda (_) (work (+ 250 (current-inexact-milliseconds))))))))
  (for ([n '(1 2 3)]) (insert! d 0 (number->string n)))
  (check-equal? (stops 'thorough) 0)
  (check-false (turned-off? 'thorough)))

;; ---- whose time it is -----------------------------------------------------------------------------------

(register! 'service-slot 'errand (make-service-slot 'errand (-> any) void #:deadline 60000 #:doc "Does something."))
(register! 'setting 'services.errand (make-setting-spec 'services.errand symbol? 'default #:doc "Which."))
(define (with-errand provider-id callback-ms work body)
  (define provider
    (load-made! provider-id #:provides '((service errand)) #:limits (limits (* 64 1024 1024) callback-ms 60000 5000)
                forever `(define (start _grants) (provide-service! 'errand (lambda () ,work)) (void))))
  (define caller-id (string->symbol (format "calls-~a" provider-id)))
  (define caller
    (load-made! caller-id #:needs '((call (service errand))) '(define (start _grants) (lambda () (call-service 'errand 'errand)))))
  (set-setting! 'services.errand provider-id)
  (body (part-started caller) caller-id)
  (set-setting! 'services.errand 'default)
  (for ([p (list caller provider)]) (unless (part-ended? p) (end-part! p))))

(test-case "a part's time rests while another's code runs"
  (with-errand 'unhurried 60000 '(begin (sleep 1) "done")
    (lambda (call caller-id)                       ; which has 200 ms itself
      (check-equal? (call) "done")
      (check-equal? (stops caller-id) 0))))

(test-case "it is the slow one that is ended and named, and not who asked it"
  (with-errand 'endless 300 '(forever)
    (lambda (call caller-id)
      (call)                                       ; the service's default answers in its place
      (check-equal? (stops 'endless) 1)
      (check-equal? (stops caller-id) 0))))

;; ---- its own threads ------------------------------------------------------------------------------------

(test-case "a part whose own thread takes too much memory is ended, and the rest goes on"
  (define d (open! "text"))
  (define many (load-made! 'hoarder '(define kept '()) '(define (more) (set! kept (cons (make-vector 1000 0) kept)) (more)) '(define (start _grants) (start-work more) (void))))
  (check-true (eventually (lambda () (part-ended? many))))
  (check-true (eventually (lambda () (= 2 (length (messages 'hoarder))))))
  (check-true (turned-off? 'hoarder))
  (check-equal? (messages 'hoarder) '("hoarder was turned off" "stopped at its memory limit of 64 MiB"))
  ;; One that is far too large is refused as it is asked for, which is an error in the part's own code.
  (define one (load-made! 'glutton '(define (start _grants) (sync (start-work (lambda () (make-vector 200000000 0)))) (void))))
  (check-equal? (messages 'glutton) '("out of memory"))
  (end-part! one)
  (insert! d 0 "a ")
  (check-equal? (text-now d) "a text"))

(test-case "what a part keeps between calls counts, and it is ended for that too, whoever called it last"
  (define p (load-made! 'keeper '(define kept '()) '(define (start _grants) (lambda () (set! kept (cons (make-vector 100000 0) kept)) (length kept)))))
  (define most
    (let loop ([n 0])
      (define now (with-handlers ([exn:fail:kernel? (lambda (_) #f)]) ((part-started p))))
      (if (and now (< now 2000)) (loop now) n)))
  (check-true (< most 1999) "2000 would be 1.6 GB")
  (check-true (eventually (lambda () (turned-off? 'keeper)))))

(define-command (say-so) #:title "Say So" #:help "Changes the text." (void (insert! (context-document ctx) 0 "said ")))
(test-case "a thread of a part's that never rests keeps nobody waiting, and ends with its part"
  (define d (open! "text"))
  (define p (load-made! 'restless forever '(define threads '()) '(define (start _grants) (set! threads (for/list ([_ 4]) (start-work forever))) threads)))
  (check-equal? (run-command 'say-so (context-on d)) 'done)
  (check-equal? (text-now d) "said text")
  (define threads (part-started p))
  (check-false (apply sync/timeout 0 threads))
  (end-part! p)
  (for ([t (in-list threads)]) (check-not-false (sync/timeout 30 t))))

(define-runtime-path end-again "child/end-again.rkt")
(test-case "a part is ended forty times while it works, without a freeze, and nothing of it is left"
  (define-values (child out in _err) (subprocess #f #f 'stdout (find-exe) end-again))
  (close-output-port in)
  (define said (make-channel))
  (void (thread (lambda () (channel-put said (port->string out)))))
  (define answer (sync/timeout 120 said))
  (unless answer (subprocess-kill child #t))
  (check-equal? answer "as it was\n"))

(define-runtime-path made-part.rkt "made-part.rkt")
(define-runtime-path loader.rkt "../loader.rkt")
(define-runtime-path invoker.rkt "../private/invoker.rkt")
;; A kernel of its own, so that all of it can be shut down, as `raco test` does after a file (#1010).
(test-case "a part that ends because everything does is not said to have reached its memory limit"
  (define all (make-custodian))
  (define said (open-output-string))
  (define-values (at-limit! hoarder)
    (parameterize ([current-custodian all] [current-namespace (make-base-namespace)] [current-error-port said])
      (define load-made! (dynamic-require made-part.rkt 'load-made!))
      (values (dynamic-require invoker.rkt 'at-memory-limit!)
              ((dynamic-require loader.rkt 'part-owner) (load-made! 'bystander '(define (start _grants) (void)))))))
  (define heard (make-log-receiver (current-logger) 'warning 'rackmac-kernel))
  (custodian-shutdown-all all)
  (check-true (at-limit! hoarder #f))
  (check-false (sync/timeout 0.2 heard))
  (check-equal? (get-output-string said) ""))
