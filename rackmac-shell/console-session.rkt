#lang racket/base
;; What the console's window talks to (rackmac #684): a place where what a person types is run. One is a Racket apart from Rackmac, held by the system as
;; a script of Run's is; the other is a part, where it runs as the part does. No window here.
(require racket/async-channel racket/contract/base racket/file racket/list racket/match racket/port
         "../rackmac-kernel/main.rkt" "application.rkt" "code-runner.rkt" (only-in "error-place.rkt" error-place))
(provide
 (contract-out
  ;; enter!: gets what was typed. stop!: ends what runs. end!: ends it all. Each returns at once.
  [struct session ([enter! (-> string? any)] [stop! (-> any)] [end! (-> any)]) #:omit-constructor]
  ;; hear!: called on another thread with one of these:
  ;;   (list 'printed bytes)       what is to be shown
  ;;   (list 'busy boolean)        whether something runs, and not only waits to be told more
  ;;   (list 'wrong path line)     where in the part's files the last mistake was
  ;;   (list 'gone string)         it ended by itself, or never began; why
  [racket-session (-> #:private (listof path?) (-> list? any) session?)]
  [part-session (-> symbol? (-> list? any) session?)]          ; the part of the person's with this id, as it is loaded each time
  [language-session (-> (-> list? any) session?)]))            ; a part of its own that was given nothing

(struct session (enter! stop! end!))

;; ---- apart ------------------------------------------------------------------------------------------

(define (racket-session #:private private hear!)
  (define mine (make-custodian))
  (define r (parameterize ([current-custodian mine]) (start-typed-racket private)))
  (define ended? #f)
  (define (end!)
    (unless ended?
      (set! ended? #t)
      (custodian-shutdown-all mine)
      (when (typed-racket? r) ((typed-racket-end! r)))))
  (cond
    [(string? r) (hear! (list 'gone r))]
    [else
     (define (listen)
       (match (with-handlers ([exn:fail? (lambda (_) eof)]) (read (typed-racket-out r)))
         [(list 'printed (? bytes? its)) (hear! (list 'printed its)) (listen)]
         [(list 'waiting (? boolean? waits?)) (hear! (list 'busy (not waits?))) (listen)]
         [_ (unless ended? (hear! (list 'gone "Racket ended.")))]))
     (void (parameterize ([current-custodian mine]) (thread listen)))])
  ;; on a thread of its own, since a program that does not read would have the window wait
  (define-values (typed-in typing) (make-pipe))
  (when (typed-racket? r)
    (void (parameterize ([current-custodian mine]) (thread (lambda () (with-handlers ([exn:fail? void]) (copy-port typed-in (typed-racket-in r))))))))
  (session (lambda (s) (write-string s typing) (newline typing) (void)) end! end!))

;; ---- in a part --------------------------------------------------------------------------------------

(define (part-session id hear!) (session-in (lambda () (loaded id)) hear! void))
(define (loaded id)
  (or (findf (lambda (o) (and (eq? (owner-id o) id) (memq (owner-from o) '(person installed)))) (loaded-owners))
      (raise-user-error (format "The part \u201C~a\u201D is off." id))))

;; The libraries that every part may have are there, since the program names them.
(define language-program #<<PROGRAM
#lang rackmac/part
;; Made by Rackmac for the console: what is typed there runs in here. It was given nothing.
;; rackmac/shell rackmac/views rackmac/days rackmac/characters
(require racket/list racket/math racket/string rackmac/documents rackmac/text)
(provide start)
(define (start _grants) (void))

PROGRAM
  )
(define (language-session hear!)
  (define folder (build-path (data-folder) "console"))
  (make-directory* folder)
  (define (put! name words) (call-with-output-file (build-path folder name) #:exists 'truncate (lambda (out) (write-string words out))))
  (void (put! "part.rktd" "(part 1 (id rackmac-console))\n") (put! "main.rkt" language-program))
  (define p (with-handlers ([exn:fail? exn-message]) (load-part! folder #:from 'person)))
  (cond [(string? p) (hear! (list 'gone p)) (session void void void)]
        [else (session-in (lambda () (part-owner p)) hear! (lambda () (end-part! p)))]))

;; whose: gives the part's owner, or raises why not. at-end: what ends with the session. What is typed is run one after the other, and Stop leaves out
;; what waits, too. What was defined stays.
(define (session-in whose hear! at-end)
  (define mine #f)      ; owns the thread that runs what is typed
  (define typed #f)     ; a channel to it
  (define (try! s)
    (define-values (in out) (make-pipe 65536))
    (define showing (thread (lambda () (copy-port in (make-output-port 'console always-evt (lambda (bytes from to _now? _break?) (when (< from to) (hear! (list 'printed (subbytes bytes from to)))) (- to from)) void)))))
    (define-values (words at)
      (with-handlers ([exn:fail? (lambda (e) (values (exn-message e) #f))])
        (define o (whose))
        (match (try-in-part o s out)
          [(cons words at) (values words (and at (error-place (owner-source o) at)))]
          [_ (values #f #f)])))
    (close-output-port out)
    (thread-wait showing)
    (when words (hear! (list 'printed (string->bytes/utf-8 (string-append words "\n")))))
    (when at (hear! (list 'wrong (car at) (cdr at)))))
  (define (begin!)
    (set! mine (make-custodian))
    (set! typed (make-async-channel))
    (define its typed)
    (parameterize ([current-custodian mine])
      (thread (lambda ()
                (let loop ()
                  (hear! '(busy #f))
                  (define s (async-channel-get its))
                  (hear! '(busy #t))
                  (try! s)
                  (loop))))))
  (define (end!) (custodian-shutdown-all mine))
  (begin!)
  (session (lambda (s) (async-channel-put typed s)) (lambda () (end!) (begin!) (void)) (lambda () (end!) (at-end))))
