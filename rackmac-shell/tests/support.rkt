#lang racket/base
;; What the shell's tests share: Rackmac started without a window, on Rally's headless host; a person who answers what is asked; and
;; parts that provide a service badly. isolated.rkt comes first.
(require "isolated.rkt" rackunit racket/file racket/list racket/treelist
         (only-in "../../rally/main.rkt" document-set-close! document-set-ids document-set-ref document-unsaved keep-settings! signal-peek)
         (only-in "../../rally/test.rkt" current-choice-answer current-file-choice run-host-step!)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text rope->string)
         "../files.rkt" "../settings.rkt" "../start.rkt" "../workspace.rkt" (only-in "../commands.rkt") (only-in "../kinds/markdown.rkt"))
(provide person test-temp-dir folder file put! until turns answering choosing asked
         type! text-in unsaved? file-of close-all! open-views messages
         part-folder load-approved! with-provider start-shell!)

;; ---- Rackmac ----------------------------------------------------------------------------------------

;; Once in a process, since the kernel has one home.
(define (start-shell! #:safe? [safe? #f])
  (keep-settings! application-name)
  (void (start-parts! #:file (build-path person "kernel.rktd") #:kept-in (build-path person "kept") #:safe? safe?))
  (load-settings!))

;; ---- the person's files -----------------------------------------------------------------------------

(define folder (make-temporary-directory "notes-~a"))
(define (file name) (build-path folder name))
;; Writes a file as another program would. Gives its path.
(define (put! name content)
  (call-with-output-file (file name) #:exists 'truncate
    (lambda (out) (write-bytes (if (string? content) (string->bytes/utf-8 content) content) out)))
  (file name))

;; ---- the person -------------------------------------------------------------------------------------

(define (turns [n 12]) (for ([_ (in-range n)]) (run-host-step!)))
;; Turns the loop until ok? gives something, which it returns. The minute is for a machine that hangs, not a limit on speed.
(define (until what ok?)
  (define end (+ (current-inexact-monotonic-milliseconds) 60000))
  (let loop ()
    (run-host-step! #:timeout 0.01)
    (cond [(ok?)]
          [(> (current-inexact-monotonic-milliseconds) end) (fail (format "waited in vain for ~a" what))]
          [else (loop)])))

(define asked '())   ; what was asked since the last `answering` began, the newest first
;; Every question in body is answered with the button of this name.
(define-syntax-rule (answering answer body ...) (call-answering answer (lambda () body ...)))
(define (call-answering answer thunk)
  (set! asked '())
  (parameterize ([current-choice-answer (lambda (message buttons) (set! asked (cons message asked)) (index-of buttons answer))])
    (begin0 (thunk) (turns))))
;; path: a path, or #f for Cancel.
(define-syntax-rule (choosing path body ...)
  (parameterize ([current-file-choice (lambda _ (and path (list (path->string path))))]) (begin0 (let () body ...) (turns))))

;; ---- the open documents -----------------------------------------------------------------------------

(define (file-of view) (document-set-ref files view))
(define (open-views) (signal-peek (document-set-ids files)))
(define (unsaved? view) (signal-peek (document-unsaved (file-of view))))
(define (text-in view) (rope->string (document-text (document-record-value (view-record (current-workspace) view)))))
(define (type! view s [at 0]) (check-equal? (run! view 'edit-text (list (list at at s))) 'done))
(define (close-all!) (for ([view (in-list (open-views))]) (answering "Don\u2019t Save" (document-set-close! files view))))
(define (messages) (for/list ([m (in-treelist (workspace-messages (current-workspace)))]) (message-text m)))

;; ---- parts ------------------------------------------------------------------------------------------

;; A part's folder: what else its manifest says, and the forms of its one module.
(define (part-folder id fields . forms)
  (define at (build-path test-temp-dir "parts" (symbol->string id)))
  (make-directory* at)
  (with-output-to-file (build-path at "part.rktd") #:exists 'truncate (lambda () (write `(part 1 (id ,id) ,@fields))))
  (with-output-to-file (build-path at "main.rkt") #:exists 'truncate
    (lambda () (write-string "#lang rackmac/part\n") (for ([f (in-list forms)]) (writeln f))))
  at)
;; Loads the part, allowed all it asks for. The code of one that never ends is ended soon.
(define (load-approved! at)
  (define-values (manifest hash) (read-part-manifest at))
  (define asks (append (for/list ([p (in-list (part-manifest-provides manifest))]) (list 'provide (second p))) (part-manifest-needs manifest)))
  (load-part! at #:limits (limits (* 64 1024 1024) 400 400 5000) #:approval (make-approval hash (part-manifest-id manifest) asks)))

;; Runs thunk while a part of the person's provides the service: operations is what provide-service! is given after its name.
(define (with-provider service id operations thunk #:before [before '()])
  (define p
    (load-approved! (apply part-folder id `((provides (service ,service)))
                           `(,@before (provide start) (define (start grants) (provide-service! ',service ,@operations))))))
  (define choice (string->symbol (format "services.~a" service)))
  (dynamic-wind
   (lambda () (set-setting! choice id))
   thunk
   (lambda () (reset-settings! (list choice)) (end-part! p))))
