#lang racket/base
;; What a person types reaches the document by a command, in its turn, and the window does not wait for that (rackmac #932). An edit that is not made
;; within about a frame, since another command holds the kernel's loop, is shown at once and made when its turn comes (waiting.rkt); one that is then
;; refused goes out of the text again, with a message. Commands that were asked for later come after it, and find the document with it.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" call-soon signal-peek)
         "../rackmac-kernel/main.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" document-change-edits text-change)
         "typing-first.rkt" "workspace.rkt")
(provide
 (contract-out
  ;; edits: from, to and what goes there, in the text that the view shows. command: takes them and a version of the document, as edit-text does. then:
  ;; called on the kernel's loop once the edit is made, before any later command. Gives what the command came to, or 'running when it has not yet; then
  ;; later is called with that on the window's thread, once it is known.
  [send-edits! (->* (view-id? symbol? (listof list?)) ((-> any) #:later (-> any/c any)) any)]
  ;; Has the thunk called after everything that waits now: at once when nothing does.
  [after-typing! (-> (-> any) void?)]))

(define frame 0.016)   ; seconds

;; A turn: the document and what is to be done, by a number that grows. The window's thread adds one, and takes it away once it was answered.
(struct turn (document command then) #:authentic)
(define turns (make-hasheqv))
(define last-id 0)

(define-command (take-turn [id value-type])     ; nobody is asked for a value, so it is not offered to a person
  #:title "Type" #:help "Makes the next change that was typed." #:repeatable? #f
  (let ([its (hash-ref turns id)])
    (define-values (change version) (if (turn-document its) (waiting-change! (turn-document its) id (current-run-id)) (values #f #f)))
    (define more (if change (call-invocation (make-invocation (turn-command its) ctx #:arguments (list (document-change-edits change) version))) '()))
    (when (or change (not (turn-document its))) ((turn-then its)))
    more))

(define (post! id view its)
  (hash-set! turns id its)
  (run-command-evt 'take-turn (make-context (current-workspace) #:view view #:source 'key) #:arguments (list id)))
(define (next-id!) (set! last-id (add1 last-id)) last-id)

(define (send-edits! view command edits [then void] #:later [later void])
  (typed!)
  (define waited? (positive? (hash-count turns)))
  (define record (view-record (signal-peek shown-signal) view))
  (define id (next-id!))
  (define number (and record (add-waiting! view id (text-change (document-record-value record) edits))))
  (cond
    [number
     (define answer (post! id view (turn number command then)))
     (define outcome (and (not waited?) (ended id number answer frame)))
     (unless outcome (void (thread (lambda () (let ([its (ended id number answer #f)]) (tell-of-news! its) (call-soon (lambda () (later its))))))))
     (show-latest! #:typed? #t)
     (or outcome 'running)]
    [else
     (when record (change-workspace! (message-change (make-message "The document has moved on, and this was not typed in it." #:level 'error))))
     'cancelled]))

;; What came of it, or #f after so many seconds. What was not made goes out of what is shown.
(define (ended id number answer seconds)
  (define outcome
    (with-handlers ([exn:fail? (lambda (e) (arrange! (failure-told e)) 'failed)])
      (if seconds (wait-answering answer seconds) (sync answer))))
  (when outcome
    (hash-remove! turns id)
    (drop-waiting! number id))
  outcome)

(define (after-typing! thunk)
  (cond
    [(zero? (hash-count turns)) (void (thunk))]
    [else
     (define id (next-id!))
     (define answer (post! id #f (turn #f #f thunk)))
     (void (thread (lambda () (with-handlers ([exn:fail? void]) (sync answer)) (hash-remove! turns id))))]))
