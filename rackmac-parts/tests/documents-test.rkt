#lang racket/base
;; The documents and history parts through their services: changes, undo as a model, taking a run back, and a kind that is no text.
(require rackunit racket/file racket/list racket/runtime-path racket/string rackcheck "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/tests/support.rkt"
         "../../rackmac-kernel/part/documents.rkt"
         (only-in "../../rackmac-kernel/part/text.rkt" text-change) (only-in "../../rally/rally/text.rkt" gen:change))

(define (edit-of number at s #:base [base (version-now number)])
  (edit number base (text-change (snapshot-value (call-service 'documents 'read number)) (list (list at at s))) (hasheq)))

(test-case "a list of edits is made whole or not at all"
  (define d (open! "x"))
  (check-false (call-service 'documents 'commit (list (edit-of d 0 "a") (edit-of d 0 "b" #:base 99))))
  (check-equal? (text-now d) "x")
  (check-not-false (call-service 'documents 'commit (list (edit-of d 0 "a") (edit-of d 1 "b"))))
  (check-equal? (text-now d) "axb"))

(test-case "a group that a filter refuses in part leaves the document as it was"
  (define d (open! "hello"))
  (define before (call-service 'documents 'read d))
  (define-values (guard _)
    (with-owner 'no-z (lambda () (register! 'change-filter 'no-z #:scope (in-document d)
                                            (lambda (e _value) (and (not (equal? (hash-ref (edit-note e) 'label #f) "z")) (edit-change e)))))))
  (define refused (struct-copy edit (edit-of d 1 "z") [note (hasheq 'label "z")]))
  (check-false (call-service 'documents 'commit (list (edit-of d 0 "a") refused)))
  (check-eq? (snapshot-value (call-service 'documents 'read d)) (snapshot-value before))
  (unload guard))

(test-case "undo passes over a change that is not a step, moving with it"
  (define d (open! "abc"))
  (insert! d 3 "d")
  (insert! d 0 ">>" #:note (hasheq 'purpose 'background))
  (undo! d)
  (check-equal? (text-now d) ">>abc")
  (redo! d)
  (check-equal? (text-now d) ">>abcd"))

;; ---- a model of undo ------------------------------------------------------------------------------

(define-command (edit-in-groups [groups value-type]) #:title "Edit" #:help "Makes each group of edits a change."
  (for ([edits (in-list groups)]) (edit! (context-document ctx) edits)))

;; The texts one can go back to, now, and the ones one can go forward to.
(test-case "undo and redo go through the texts between the runs"
  (check-property
   (make-config #:tests 120)
   (property ([ops (gen:list (gen:choice (gen:const 'undo) (gen:const 'redo) (gen:list gen:natural #:max-length 3)) #:max-length 14)])
     (define d (open! "start of it"))
     (define ctx (context-on d))
     (for/fold ([past '()] [now "start of it"] [future '()] #:result (void)) ([op (in-list ops)])
       (define-values (p n f)
         (case op
           [(undo) (undo! d) (if (null? past) (values past now future) (values (cdr past) (car past) (cons now future)))]
           [(redo) (redo! d) (if (null? future) (values past now future) (values (cons now past) (car future) (cdr future)))]
           [else
            (define groups (for/list ([k (in-list op)]) (list (list 0 (min k (string-length now) 1) (format "~a" k)))))
            (run-command 'edit-in-groups ctx #:arguments (list groups))
            (if (null? groups) (values past now future) (values (cons now past) (text-now d) '()))]))
       (check-equal? (text-now d) n)
       (values p n f))
     (close! d))))

;; ---- a kind that is no text -----------------------------------------------------------------------

(struct tally (count) #:transparent #:methods gen:presentable [(define (present-text t) (number->string (tally-count t)))])
(struct count-up (by)
  #:transparent
  #:methods gen:change [(define (change-apply c t) (values (tally (+ (tally-count t) (count-up-by c))) (count-up (- (count-up-by c)))))
                        (define (change-rebase a b [_back #f]) (values a b))])
(test-case "undo and redo of a kind that is no text"
  (check-property
   (make-config #:tests 40)
   (property ([start (gen:integer-in -1000 1000)] [steps (gen:list (gen:integer-in 1 9) #:max-length 6)])
     (define d (open! (tally start) #:kind 'tally))
     (define (now) (snapshot-value (call-service 'documents 'read d)))
     (define seen
       (for/fold ([seen (list (tally start))]) ([by (in-list steps)])
         (call-service 'documents 'commit-one d (version-now d) (count-up by) (hasheq))
         (cons (now) seen)))
     (for ([was (in-list (cdr seen))])
       (undo! d)
       (check-equal? (now) was))
     (check-false (undo! d))
     (for ([was (in-list (cdr (reverse seen)))])
       (redo! d)
       (check-equal? (now) was))
     (check-false (redo! d)))))

;; ---- steps of typing ------------------------------------------------------------------------------

(define (type-at! number at s) (insert! number at s #:note (hasheq 'typing? #t 'label "Typing")))

(test-case "typing without a pause is one step, and a pause begins another"
  (define d (open! ""))
  (type-at! d 0 "a")
  (type-at! d 1 "b")
  (sleep 0.6)
  (type-at! d 2 "c")
  (check-equal? (undo-steps d) '("Typing" "Typing"))
  (undo! d)
  (check-equal? (text-now d) "ab")
  (undo! d)
  (check-equal? (text-now d) "")
  (redo! d)
  (check-equal? (text-now d) "ab"))

(test-case "typing in another place is a step of its own, without a pause too"
  (define d (open! "0123456789"))
  (type-at! d 0 "a")
  (type-at! d 11 "b")
  (undo! d)
  (check-equal? (text-now d) "a0123456789"))

(test-case "typing that says it begins a step does, and what follows joins it"
  (define d (open! ""))
  (type-at! d 0 "a")
  (insert! d 1 "b" #:note (hasheq 'typing? #t 'new-step? #t 'label "Typing"))
  (type-at! d 2 "c")
  (undo! d)
  (check-equal? (text-now d) "a")
  (undo! d)
  (check-equal? (text-now d) ""))

;; ---- several at once ------------------------------------------------------------------------------

(test-case "changes from several threads at once are all made, and undo takes back every one"
  (define d (open! ""))
  (define (add! letter)
    (define s (call-service 'documents 'read d))     ; the value and its version, from one moment
    (check-not-false (call-service 'documents 'commit-one d (snapshot-version s) (text-change (snapshot-value s) (list (list 0 0 letter))) (hasheq))))
  (for-each sync (for/list ([letter '("a" "b" "c" "d")]) (thread (lambda () (for ([_ 25]) (add! letter))))))
  (check-equal? (sort (string->list (text-now d)) char<?) (append* (for/list ([c '(#\a #\b #\c #\d)]) (make-list 25 c))))
  (check-equal? (version-now d) 100)
  (check-equal? (length (undo-steps d)) 100)
  (for ([_ 100]) (undo! d))
  (check-equal? (text-now d) ""))

;; ---- what a part says of its changes --------------------------------------------------------------

(define all-documents '((documents read) (documents change)))
(test-case "a part's change is known as its own, whatever the part says of it"
  (define d (open! "text"))
  (define-values (o status)
    (with-part 'forger #:given all-documents
      (lambda () (insert! d 0 "a " #:note (hasheq 'by 'kernel 'purpose 'undo 'takes-back '(1 . 1))))))
  (check-equal? status 'loaded)
  (check-equal? (map commit-by (call-service 'documents 'since d 0)) '(forger))
  (check-equal? (length (undo-steps d)) 1 "it is a step, and no undo")
  (undo! d)
  (check-equal? (text-now d) "text")
  (unload o))

(test-case "a part cannot take back what a command did"
  (define d (open! "text"))
  (run-command 'edit-in-groups (context-on d) #:arguments '((((0 0 "a ")))))
  (define run (commit-run (first (call-service 'documents 'since d 0))))
  (check-true (exact-integer? run))
  (define-values (_o status) (with-part 'reverser #:given all-documents (lambda () (call-service 'documents 'take-back run))))
  (check-equal? (first status) 'failed)
  (check-equal? (text-now d) "a text"))

;; ---- another part for the documents ---------------------------------------------------------------

;; Rackmac's own under another name, but that it never ends when it is to make a change with the label "hang".
(define-runtime-path shipped-documents "../documents")
(define elsewhere (make-temporary-directory "other-documents-~a"))
(void (plumber-add-flush! (current-plumber) (lambda (_) (delete-directory/files elsewhere #:must-exist? #f))))
(define (load-documents! id)
  (define at (build-path elsewhere (symbol->string id)))
  (copy-directory/files shipped-documents at)
  (define (put! name f)
    (define before (file->string (build-path at name)))
    (define after (f before))
    (when (equal? before after) (error 'load-documents! "~a is not as this test expects" name))
    (display-to-file after (build-path at name) #:exists 'truncate))
  (put! "part.rktd" (lambda (s) (string-replace s "(id documents)" (format "(id ~a)" id))))
  (put! "main.rkt" (lambda (s) (string-replace s "(define (commit-all edits)"
                                                 "(define (commit-all edits)\n    (when (equal? (hash-ref (edit-note (first edits)) 'label #f) \"hang\") (let loop () (loop)))")))
  (define-values (_manifest hash) (read-part-manifest at))
  (load-part! at #:limits quiet-limits #:approval (make-approval hash id '((provide documents)))))
(define (hang! d) (check-exn exn:fail:kernel:owner? (lambda () (insert! d 0 "hung " #:note (hasheq 'label "hang")))))
(define shipped-owner (appointed-provider 'documents))

(test-case "after going back from another part's documents, all that was typed is there, also what that part hung in"
  (define p (load-documents! 'on-trial))
  (define d (open! "text"))
  (insert! d 0 "before ")
  (appoint-provider! (part-owner p) 'documents)
  (insert! d 0 "during ")
  (hang! d)
  (check-equal? (text-now d) "during before text")
  (check-equal? (restore-provider! shipped-owner 'documents) '())
  (accept-provider! 'documents)
  (check-equal? (text-now d) "hung during before text")
  (for ([_ 3]) (undo! d))
  (check-equal? (text-now d) "text")
  (end-part! p))

(test-case "another part's documents that hang three times are turned off, and Rackmac's own has every document as it was"
  (define p (load-documents! 'hangs))
  (define d (open! "text"))
  (appoint-provider! (part-owner p) 'documents #:on-trial? #f)
  (insert! d 0 "a ")
  (for ([_ 3]) (hang! d))
  (check-true (turned-off? 'hangs))
  (check-equal? (text-now d) "a text")
  (check-equal? (owner-from (appointed-provider 'documents)) 'shipped)
  (insert! d 0 "still ")
  (check-equal? (text-now d) "still a text")
  (undo! d) (undo! d)
  (check-equal? (text-now d) "text"))
