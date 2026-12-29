#lang racket/base
;; The documents and history parts through their services: changes, undo as a model, taking a run back, and a kind that is no text.
(require rackunit racket/list racket/string rackcheck "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/tests/support.rkt"
         "../../rackmac-kernel/part/documents.rkt" (only-in "../../rackmac-kernel/part/undo.rkt" assistant-source)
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

;; ---- what one source did -----------------------------------------------------------------------------

(define (asked! d n edits) (edit! d edits #:note (hasheq 'label "Asked" 'source (assistant-source n))))
(define (undo-of! d n) (call-service 'history 'undo-of d (assistant-source n)))
(define (redo-of! d n) (call-service 'history 'redo-of d (assistant-source n)))

(test-case "all that one request changed is undone and redone by itself, and what was typed stays"
  (define d (open! "one two three"))
  (asked! d 1 '((0 3 "1")))
  (insert! d 0 "So: ")
  (asked! d 1 '((6 9 "2")))
  (asked! d 2 '((8 13 "3")))
  (check-equal? (text-now d) "So: 1 2 3")
  (insert! d 9 "!")
  (check-equal? (undo-of! d 2) 'done)
  (check-equal? (text-now d) "So: 1 2 three!")
  (check-equal? (undo-of! d 1) 'done)
  (check-equal? (text-now d) "So: one two three!")
  (check-false (undo-of! d 1) "it is undone")
  (check-false (redo-of! d 2) "the one before comes first")
  (insert! d 0 "- ")
  (check-equal? (redo-of! d 1) 'done "typing does not take it away")
  (check-equal? (text-now d) "- So: 1 2 three!")
  (check-equal? (redo-of! d 2) 'done)
  (check-equal? (text-now d) "- So: 1 2 3!")
  (undo-of! d 2)
  (asked! d 3 '((0 2 "")))
  (check-false (redo-of! d 2) "a new request does"))

(test-case "one request is one step of the Undo key, which passes over what was undone by itself"
  (define d (open! "a b c"))
  (asked! d 1 '((0 1 "A")))
  (insert! d 5 "!")
  (asked! d 1 '((4 5 "C")))
  (undo! d)
  (check-equal? (text-now d) "a b c!")
  (redo! d)
  (check-equal? (text-now d) "A b C!")
  (undo-of! d 1)
  (undo! d)
  (check-equal? (text-now d) "a b c" "the typing is next")
  (redo! d) (redo! d)
  (check-equal? (text-now d) "A b C!"))

(test-case "that the person changed the same words is said, and their words stay"
  (define d (open! "Pay in thirty days."))
  (asked! d 1 '((7 13 "forty-five")))
  (insert! d 9 "XY")
  (check-equal? (undo-of! d 1) 'beside)
  (check-true (string-contains? (text-now d) "XY"))
  (check-true (string-contains? (text-now d) "thirty")))

(test-case "a request of which nothing is left is undone without a change"
  (define d (open! "a"))
  (asked! d 1 '((1 1 "bc")))
  (edit! d '((1 3 "")))
  (define version (version-now d))
  (check-not-false (undo-of! d 1))
  (check-equal? (version-now d) version)
  (check-false (undo-of! d 1)))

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
(struct set-to (count) #:transparent
  #:methods gen:change [(define (change-apply c t) (values (tally (set-to-count c)) (set-to (tally-count t))))])
(test-case "a request whose changes cannot be told from later ones is undone while it is the last, and is stuck after that"
  (define d (open! (tally 1) #:kind 'tally))
  (define (now) (tally-count (snapshot-value (call-service 'documents 'read d))))
  (define (set-it! n note) (call-service 'documents 'commit-one d (version-now d) (set-to n) note))
  (set-it! 2 (hasheq 'label "Asked" 'source (assistant-source 1)))
  (check-equal? (undo-of! d 1) 'done)
  (check-equal? (now) 1)
  (check-equal? (redo-of! d 1) 'done)
  (check-equal? (now) 2)
  (set-it! 3 (hasheq 'label "Mine"))
  (check-equal? (undo-of! d 1) 'stuck)
  (check-equal? (now) 3))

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

(test-case "closing a document ends its past, and its number is not used again"
  (define d (open! "text"))
  (insert! d 0 "a ")
  (close! d)
  (check-exn #rx"not open" (lambda () (undo-steps d)))
  (check-exn #rx"not open" (lambda () (undo! d)))
  (define next (open! "text"))
  (check-true (> next d))
  (check-equal? (undo-steps next) '())
  (check-exn #rx"not open" (lambda () (insert! d 0 "b "))))

;; ---- a run that is taken back ---------------------------------------------------------------------

(define-command (edit-then-fail [edits value-type]) #:title "Fail" #:help "Makes each edit a change, then fails."
  (for ([e (in-list edits)]) (insert! (context-document ctx) 0 e))
  (error "on purpose"))
(define-command (undo-then-fail) #:title "Fail" #:help "Undoes, then fails."
  (undo! (context-document ctx))
  (error "on purpose"))
(define (fails! name d . arguments) (check-exn #rx"on purpose" (lambda () (run-command name (context-on d) #:arguments arguments))))

(test-case "a command that fails leaves what could be undone and redone as it was"
  (define d (open! "abc"))
  (insert! d 0 "1")
  (insert! d 0 "2")
  (undo! d)
  (fails! 'edit-then-fail d '("x" "y" "z"))
  (check-equal? (text-now d) "1abc")
  (check-equal? (length (undo-steps d)) 1 "nothing of the command is a step")
  (redo! d)
  (check-equal? (text-now d) "21abc")
  (fails! 'undo-then-fail d)
  (check-equal? (text-now d) "21abc")
  (check-false (redo! d) "the undo that was taken back is no step to redo")
  (undo! d)
  (undo! d)
  (check-equal? (text-now d) "abc"))

(test-case "typing goes on in the same step after a command that failed"
  (define d (open! ""))
  (type-at! d 0 "a")
  (fails! 'edit-then-fail d '("x"))
  (type-at! d 1 "b")
  (undo! d)
  (check-equal? (text-now d) ""))

(test-case "after runs that fail among edits, undos and redos, undo and redo are those of a document that never had them"
  (check-property
   (make-config #:tests 100)
   (property ([ops (gen:list (gen:choice (gen:const 'undo) (gen:const 'redo) (gen:const 'fail) (gen:const 'fail-undoing) (gen:one-of '("a" "bc"))) #:max-length 14)])
     (define-values (d plain) (values (open! "start") (open! "start")))
     (for ([op (in-list ops)])
       (case op
         [(undo) (check-equal? (and (undo! d) #t) (and (undo! plain) #t))]
         [(redo) (check-equal? (and (redo! d) #t) (and (redo! plain) #t))]
         [(fail) (fails! 'edit-then-fail d '("x" "yy"))]
         [(fail-undoing) (fails! 'undo-then-fail d)]
         [else (insert! d 0 op) (insert! plain 0 op)])
       (check-equal? (text-now d) (text-now plain))
       (check-equal? (undo-steps d) (undo-steps plain)))
     (close! d)
     (close! plain))))
