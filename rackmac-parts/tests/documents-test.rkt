#lang racket/base
;; The documents and history parts through their services: changes, undo as a model, taking a run back, and a kind that is no text.
(require rackunit racket/list rackcheck "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/tests/support.rkt"
         "../../rackmac-kernel/part/documents.rkt"
         (only-in "../../rackmac-kernel/part/text.rkt" text-change) (only-in "../../rally/rally-text/main.rkt" gen:change))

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
