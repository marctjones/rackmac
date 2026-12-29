#lang racket/base
;; Whose code runs, as Rally knows it. Rally has an owner for each party whose views a program shows and did not write (its docs/DESIGN.md, section 5, "Views from other
;; code"); here each part has one. What a part makes through these libraries is its owner's: Rally keeps it to the part's own view, ends its timers and observers
;; with the part, and can say whose element a paste goes into (pastes.rkt). What Rackmac makes for a part, such as the editor that it asked for, stays Rackmac's: then
;; Rally's owner is put aside, on every way from a part's code to the kernel's and the shell's (run-outside-in!).
;;
;; An owner holds no grants, and Rally's own limit is not set: the part's grants, clock and end are the kernel's (compartment.rkt).
(require racket/contract/base
         (only-in "../rally/rally/element.rkt" call-as-owner current-owner element-owner element? invoke-callback make-owner [element-after-layout! rallys-after-layout!])
         (only-in "../rally/rally/main.rkt" [while-attached! rallys-while-attached!])
         (only-in "../rackmac-kernel/main.rkt" [current-owner running-part] holds? owner-id)
         "../rackmac-kernel/window.rkt")
(provide call-as-part
         (contract-out
          ;; The part that made this element, or #f for Rackmac itself.
          [element-part (-> any/c any/c)]
          [part-may? (-> any/c any/c boolean?)]
          ;; A procedure of Rackmac's for an element that may be a part's, or stand in a part's view: Rally calls it as the part's code, and it goes on as Rackmac's.
          ;; So does the procedure that it gives, if it gives one.
          [as-rackmacs (-> procedure? procedure?)]
          ;; Rally's, for the shell: what they are given is Rackmac's, whosever the element is.
          [while-attached! (-> element? (-> procedure?) any)]
          [element-after-layout! (-> element? (-> any) any)]))

;; By the custodian of the part's grant (view elements), which is what its views start things under. A part that is loaded again has another.
(define owners (make-ephemeron-hasheq))
(define parts (make-weak-hasheq))        ; the kernel's owner for Rally's
(define (owner-of part custodian)
  (or (hash-ref owners custodian #f)
      (let ([its (make-owner (owner-id part) #:custodian custodian)])
        (hash-set! owners custodian its)
        (hash-set! parts its part)
        its)))
(define (element-part el) (let ([its (element-owner el)]) (and its (hash-ref parts its #f))))
(define (part-may? part request) (holds? part request))

;; Rally's work for the part that runs, which makes what is the part's. Rackmac's own code goes on as it is.
(define (call-as-part thunk)
  (define part (running-part))
  (call-window thunk #:within (lambda (work)
                                (define its (owner-of part (current-custodian)))
                                (if (eq? its (current-owner)) (work) (call-as-owner its work)))))

;; Rally's way to run the program's code while an owner's runs, invoke-callback, reports what is raised and goes on. Here it goes to whoever called.
(define (call-as-program thunk)
  (cond
    [(current-owner)
     (define outcome #f)              ; a thunk that gives the results, or raises again
     (invoke-callback #:owner #f #:name 'rackmac
                      (lambda ()
                        (set! outcome
                              (with-handlers ([void (lambda (e) (lambda () (raise e)))])
                                (call-with-values thunk (lambda results (lambda () (apply values results))))))))
     (if outcome (outcome) (raise-user-error "Rackmac's own work was broken off"))]
    [else (thunk)]))
(run-outside-in! call-as-program)

(define (as-rackmacs proc)
  (procedure-rename
   (procedure-reduce-arity-mask
    (lambda arguments
      (define given (call-as-program (lambda () (apply proc arguments))))
      (if (procedure? given) (as-rackmacs given) given))
    (procedure-arity-mask proc))
   (let ([name (object-name proc)]) (if (symbol? name) name 'rackmac))))
(define (while-attached! el start) (rallys-while-attached! el (as-rackmacs start)))
(define (element-after-layout! el thunk) (rallys-after-layout! el (as-rackmacs thunk)))
