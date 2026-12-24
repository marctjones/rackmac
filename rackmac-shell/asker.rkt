#lang racket/base
;; How this window asks for what a command still needs (docs/SERVICES.md §7.1): one argument after another, in the picker. What can
;; be picked are the candidates of the argument's type; without any, the answer is typed and the type reads it.
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" call-soon) (only-in "../rally/element.rkt" menu-label-text)
         "../rackmac-kernel/main.rkt" "entries.rkt" "picker.rkt" "workspace.rkt")
(provide (contract-out [can-ask-for? (-> argument? boolean?)]))

;; A symbol is a name of the program's, which nobody is asked to type.
(define (can-ask-for? a)
  (define type (argument-type a))
  (and (or (presentation-type-candidates type) (yes-or-no? type)
           (and (presentation-type-read type) (not (eq? (presentation-type-name type) 'symbol))))
       #t))
(define (yes-or-no? type) (eq? (presentation-type-name type) 'boolean))

;; On the loop's thread, which goes on; the picker shows at the window's next turn.
(define (ask command missing ctx answered)
  (define impossible (findf (lambda (a) (not (can-ask-for? a))) missing))
  (cond
    [impossible
     ;; Not raised: that would count as a failure of the asker's own.
     (arrange! (message-change (make-message (format "~a needs to be given a ~a." (menu-label-text (command-title command))
                                                     (presentation-type-noun (argument-type impossible)))
                                             #:level 'warning)))
     (answered cancelled)]
    [else (call-soon (lambda () (ask-next command missing ctx answered)))]))

(define (ask-next command missing ctx answered)
  (let next ([left missing] [answers '()] [problem #f])
    (cond
      [(null? left) (answered (reverse answers))]
      [else
       (define a (first left))
       (define type (argument-type a))
       (define choices (choices-for a ctx))
       (define (take v) (next (rest left) (cons (if (argument-many? a) (list v) v) answers) #f))
       (define request
         (pick-request (menu-label-text (command-title command)) (argument-prompt a) problem
                       (for/list ([v (in-list choices)] [i (in-naturals)])
                         (candidate i (cond [(eq? v #t) "Yes"] [(not v) "No"] [else (present-title v)]) #f #f))
                       (and (null? choices) (presentation-type-read type) #t)))
       (pick! request
              (lambda (answer)
                (cond
                  [(not answer) (answered cancelled)]
                  [(candidate? answer) (take (list-ref choices (candidate-key answer)))]
                  [else
                   (define v ((presentation-type-read type) answer))
                   (if (and v (presentation-type-accepts? type v))
                       (take v)
                       (next left answers (format "\u201c~a\u201d is not a ~a." answer (presentation-type-noun type))))])))])))

;; What the command proposes comes first.
(define (choices-for a ctx)
  (define type (argument-type a))
  (define candidates (presentation-type-candidates type))
  (define all (cond [candidates (for/list ([v (candidates ctx)]) v)] [(yes-or-no? type) '(#t #f)] [else '()]))
  (define proposed (and (pair? all) (argument-default a) ((argument-default a) ctx)))
  (if proposed (cons proposed (remove proposed all)) all))

(void (register! 'service 'asker (make-provider 'window ask "Rackmac's window")))
