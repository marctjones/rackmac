#lang racket/base
;; Command: what a person can do, with typed arguments, a context as a value, and transactions as its result
;; (docs/KERNEL.md §7).
(require racket/contract/base
         "private/capability.rkt" "private/command.rkt" "private/context.rkt" "private/key-chord.rkt" "private/presentation-type.rkt" "private/presented.rkt"
         "private/resolve.rkt" "private/step.rkt" "private/value.rkt")

(define source/c (apply or/c sources))
(define run-id/c exact-nonnegative-integer?)

(provide
 define-command
 (contract-out
  [struct command
    ([name symbol?] [title string?] [help string?] [arguments (listof argument?)] [applies procedure?] [procedure procedure?]
     [repeatable? boolean?])
    #:omit-constructor]
  [make-command
   (->* (symbol? procedure? #:title string? #:help string?)
        (#:arguments (listof argument?) #:applies (-> context? any) #:repeatable? boolean?)
        command?)]
  [struct argument
    ([name symbol?] [type presentation-type?] [prompt string?] [default (or/c #f procedure?)] [optional? boolean?]
     [from-subject? boolean?] [many? boolean?])
    #:omit-constructor]
  [make-argument
   (->* (symbol? presentation-type?)
        (#:prompt (or/c #f string?) #:default (or/c #f (-> context? any/c)) #:optional? boolean? #:from-subject? boolean? #:many? boolean?)
        argument?)]
  [command-asks-for (-> command? string?)]
  [commands-for (-> context? (listof presented?) (listof command?))]
  [struct context
    ([workspace workspace?] [view (or/c #f view-id?)] [document (or/c #f docref?)] [subject subject?] [scope scope-chain?]
     [source source/c] [extend? boolean?] [capabilities (listof capability?)] [run (or/c #f run-id/c)] [addresses hash?])
    #:omit-constructor]
  [make-context
   (->* (workspace?)
        (#:view (or/c #f view-id?) #:subject subject? #:source source/c #:extend? boolean? #:capabilities (listof capability?))
        context?)]
  [context-record (-> context? (or/c #f document-record?))]
  [context-value (-> context? any/c)]
  [context-setting (-> context? symbol? any/c)]
  [context-argument-address (-> context? symbol? (or/c #f address? (listof (or/c #f address?))))]
  [context-refresh (-> context? context?)]
  [cancelled cancelled?]
  [cancelled? (-> any/c boolean?)]
  [call-with-answers (-> list? (-> any) any)]
  [struct invocation ([command symbol?] [arguments list?] [context context?] [key (or/c #f key-chord?)]) #:omit-constructor]
  [make-invocation (->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) invocation?)]
  [struct invocation-template ([command symbol?] [arguments list?])]
  [step-datum? (-> any/c boolean?)]
  [invocation->step (-> invocation? step-datum?)]
  [step->invocation (-> step-datum? context? invocation?)]))
