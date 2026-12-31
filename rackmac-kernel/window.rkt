#lang racket/base
;; For the program that has the window: the libraries it offers to parts, and a part's code on the window's thread
;; (docs/ELEMENTS.md, docs/KERNEL.md §9.7).
(require racket/contract/base "private/ambient.rkt" "private/apart.rkt" "private/compartment.rkt" "private/grant.rkt" "private/invoker.rkt" "private/libraries.rkt" (only-in "private/unasked.rkt" declare-form-needs!) (only-in "private/permission.rkt" ask-with! declare-reach! near-with! permit-part! permission-question? permission-question-part permission-question-own? permission-question-request permission-question-permission permission-question-how permission-question-level) (only-in "private/part.rkt" every-name-for-parts file-that-defines names-for-parts))
(provide
 (contract-out
  [offer-library! (->* (symbol? path? namespace? #:identity string?) (#:needs (or/c #f known-request?)) void?)]
  [names-for-parts (-> (hash/c symbol? (listof symbol?) #:immutable #t))]
  [every-name-for-parts (-> (hash/c symbol? (listof symbol?) #:immutable #t))]     ; with those that Racket has too
  [file-that-defines (-> symbol? symbol? (or/c #f (cons/c path? symbol?)))]        ; a library's name: its file, and its name there
  [hand-over (-> any/c (-> procedure? any/c) any/c)]
  [hand (-> any/c any/c)]                                                          ; the same, with what rallys-values-in! was given
  [handed-over? (-> any/c boolean?)]
  [handed-over-ended? (-> any/c boolean?)]
  [call-window (->* ((-> any)) (#:within (-> (-> any) any)) any)]
  [run-outside-in! (-> (-> (-> any) any) void?)]     ; what goes round the kernel's and the program's code while a part has called it
  [rallys-values-in! (-> (-> procedure? any/c) void?)]   ; tells the procedures that are the toolkit's own values, for what parts give each other on the window's thread
  [kernels-own (-> procedure? procedure?)]
  [parts-own (-> procedure? procedure?)]
  [call-view (-> procedure? any)]
  ;; Asking the person before a part uses what is restricted (docs/TRUST.md §17). The procedure is given the question and what takes the answer, once: #f, #t, or the path of the
  ;; program when the part asked for one by name. It is called on a thread of the kernel's.
  [ask-with! (-> (-> permission-question? (-> (or/c boolean? string?) any) any) void?)]
  [near-with! (-> (-> (listof path?)) void?)]        ; gives the folders and files that no question is asked about
  ;; A form of the program's own that registers something for a part, and what the part has to have been given for it: Load This Part writes that into the manifest.
  [declare-form-needs! (-> symbol? known-request? void?)]
  ;; That a command or a service of the program's reaches outside without asking the person itself.
  [declare-reach! (-> symbol? symbol? (or/c 'files 'network 'programs 'secrets 'full) void?)]
  ;; Parts of other people's in programs of their own (private/apart.rkt says how): here, and in such a program.
  [run-apart-with! (-> #:problem (-> (or/c #f string?)) #:start (-> owner? path? string? list? (-> (-> any) any) any) void?)]
  [owner-grant (-> owner? any/c (or/c #f grant?))]   ; what the part was given for the request
  [doors-elsewhere! (-> procedure? void?)]
  [start-work (-> (-> any) any)]                     ; as a part's own work, when it is a part's code that calls it
  [permit-part! (-> owner? known-request? (-> any) void?)]      ; does something for a part on its word, at once or when the person has allowed it
  [permission-question? (-> any/c boolean?)]
  [permission-question-part (-> permission-question? symbol?)]
  [permission-question-own? (-> permission-question? boolean?)]
  [permission-question-request (-> permission-question? known-request?)]
  [permission-question-permission (-> permission-question? symbol?)]
  [permission-question-how (-> permission-question? (or/c 'command 'start 'act 'work))]
  [permission-question-level (-> permission-question? (or/c 'each 'once))]))
(define (handed-over? v) (in-place? v))
(define (handed-over-ended? v) (and (in-place? v) (in-place-ended? v)))
;; For what the program gives a part to call: it runs as the kernel, and not as the part that calls it.
(define (kernels-own proc) (own proc kernel-owner 'callback))
;; For what the running part gives in a value that the program keeps and that is not taken apart on its way: it runs as that part, whoever calls it, and may
;; take as long as presenting a value does.
(define (parts-own proc) (own proc (current-owner) 'data))
