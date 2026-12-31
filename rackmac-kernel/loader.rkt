#lang racket/base
;; The loader: a part, read as data, compiled and run in a compartment of its own with the grants it was approved for
;; (docs/REDESIGN.md §3.3 to §3.5), and the kernel's file of approvals.
(require racket/contract/base "private/ambient.rkt" "private/apart.rkt" "private/grant.rkt" "private/home.rkt" "private/kernel-file.rkt" "private/loader.rkt" "private/owning.rkt" "private/part.rkt" "private/part-forms.rkt" "private/permission.rkt"
         "private/question.rkt" "private/start.rkt" "private/trying.rkt" "private/unasked.rkt")

(provide
 (contract-out
  [load-part!
   (->* (path-string?)
        (#:from (or/c 'person 'installed 'shipped) #:approval (or/c #f approval?) #:limits limits? #:kept-in (or/c #f path-string?))
        part?)]
  [part? (-> any/c boolean?)]
  [part-declaration (-> part? part-manifest?)]
  [part-hash (-> part? string?)]
  [part-owner (-> part? owner?)]
  [part-started (-> part? any/c)]
  [part-ended? (-> part? boolean?)]
  [call-part (->* (part? procedure?) (#:deadline-ms (or/c #f (and/c real? positive?))) #:rest list? any)]
  [end-part! (-> part? void?)]
  [struct part-manifest
    ([id symbol?] [provides (listof list?)] [needs (listof request?)] [compartment (or/c 'language 'place 'process)] [main string?] [copy-of (or/c #f string?)]
     [patches (listof patch?)])
    #:omit-constructor]
  [exn:fail:rackmac:part? (-> any/c boolean?)]
  [exn:fail:rackmac:part-field (-> exn:fail:rackmac:part? symbol?)]
  [make-approval (-> string? symbol? (listof (or/c known-request? approved-request? (lambda (v) (equal? v '(inside))))) approval?)]
  [approval? (-> any/c boolean?)]
  [approval-hash (-> approval? string?)]
  [approval-part (-> approval? symbol?)]
  [approval-grants (-> approval? list?)]
  [set-kernel-home!
   (->* (#:file path-string? #:shipped path-string?)
        (#:kept-in (or/c #f path-string?) #:never (listof path-string?) #:safe? boolean?)
        void?)]
  [compile-shipped! (-> path-string? (listof path-string?) void?)]      ; the folder of the shipped parts, and those to compile and keep there, for the package
  [safe-mode? (-> boolean?)]
  [load-parts!
   (->* ((listof path-string?)) (#:person (listof path-string?) #:installed (listof path-string?))
        (values (listof part?) (listof question?)))]
  [struct question ([part symbol?] [path path?] [hash string?] [requests (listof known-request?)] [before (listof known-request?)] [whose (or/c 'own 'changed 'other)])
    #:omit-constructor]
  [load-part-again! (-> path-string? #:from (or/c 'person 'installed) #:approval approval? part?)]
  ;; What a person types to try it inside a part that is loaded. Gives #f, or what went wrong and the file and line of the part where, if any.
  [try-in-part
   (->* (owner? string? output-port?) (#:module (or/c #f string?) #:source (or/c #f string?) #:line exact-positive-integer?)
        (or/c #f (cons/c string? (or/c #f (cons/c string? exact-positive-integer?)))))]
  ;; What is other in a part since it was loaded, because a person ran it inside: the newest first.
  [struct live-change ([module string?] [name (or/c #f symbol?)] [text string?] [before (or/c #f string?)] [entries list?]) #:omit-constructor]
  [live-changes (-> owner? (listof live-change?))]
  [take-back-change! (-> owner? live-change? (or/c #f (cons/c string? any/c)))]     ; gives what try-in-part gives
  [form-around (-> string? exact-nonnegative-integer? (or/c #f (list/c (or/c #f symbol?) exact-nonnegative-integer? exact-nonnegative-integer?)))]
  ;; What the part's program plainly needs and its manifest does not ask for.
  [unasked-requests (-> path-string? (listof known-request?))]
  [part-question (-> path-string? (or/c #f question?))]
  [request-words (-> (or/c known-request? approved-request? (lambda (v) (equal? v '(inside)))) string?)]
  [request-by-name? (-> known-request? boolean?)]     ; it asks for a program that the person has to point to
  [answer-question! (->* (question? (listof (or/c known-request? approved-request?))) (#:mine? boolean? #:inside? boolean?) approval?)]
  [apart-problem (-> (or/c #f string?))]                                 ; why a part of somebody else's runs inside Rackmac here, or #f when it has a program of its own
  [lacks-apart (-> (listof request?) (listof request?))]                 ; what of these a part can have only inside Rackmac
  [let-inside? (-> list? boolean?)]                                          ; of an approval's grants: that the person had it run inside
  [approval-of (-> path-string? (or/c #f approval?))]                    ; with which the part can be loaded as its files are now
  ;; Whose code a part is, and what the person is asked about when it is used (docs/TRUST.md §17).
  [claim-part! (->* (path-string?) (#:elsewhere? boolean?) void?)]       ; it is the person's own: Rackmac has just made it for them
  [disown-part! (-> symbol? void?)]
  [part-standing (-> path-string? (or/c 'own 'changed 'other))]          ; whose it is; 'changed: their own, with files that something else than Rackmac has written since
  [own-file-written! (-> path? path? bytes? void?)]                      ; the part's folder, and what Rackmac has just saved in a file of it for the person
  [permission-of (-> known-request? (or/c #f permission/c))]
  [loaded-hash (-> owner? (or/c #f string?))]                            ; of the files that a part of the person's was loaded from
  [asked-now? (-> symbol? boolean?)]                                     ; whether a question about what the part uses is before the person
  [permissions-of (-> symbol? (listof known-request?))]                  ; what it was allowed for good when it used it
  [forget-permissions! (-> symbol? void?)]
  [level-now (-> level-name/c (or/c #f level/c))]
  [set-level! (-> level-name/c (or/c #f level/c) void?)]
  [program-from-before (-> symbol? known-request? (or/c #f string?))]
  [approvals-now (-> (listof approval?))]
  [withdraw-approval! (-> approval? void?)]
  [turn-off-part! (-> symbol? list?)]
  [turn-on-part! (-> symbol? void?)]
  [part-off? (-> symbol? boolean?)]
  [keep-provider! (-> symbol? void?)]
  [forget-provider! (-> symbol? void?)]
  [read-part-manifest (-> path-string? (values part-manifest? string?))]
  ;; Of the person's changes of single definitions of a shipped part (docs/REDESIGN.md §3.10).
  [struct patch ([file string?] [module string?] [name symbol?] [replaces string?])]
  [struct part-definition ([name symbol?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [text string?] [hash string?]) #:omit-constructor]
  [patches-of (-> path-string? (or/c #f (cons/c symbol? (listof (cons/c patch? (or/c #f part-definition?))))))]
  [module-definitions (-> path-string? (listof part-definition?))]))

(define permission/c (or/c 'files 'network 'programs 'secrets 'full))
(define level/c (or/c 'each 'once 'tell 'never))
(define level-name/c (or/c 'all 'others permission/c))

;; What a part asks for, and the hash that an approval of it names, without running anything of it.
(define (read-part-manifest path)
  (define written (read-part-source (simplify-path (path->complete-path path))))
  (values (part-source-manifest written) (part-source-hash written)))
