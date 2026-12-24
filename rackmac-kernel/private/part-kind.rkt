#lang racket/base
;; Kinds of document that a part defines (#918). A part has no way to write a method, so it gives its functions as data of
;; the registry, where each is owned: whoever presents such a value or applies such a change, it runs as the part, under a
;; deadline. The values and changes are the kernel's structs round the part's plain data. They name the kind and hold no
;; code, so a part that is loaded again goes on with the values of before.
(require "change.rkt" "errors.rkt" "presentable.rkt" "registry.rkt" "value.rkt")
(provide make-part-kind value-of-kind? (struct-out kind-value) (struct-out kind-change))

;; The kind's functions while it is being made, when its examples are tried and it is not in the registry yet.
(define being-made (make-parameter #f))
(define (method name operation)
  (define making (being-made))
  (define e (newest-entry (current-registry) 'document-kind name))
  (define methods (cond [(and making (eq? (car making) name)) (cdr making)]
                        [e (document-kind-methods (entry-value e))]
                        [else #f]))
  (or (and methods (hash-ref methods operation #f)) (raise-unknown "there is no kind of document named ~a that can ~a" name operation)))

(struct kind-value (kind data)
  #:transparent #:sealed
  #:methods gen:document
  [(define (document-encode v) ((method (kind-value-kind v) 'encode) (kind-value-data v)))
   (define (document-summary v) ((method (kind-value-kind v) 'summary) (kind-value-data v)))]
  #:methods gen:presentable
  [(define (present-text v) ((method (kind-value-kind v) 'present) (kind-value-data v)))])

(struct kind-change (kind data)
  #:transparent #:sealed
  #:methods gen:change
  [(define (change-apply c v)
     (define kind (kind-change-kind c))
     (unless (and (kind-value? v) (eq? (kind-value-kind v) kind))
       (raise-arguments-error 'change-apply "the change is for another kind of document" "kind" kind "value" v))
     (define-values (new inverse) ((method kind 'apply) (kind-change-data c) (kind-value-data v)))
     (values (kind-value kind new) (kind-change kind inverse)))
   (define (change-rebase c over)
     (define kind (kind-change-kind c))
     (define moved (and (kind-change? over) (eq? (kind-change-kind over) kind)
                        ((method kind 'rebase) (kind-change-data c) (kind-change-data over))))
     (and moved (kind-change kind moved)))])

;; The kernel's own check, asked at every commit, so it does not enter the part.
(define ((value-of-kind? name) v) (and (kind-value? v) (eq? (kind-value-kind v) name)))

;; apply: (change-data data) -> (values data inverse-change-data). present: data -> string. encode: data -> bytes; decode:
;; bytes -> data. rebase: (change-data over-data) -> change-data or #f. empty, examples: data.
(define (make-part-kind name #:empty empty #:apply apply #:present present #:encode encode #:decode decode #:doc doc
                        #:rebase [rebase (lambda (_c _over) #f)] #:summary [summary present]
                        #:examples [examples '()] #:files [files '()] #:round-trip [round-trip 'exact])
  (define methods (hasheq 'apply apply 'present present 'encode encode 'rebase rebase 'summary summary))
  (define (made data) (kind-value name data))
  (define kind
    (parameterize ([being-made (cons name methods)])
      (make-document-kind name
                          #:value/c (value-of-kind? name)
                          #:decode (lambda (bytes #:source [_source #f]) (made (decode bytes)))
                          #:empty (lambda () (made empty))
                          #:examples (map made (if (null? examples) (list empty) examples))
                          #:doc doc #:files files #:round-trip round-trip)))
  (struct-copy document-kind kind [methods methods]))
