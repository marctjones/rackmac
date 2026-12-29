#lang racket/base
;; Kinds of document that a part defines (#918). A part has no way to write a method, so it gives its functions as data of
;; the registry, where each is owned: whoever presents such a value or applies such a change, it runs as the part, under a
;; deadline. The values and changes are the kernel's structs round the part's plain data. They name the kind and hold no
;; code, so a part that is loaded again goes on with the values of before.
(require "ambient.rkt" "errors.rkt" "invoker.rkt" "presentable.rkt" "registry.rkt" "text.rkt" "value.rkt"
         (only-in "../part/text.rkt" bytes->rope make-document rope->bytes string->rope))
(provide make-part-kind make-text-kind value-of-kind? (struct-out kind-value) (struct-out kind-change))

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
  #:methods gen:presentable
  [(define (present-text v) ((method (kind-value-kind v) 'present) (kind-value-data v)))])

;; The change is of the same sort as a text's, so that the documents and history parts treat both alike.
(struct kind-change (kind data)
  #:transparent #:sealed
  #:methods gen:change
  [(define (change-apply c v)
     (define kind (kind-change-kind c))
     (unless (and (kind-value? v) (eq? (kind-value-kind v) kind))
       (raise-arguments-error 'change-apply "the change is for another kind of document" "kind" kind "value" v))
     (define-values (new inverse) ((method kind 'apply) (kind-change-data c) (kind-value-data v)))
     (values (kind-value kind new) (kind-change kind inverse)))
   ;; Each moved past the other, or two #f when the kind cannot tell them apart.
   (define (change-rebase a b [_back #f])
     (define kind (kind-change-kind a))
     (define (moved c over) ((method kind 'rebase) (kind-change-data c) (kind-change-data over)))
     (define-values (a* b*) (if (and (kind-change? b) (eq? (kind-change-kind b) kind)) (values (moved a b) (moved b a)) (values #f #f)))
     (if (and a* b*) (values (kind-change kind a*) (kind-change kind b*)) (values #f #f)))
   (define (change-compose a b [_undone #f])
     (define kind (kind-change-kind a))
     (define both (and (kind-change? b) (eq? (kind-change-kind b) kind) ((method kind 'compose) (kind-change-data a) (kind-change-data b))))
     (and both (kind-change kind both)))])

;; The kernel's own check, so it does not enter the part.
(define ((value-of-kind? name) v) (and (kind-value? v) (eq? (kind-value-kind v) name)))

;; apply: (change-data data) -> (values data inverse-change-data). present: data -> string. encode: data -> bytes; decode:
;; bytes -> data. With keeps-file? they are as a text kind's below: encode is (data bytes) -> bytes, and either may give a string that says why
;; not. rebase: (change-data over-data) -> change-data or #f. compose: (change-data later-data) -> both as one, or #f. empty, examples: data.
;; empty may also be a procedure that makes it, called when one is first needed: then the start of the program does not wait for the kind's reader.
(define (make-part-kind name #:empty empty #:apply apply #:present present #:encode encode #:decode decode #:doc doc
                        #:rebase [rebase (lambda (_c _over) #f)]
                        #:compose [compose (lambda (_c _later) #f)]
                        #:examples [examples '()] #:files [files '()] #:round-trip [round-trip 'exact]
                        #:keeps-file? [keeps-file? #f] #:read-only? [read-only? #f])
  (define methods (hasheq 'apply apply 'present present 'encode encode 'rebase rebase 'compose compose))
  (define (made data) (kind-value name data))
  (define kind
    (parameterize ([being-made (cons name methods)])
      (make-document-kind name
                          #:value/c (value-of-kind? name)
                          #:decode (lambda (bytes #:source [_source #f])
                                      (define read (decode bytes))
                                      (if (and keeps-file? (string? read)) read (made read)))
                          #:encode (if keeps-file?
                                        (lambda (v file) ((method name 'encode) (kind-value-data v) file))
                                        (lambda (v) ((method name 'encode) (kind-value-data v))))
                          #:late? (procedure? empty)
                          #:empty (lambda () (made (if (procedure? empty) (empty) empty)))
                          #:examples (map made (if (and (null? examples) (not (procedure? empty))) (list empty) examples))
                          #:doc doc #:files files #:round-trip round-trip #:keeps-file? keeps-file? #:read-only? read-only?)))
  (struct-copy document-kind kind [methods methods]))
;; A kind whose values are texts, as Rackmac's own notes are: the documents and history parts, the text view and every command for a
;; text work with it. examples: strings. empty: a string, or a document, or a procedure that makes one, as above.
;;
;; Without decode and encode it is all data and its files are UTF-8, so none of the part's code stands between a text and its file. With
;; them the file is something else and its bytes are kept (value.rkt). decode: bytes -> document, or a string that says why the
;; file cannot be shown. encode: (document bytes) -> bytes, from what was read, or #f for a document in no file yet, or
;; a string that says why it cannot be written; an unchanged one does not come to it. Both run as the part, with the time that loading has.
(define (make-text-kind name #:doc doc #:parent [parent 'text] #:files [files '()] #:examples [examples '()] #:empty [empty ""]
                        #:decode [decode #f] #:encode [encode #f] #:read-only? [read-only? #f])
  (unless (eq? (and decode #t) (and encode #t)) (raise-arguments-error 'make-text-kind "decode and encode go together" "kind" name))
  (define (kernels proc) (own proc kernel-owner 'data))
  (define (text s) (if (string? s) (make-document (string->rope s)) s))
  (make-document-kind name #:parent parent #:doc doc #:files files
                      #:value/c (kernels (lambda (v) (document? v)))
                      ;; bare, so that registering the kind makes them the part's
                      #:decode (if decode
                                   (lambda (bytes #:source [_source #f]) (decode bytes))
                                   (kernels (lambda (bytes #:source [_source #f]) (make-document (bytes->rope bytes)))))
                      #:encode (or encode (kernels (lambda (v) (rope->bytes (document-text v)))))
                      #:late? (procedure? empty)
                      #:empty (if (procedure? empty) (lambda () (text (empty))) (kernels (lambda () (text empty))))
                      #:examples (map text (if (procedure? empty) examples (cons empty examples)))
                      #:round-trip (if decode 'lossy 'exact) #:keeps-file? (and decode #t) #:read-only? read-only?))
