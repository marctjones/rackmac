#lang racket/base
;; The address of a link as a person types it, made whole.
(require racket/contract/base)
(provide (contract-out [typed-address (-> string? (and/c string? immutable?))]))      ; or exn:fail:user, in words for the person

;; What is typed without its beginning gets the usual one.
(define (typed-address typed)
  (define s (regexp-replace* #px"^\\s+|\\s+$" typed ""))
  (string->immutable-string
   (cond [(string=? s "") (raise-user-error "A link needs an address.")]
         [(regexp-match? #px"\\s" s) (raise-user-error "An address has no spaces in it.")]
         [(regexp-match? #px"^(#|[A-Za-z][A-Za-z0-9+.-]*:)" s) s]
         [(regexp-match? #px"^[^/@]+@[^/@]+$" s) (string-append "mailto:" s)]
         [else (string-append "https://" s)])))
