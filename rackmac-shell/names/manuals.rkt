#lang racket/base
;; What the reference for people who write parts, and Rally's manual, say of each name. The pages are read when this is compiled, since they are not in the
;; application; it is compiled again when one changes. It is large, so known.rkt loads it only when it is asked for.
(require (for-syntax racket/base racket/list compiler/cm-accomplice "manual.rkt"))
(provide ours rallys)      ; name -> (cons use words)

(define-syntax (entries stx)
  (syntax-case stx ()
    [(_ folder ...)
     (let*-values ([(here _name _dir?) (split-path (syntax-source stx))]
                   [(files) (append* (for/list ([folder (in-list (syntax->list #'(folder ...)))])
                                       (define found (filter (lambda (p) (regexp-match? #rx"[.]scrbl$" (path->string p))) (directory-list (simplify-path (build-path here (syntax-e folder))) #:build? #t)))
                                       (when (null? found) (raise-syntax-error #f "there is no manual there" stx folder))
                                       (sort found path<?)))])
       (for-each register-external-file files)
       (datum->syntax stx (list 'quote (manual-entries files)) stx))]))
(define ours (entries "../../docs/guide"))
(define rallys (entries "../../rally/rally/scribblings" "../../rally/rally-text/scribblings"))
