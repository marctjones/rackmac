#lang racket/base
;; Where things were defined (docs/TEXT-FIRST-SURFACES-DESIGN.md §5.1): the source location of a
;; command, a setting, a panel and, as their registries learn to record them, toolbar items,
;; context items, status segments and modes, for Show Definition and Explain a Command. Pure.
;;
;; The macros people write (define-command, define-setting, define-panel) record the srcloc of
;; their use with quote-srcloc. Each registry records and restores sites inside its own
;; register-undo! thunk, so unloading an extension removes its sites without adding a kind of its
;; own to the extension's counts.
;;
;; A registry that is a function (add-toolbar-item!, setting-set!, bind-key!) gets the split the
;; command registry has: `define-site-alias` makes its exported name a macro, so a call records
;; the srcloc of the call, while the name used as a value (map, apply) is still the plain function,
;; which then records only the file of the extension loading (`extension-site`). Existing
;; extensions keep working either way.
(require syntax/location (for-syntax racket/base) "owner.rkt")
(provide set-site! restore-site! definition-site define-site-alias extension-site)

(define sites (make-hash))   ; (cons kind name) -> srcloc

;; Records loc (a srcloc, or #f for "not known") for kind/name and returns what was there before,
;; for the registry's undo to hand back to restore-site!.
(define (set-site! kind name loc)
  (define key (cons kind name))
  (define old (hash-ref sites key #f))
  (if loc (hash-set! sites key loc) (hash-remove! sites key))
  old)

(define (restore-site! kind name old) (void (set-site! kind name old)))

;; The srcloc recorded for kind/name, or #f.
(define (definition-site kind name) (hash-ref sites (cons kind name) #f))

;; The loading extension's file as a srcloc without a line, or #f outside extension loading.
(define (extension-site)
  (define e (current-extension))
  (define p (and e (extension-path e)))
  (and p (srcloc p #f #f #f #f)))

;; (define-site-alias name proc): `name` called is (proc #:site <its srcloc> arg ...); `name` as a
;; value is proc. proc takes #:site, #f when unknown.
(define-syntax-rule (define-site-alias name proc)
  (define-syntax (name stx)
    (syntax-case stx ()
      [(_ . args) (quasisyntax (proc #:site (quote-srcloc (unsyntax stx)) . args))]
      [id (identifier? #'id) #'proc])))
