#lang racket/base
;; Which modules reach racket/gui (rally#20's PoC: Rackmac on Rally with racket/gui never loaded).
;; Declares a module and everything it requires, without instantiating any of it, and walks the
;; phase-0 require graph for racket/gui/base or mred. (gui-chain path) is the shortest chain from the
;; module to racket/gui, as a list of paths, or #f when there is none.
;;
;;   racket tools/gui-free.rkt FILE ...     prints each file's chain, or "free"; exits 1 if any has one
(require racket/contract/base racket/path syntax/modcollapse syntax/modresolve)
(provide (contract-out [gui-chain (-> path-string? (or/c #f (listof (or/c path? symbol?))))]
                       [gui-module? (-> (or/c path? symbol?) boolean?)]))

;; racket/gui/base and mred, wherever the gui-lib package is installed
(define (gui-module? name)
  (and (path? name)
       (regexp-match? #rx"(^|/)(racket/gui/base|racket/gui|mred/mred|mred)\\.rkt$"
                      (path->string (simplify-path name)))
       (regexp-match? #rx"gui-lib|/collects/(racket/gui|mred)" (path->string (simplify-path name)))))

;; mpi is relative to the importing module m, so it is collapsed against m's own path before it is
;; resolved; a submodule counts as its enclosing module.
(define (resolved-name mpi m)
  (define r (resolve-module-path (collapse-module-path-index mpi (if (path? m) m `(quote ,m))) #f))
  (define name (if (and (pair? r) (eq? (car r) 'submod)) (cadr r) r))
  (if (path? name) (simplify-path name) name))

;; The modules m requires at phase 0, declared (loaded, not run) as needed.
(define (imports-of m)
  (define spec (if (path? m) m `(quote ,m)))
  ;; a module that can't be declared (a missing collection) is an error, never "free"
  (module-declared? spec #t)
  (let ()
    (for*/list ([phase+mods (in-list (module->imports spec))]
                #:when (eqv? (car phase+mods) 0)
                [mpi (in-list (cdr phase+mods))])
      (resolved-name mpi m))))

(define (gui-chain file)
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (define start (simplify-path (path->complete-path file)))
    (define parent (make-hash (list (cons start #f))))
    (let loop ([frontier (list start)])
      (cond
        [(null? frontier) #f]
        [else
         (define found
           (for*/first ([m (in-list frontier)] [n (in-list (imports-of m))] #:when (gui-module? n))
             (hash-set! parent n m)
             n))
         (cond
           [found (let up ([n found] [acc '()]) (if n (up (hash-ref parent n) (cons n acc)) acc))]
           [else
            (loop (for*/list ([m (in-list frontier)] [n (in-list (imports-of m))]
                              #:unless (hash-has-key? parent n))
                    (hash-set! parent n m)
                    n))])]))))

(module+ main
  (define files (vector->list (current-command-line-arguments)))
  (define bad
    (for/sum ([f (in-list files)])
      (define c (gui-chain f))
      (printf "~a: ~a\n" f
              (if c (map (lambda (p) (if (path? p) (path->string (find-relative-path (current-directory) p)) p)) c) "free"))
      (if c 1 0)))
  (exit (if (zero? bad) 0 1)))
