#lang racket/base
;; The names each door provides (hardening item 9; docs/PLAN-2026-12-20-BETTER-EMACS.md, stage A2). A door is a
;; module written for extensions to require: rackmac/api and the core's other *-api modules, `#lang rackmac`, and
;; each built-in's api.rkt (rule 4: another extension reaches a built-in only through it). Every core module is
;; public (DEVELOPMENT.md rule 1), but these are the ones people are told to use, so a name that leaves one breaks
;; somebody's extension. tools/door-names.rktd records them; tests/door-names-test.rkt fails when a door's names
;; differ from the record, naming each name added or gone.
;;
;;   racket tools/door-names.rkt          print each door's count, and whether it matches the record
;;   racket tools/door-names.rkt write    write the record from the doors as they are (after a change on purpose)
;;
;; Read from each module's compiled code (syntax/modcode): nothing is instantiated, so no display is needed.
(require racket/list racket/path racket/pretty racket/runtime-path syntax/modcode
         (only-in "../rackmac/doors.rkt" stable-core-doors))
(provide doors door-names recorded-door-names record-path compare-doors)

(define-runtime-path root "..")
(define-runtime-path record-path "door-names.rktd")

;; Repository-relative paths, in a fixed order.
(define (doors)
  ;; the loader's list (rackmac/doors.rkt), less the reader, which provides no names of its own
  (append (for/list ([d (in-list stable-core-doors)] #:unless (equal? d "lang/reader.rkt")) (string-append "rackmac/" d))
          (sort (for/list ([d (in-list (directory-list (build-path root "rackmac" "ext")))]
                           #:when (file-exists? (build-path root "rackmac" "ext" d "api.rkt")))
                  (format "rackmac/ext/~a/api.rkt" d))
                string<?)))

;; rel -> the sorted names it provides at phase 0 (functions, values and macros alike).
;; racket/base's own names are left out: `#lang rackmac` passes them on, and they are Racket's to keep.
(define (names-of path)
  (define-values (vars stxs) (module-compiled-exports (get-module-code path)))
  (define (at-0 l) (for*/list ([ph (in-list l)] #:when (eqv? (car ph) 0) [n (in-list (cdr ph))]) (car n)))
  (append (at-0 vars) (at-0 stxs)))
(define racket-base-names
  (let ([h (make-hasheq)])
    (for ([n (in-list (names-of (collection-file-path "base.rkt" "racket")))]) (hash-set! h n #t))
    h))
(define (door-names rel)
  (sort (remove-duplicates (for/list ([n (in-list (names-of (simplify-path (build-path root rel))))]
                                      #:unless (hash-ref racket-base-names n #f))
                             n))
        symbol<?))

(define (recorded-door-names)
  (if (file-exists? record-path) (call-with-input-file record-path read) '()))

;; (list (list rel added gone) ...) for each door whose names differ from the record (a door not in the record
;; has all its names added; a recorded door that is gone has all its names gone).
(define (compare-doors)
  (define rec (recorded-door-names))
  (define now (for/list ([d (in-list (doors))]) (cons d (door-names d))))
  (for/list ([rel (in-list (remove-duplicates (append (map car now) (map car rec))))]
             #:unless (equal? (assoc rel now) (assoc rel rec)))
    (define have (cond [(assoc rel now) => cdr] [else '()]))
    (define had (cond [(assoc rel rec) => cdr] [else '()]))
    (list rel (remove* had have) (remove* have had))))

(module+ main
  (define args (current-command-line-arguments))
  (cond
    [(and (= (vector-length args) 1) (equal? (vector-ref args 0) "write"))
     (call-with-output-file record-path #:exists 'truncate
       (lambda (o)
         (displayln ";; Each door's names (tools/door-names.rkt). Written by `racket tools/door-names.rkt write`." o)
         (pretty-write (for/list ([d (in-list (doors))]) (cons d (door-names d))) o)))
     (printf "wrote ~a\n" record-path)]
    [else
     (define diffs (compare-doors))
     (for ([d (in-list (doors))]) (printf "~a ~a\n" (length (door-names d)) d))
     (if (null? diffs)
         (printf "every door matches the record\n")
         (for ([x (in-list diffs)]) (printf "~a differs: added ~a, gone ~a\n" (car x) (cadr x) (caddr x))))]))
