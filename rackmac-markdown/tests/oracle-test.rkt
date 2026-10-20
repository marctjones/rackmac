#lang racket/base
;; The differential test (design §5, mdlib-oracle #326): 1,000 documents from tests/doc-gen.rkt,
;; parsed with no-extensions, must render to the same HTML as the `commonmark` package
;; (commonmark-lib, a build-dep only) gives once its xexprs are written in cmark's layout by
;; `xexprs->spec-html` below. Skips cleanly when the package is not installed. Disagreements
;; found while building this are kept in oracle-regressions.rktd with the HTML the CommonMark
;; 0.31.2 spec requires, and checked whether or not the package is present.
(require json racket/list racket/runtime-path racket/string rackunit
         "../main.rkt" "doc-gen.rkt" "oracle-writer.rkt")

(define-runtime-path regressions-path "oracle-regressions.rktd")
(define-runtime-path spec-path "spec/spec-0.31.2.json")

(define (ours md) (document->html (parse-document md) #:unsafe? #t))

;; --- regressions (no package needed) ---------------------------------------------------------

(define regressions (call-with-input-file regressions-path read))
(test-case "oracle regressions render as the spec requires"
  (for ([r (in-list regressions)])
    (check-equal? (ours (first r)) (second r) (third r))))

;; --- the oracle ------------------------------------------------------------------------------

(define have-oracle? (and (collection-file-path "main.rkt" "commonmark" #:fail (lambda (_) #f)) #t))

(cond
  [(not have-oracle?)
   (printf "oracle-test: the commonmark package (commonmark-lib) is not installed; differential test skipped\n")]
  [else
   (define string->document (dynamic-require 'commonmark 'string->document))
   (define document->xexprs (dynamic-require 'commonmark/render/html 'document->xexprs))
   (define cdata? (dynamic-require 'xml 'cdata?))
   (define cdata-string (dynamic-require 'xml 'cdata-string))
   (define (theirs md) (xexprs->spec-html (document->xexprs (string->document md)) cdata? cdata-string))
   ;; A diagnostic for the writer itself: the spec examples the package and the writer together
   ;; reproduce exactly (the rest are the package's own departures from 0.31.2 or HTML the
   ;; generator never produces).
   (define spec (call-with-input-file spec-path read-json))
   (printf "oracle: the commonmark package reproduces ~a/~a spec examples through xexprs->spec-html\n"
           (for/sum ([e (in-list spec)]) (if (equal? (theirs (hash-ref e 'markdown)) (hash-ref e 'html)) 1 0))
           (length spec))
   (define n 1000)
   (define disagreements
     (for*/list ([seed (in-range 1 (add1 n))]
                 [md (in-value (generate-document seed))]
                 [a (in-value (ours md))]
                 [b (in-value (theirs md))]
                 #:unless (equal? a b))
       (list seed md a b)))
   (printf "oracle: ~a/~a generated documents agree with the commonmark package\n" (- n (length disagreements)) n)
   (test-case "1,000 generated documents agree with the commonmark package"
     (unless (null? disagreements)
       (fail-check
        (string-join
         (for/list ([d (in-list (take disagreements (min 5 (length disagreements))))])
           (format "seed ~a\nmarkdown: ~s\nours:     ~s\ntheirs:   ~s" (first d) (second d) (third d) (fourth d)))
         "\n\n"))))])
