#lang racket/base
;; What an element looks like: what it has from the one round it, what its attributes say, the rules of the file, and its own style, in that order. Pure.
(require racket/contract/base racket/list racket/string "css.rkt" "tree.rkt" "values.rkt")
(provide
 (contract-out
  [style/c flat-contract?]                                                    ; a property's name -> its words
  [first-style style/c]
  [element-key (-> node? vector?)]                                            ; as css.rkt has an element
  [style-of (-> node? style/c hash? (listof vector?) style/c)]       ; the style round it, the file's rules, what it is in
  ;; What the file's rules say of it: a property's name -> #t, or 'must for what is !important.
  [ruled-by (-> node? hash? (listof vector?) hash?)]
  [handed-on (listof symbol?)]                                               ; the properties that an element has from what it is in
  [in-styles (listof symbol?)]                                               ; what an attribute cannot say
  [style-ref (->* (style/c symbol?) (any/c) any/c)]
  [style-size (-> style/c flonum?)]                                           ; of its words, in units
  [style-color (-> style/c symbol? (or/c #f rgba/c))]                         ; currentColor too
  [style-part (-> style/c symbol? flonum?)]))                                 ; an opacity

(define handed-on
  '(fill stroke fill-opacity stroke-opacity stroke-width stroke-linecap stroke-linejoin stroke-miterlimit stroke-dasharray stroke-dashoffset fill-rule clip-rule
    color font-family font-size font-weight font-style text-anchor text-align visibility letter-spacing marker-start marker-mid marker-end white-space space
    context-fill context-stroke as-clip paint-order color-interpolation-filters image-rendering text-decoration))
(define its-own '(opacity display clip-path mask filter transform stop-color stop-opacity overflow mix-blend-mode isolation text-decoration-line transform-origin transform-box mask-type
                          flood-color flood-opacity background-color background
                          dominant-baseline alignment-baseline baseline-shift vector-effect))
(define in-styles '(mix-blend-mode isolation marker font background background-color space text-align))
(define known (for/hasheq ([p (in-list (append (remq* (quote (as-clip context-fill context-stroke)) handed-on) its-own))]) (values p #t)))
(define style/c (hash/c symbol? string? #:immutable #t #:flat? #t))
(define first-style (hasheq 'fill "black" 'stroke "none" 'font-size "16" 'color "black"))
(define (style-ref s name [usual #f]) (hash-ref s name usual))
(define (element-key n)
  (vector (or (node-name n) "") (node-attr n 'id) (string-split (node-attr n 'class "")) (node-attrs n)))

(define (style-of n round rules within)
  (define has (for*/fold ([s (hasheq)]) ([p (in-list handed-on)] [v (in-value (hash-ref round p #f))] #:when v) (hash-set s p v)))
  (define (put s name value)
    (define v (string-trim value))
    (cond
      [(memq name '(font)) (put-font s v round)]
      [(eq? name 'marker) (for/fold ([s s]) ([p (in-list '(marker-start marker-mid marker-end))]) (put s p v))]
      [(eq? name 'text-decoration-line) (put s 'text-decoration v)]
      [(not (hash-ref known name #f)) s]
      [(string-ci=? v "inherit") (let ([old (hash-ref round name #f)]) (if old (hash-set s name old) (hash-remove s name)))]
      [(string=? v "") s]
      ;; one that nobody knows is as if it were not there
      [(and (memq name '(fill stroke color stop-color flood-color)) (not (paint? v))) s]
      [(and (eq? name 'color) (string-ci=? v "currentcolor")) s]
      [(eq? name 'font-size) (let ([size (size-in v round)]) (if size (hash-set s name (number->string size)) s))]
      [else (hash-set s name v)]))
  (define with-attrs (for/fold ([s has]) ([(name v) (in-hash (node-attrs n))] #:unless (memq name in-styles)) (put s name v)))
  (define (put-all s says) (for/fold ([s s]) ([d (in-list says)]) (put s (car d) (cdr d))))
  (define its (if (hash-empty? rules) '() (rules-for rules (element-key n) within)))
  (define-values (says must) (read-declarations (node-attr n 'style "")))
  (define usual (put-all (for/fold ([s with-attrs]) ([r (in-list its)]) (put-all s (rule-says r))) says))
  (put-all (for/fold ([s usual]) ([r (in-list its)]) (put-all s (rule-must r))) must))
(define (ruled-by n rules within)
  (define its (if (hash-empty? rules) '() (rules-for rules (element-key n) within)))
  (define says (for*/hasheq ([r (in-list its)] [d (in-list (rule-says r))]) (values (car d) #t)))
  (for*/fold ([all says]) ([r (in-list its)] [d (in-list (rule-must r))]) (hash-set all (car d) 'must)))
(define (paint? v) (or (regexp-match? #px"^(?i:none|currentcolor|context-fill|context-stroke|url\\s*\\()" v) (and (color-in v) #t)))

(define (style-size s) (or (number-in (hash-ref s 'font-size "16")) 16.0))
(define named-sizes (hash "xx-small" 9.0 "x-small" 10.0 "small" 13.0 "medium" 16.0 "large" 18.0 "x-large" 24.0 "xx-large" 32.0))
(define (size-in v round)
  (define now (style-size round))
  (define size (or (hash-ref named-sizes v #f) (cond [(string=? v "smaller") (/ now 1.2)] [(string=? v "larger") (* now 1.2)] [else (length-in v #:whole now #:em now)])))
  (and size (max 0.0 (min 1e6 size))))
;; font: italic bold 12px/1.5 Arial, sans-serif
(define (put-font s v round)
  (define m (regexp-match #px"^(.*?)([0-9.]+(?:px|pt|em|rem|%|mm|cm|in|pc))(?:/\\S+)?\\s+(.+)$" v))
  (cond
    [m
     (define before (string-split (second m)))
     (define size (size-in (third m) round))
     (define weight (or (findf (lambda (w) (regexp-match? #px"^(bold|bolder|lighter|[1-9]00)$" w)) before) "normal"))
     (define slant (or (findf (lambda (w) (member w '("italic" "oblique"))) before) "normal"))
     (hash-set* s 'font-family (fourth m) 'font-size (number->string (or size (style-size round))) 'font-weight weight 'font-style slant)]
    [else s]))

(define (style-color s name)
  (define v (hash-ref s name #f))
  (define (is? w) (and v (string-ci=? v w)))
  (cond [(not v) #f]
        [(is? "currentcolor") (if (eq? name 'color) (color-in "black") (style-color s 'color))]
        [else (color-in v)]))
(define (style-part s name) (part-in (hash-ref s name #f) 1))
