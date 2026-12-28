#lang racket/base
;; The names in the text of a Racket program (rackmac #681, #683).
(require rackunit racket/list racket/string "../racket-text.rkt")

;; A text with the caret where ^ is.
(define (at-caret s) (define at (caar (regexp-match-positions #rx"\\^" s))) (values (string-append (substring s 0 at) (substring s (add1 at))) at))
(define (around s) (define-values (text at) (at-caret s)) (map name-use-name (names-around text at)))
(define (name s) (define-values (text at) (at-caret s)) (define n (name-at text at)) (and n (name-use-name n)))
(define (defined text) (map definition-name (definitions text)))

(test-case "what the module defines, with how it is called and the words above it"
  (define text "#lang racket/base\n;; Adds\n;; two.\n(define (add a [b 1])\n  (define inside 2)\n  (+ a b))\n(define ((curried a) b) a)\n(define x 1)\n(define-values (p q) (values 1 2))\n(struct point (x [y #:auto]) #:mutable)\n(define-syntax-rule (twice e) (begin e e))\n(match-define (list one _) x)\n")
  (check-equal? (defined text) '("add" "curried" "x" "p" "q" "point" "point?" "point-x" "set-point-x!" "point-y" "set-point-y!" "twice" "one"))
  (define add (first (definitions text)))
  (check-equal? (definition-header add) "(add a [b 1])")
  (check-equal? (definition-words add) "Adds\ntwo.")
  (check-equal? (substring text (definition-from add) (definition-to add)) "add")
  (check-equal? (definition-header (third (definitions text))) "x")
  (check-false (definition-words (third (definitions text)))))

(test-case "what it requires, the language first"
  (define (given text) (for/list ([i (in-list (imports text))]) (list (import-module i) ((import-names i) '("a" "b")))))
  (check-equal? (given "#lang rackmac/part\n(require racket/list \"words.rkt\")\n")
                '((rackmac/part (("a" . "a") ("b" . "b"))) (racket/list (("a" . "a") ("b" . "b"))) ("words.rkt" (("a" . "a") ("b" . "b")))))
  (check-equal? (given "(require (only-in x a [b c] z) (prefix-in p: (except-in y a)) (rename-in w [a d]) (for-label v) (for-syntax u))")
                '((x (("a" . "a") ("c" . "b"))) (y (("p:b" . "b"))) (w (("d" . "a") ("b" . "b"))) (u (("a" . "a") ("b" . "b"))))))

(test-case "what it provides"
  (check-equal? (provided-names "(provide a (struct-out p) (rename-out [x y])\n (contract-out [f (-> any)] [struct q ([z any/c])] [rename g h any/c]))\n(struct p (n))\n(define x 1)\n")
                '("a" "p" "p?" "p-n" "y" "f" "q" "q?" "q-z" "h"))
  (check-equal? (provided-names "(provide (except-out (all-defined-out) b))\n(define a 1)\n(define b 1)\n") '("a")))

(test-case "what holds at a place"
  (check-equal? (around "(define (f a #:k [k 1] . more)\n  (define z 1)\n  (let loop ([i 0] [j 1]) ^))\n(define other 1)") '("loop" "i" "j" "z" "a" "k" "more"))
  (check-equal? (around "(for/fold ([sum 0]) ([x (in-list l)]\n [(k v) h]) ^") '("sum" "x" "k" "v") "without its last parentheses")
  (check-equal? (around "(match v [(list a (cons b _)) ^] [(vector c) 1])") '("a" "b"))
  (check-equal? (around "(lambda (x) x)\n^") '())
  (check-equal? (around "(let*-values ([(a b) 1]) (lambda (c . d) ^))") '("c" "d" "a" "b"))
  (check-equal? (names-around "" 0) (list)))

(test-case "the name at a place"
  (check-equal? (name "(string-jo^in x)") "string-join")
  (check-equal? (name "(string-join^ x)") "string-join")
  (check-equal? (name "(^string-join x)") "string-join")
  (check-false (name "(f \"string-jo^in\")"))
  (check-false (name "(f) ; string-jo^in"))
  (check-false (name "(f 'na^me 1)"))
  (check-false (name "(f 12^)"))
  (check-false (name "^"))
  (check-equal? (name "(f #\\a \"\u00E9\U1F600\" na^me)") "name"))

(test-case "any text at all has its names, and nothing fails on it"
  (define pieces (vector "(" ")" "[" "]" "\"" "#|" "|#" "#;" ";" "\n" "\n(define " "\n(define (" "\n(struct " "\n(require " "\n(provide " "(only-in " "(let " "(for/fold (" "(match x [" "a" "b" " " "'" "`" "#\\" "#:k" "1" "|" "#<<E" "\r\n" "\U1F600" "(lambda " "(contract-out [" "(struct-out " "." "(rename-out ["))
  (for ([seed (in-range 400)])
    (random-seed seed)
    (define text (string-append* (for/list ([_ (in-range (random 40))]) (vector-ref pieces (random (vector-length pieces))))))
    (define n (string-length text))
    (for ([d (in-list (definitions text))]) (check-true (<= 0 (definition-from d) (definition-to d) n) text))
    (for ([i (in-list (imports text))]) (check-true (list? ((import-names i) '("a" "b"))) text))
    (check-true (list? (provided-names text)) text)
    (for ([at (in-range 0 (add1 n) 5)])
      (check-true (list? (names-around text at)) text)
      (define its (name-at text at))
      (when its (check-equal? (substring text (name-use-from its) (name-use-to its)) (name-use-name its) text)))))
