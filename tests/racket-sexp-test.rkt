#lang racket/base
;; Racket's brackets and indentation (rackmac/ext/code-languages/racket-sexp.rkt): pure, so tested on strings.
;; A static require of the module (rule 6: this file calls no loader).
(require rackunit racket/string
         "../rackmac/ext/code-languages/racket-sexp.rkt")

;; The indentation the line after `before` should get, `before` ending in a line break.
(define (indent-after before [after ""])
  (define s (string-append before after))
  (racket-indent s (string-length before)))

(test-case "top level is column 0"
  (check-equal? (indent-after "(define x 1)\n") 0)
  (check-equal? (indent-after "") 0))

(test-case "a body form indents its body by 2"
  (check-equal? (indent-after "(define (f x)\n") 2)
  (check-equal? (indent-after "(let ([a 1])\n") 2)
  (check-equal? (indent-after "  (when ok?\n") 4)
  (check-equal? (indent-after "(for/list ([x xs])\n") 2)
  (check-equal? (indent-after "(define-command (hello)\n") 2)
  (check-equal? (indent-after "(with-handlers ([exn:fail? void])\n") 2))

(test-case "a distinguished argument on its own line is indented by 4"
  (check-equal? (indent-after "(define\n") 4)
  (check-equal? (indent-after "(syntax-case stx\n") 4)
  (check-equal? (indent-after "(syntax-case stx ()\n") 2))

(test-case "a call lines up under its first argument, or one in when it has none on its line"
  (check-equal? (indent-after "(foo bar\n") 5)
  (check-equal? (indent-after "(string-append a\n") 15)
  (check-equal? (indent-after "(foo\n") 1)
  (check-equal? (indent-after "(foo\n bar\n") 1))

(test-case "data, clauses and bindings line up under their first element"
  (check-equal? (indent-after "'(a\n") 2)
  (check-equal? (indent-after "(cond [(a? x) 1]\n") 2)
  (check-equal? (indent-after "(cond\n  [(a? x)\n") 3)
  (check-equal? (indent-after "(let ([a 1]\n") 6)
  (check-equal? (indent-after "((compose f g)\n") 1)
  (check-equal? (indent-after "(list 1\n") 6))

(test-case "brackets in strings, character constants and comments do not count"
  (check-equal? (indent-after "(define (f)\n  \"(((\"\n") 2)
  (check-equal? (indent-after "(define (f) ; (((\n") 2)
  (check-equal? (indent-after "(define c #\\()\n") 0))

(test-case "the search starts at the enclosing top-level form"
  (check-equal? (top-level-start "(a)\n(b\n c)\n" 8) 4)
  (check-equal? (top-level-start "(a)\n" 2) 0))

(test-case "forward and backward over an expression"
  (define s "(f 'x \"s\" (g [h]) #:k)")
  (check-equal? (forward-expression s 0) (string-length s))
  (check-equal? (forward-expression s 2) 5 "a quoted symbol, with its quote")
  (check-equal? (forward-expression s 5) 9 "a string")
  (check-equal? (forward-expression s 9) 17 "a nested form")
  (check-equal? (backward-expression s 17) 10)
  (check-equal? (backward-expression s 5) 3 "the quote comes with the symbol")
  (check-false (forward-expression s 21) "at the closing bracket: nothing after it")
  (check-false (backward-expression s 1) "at the start of the form"))

(test-case "the bracket at the caret and its partner"
  (define s "(f [g \"]\" (h)))")
  (check-equal? (matching-bracket s 0) (cons 0 14) "before an open bracket")
  (check-equal? (matching-bracket s 15) (cons 14 0) "after a close bracket")
  (check-equal? (matching-bracket s 3) (cons 3 13))
  (check-equal? (matching-bracket s 5) #f "not next to a bracket")
  (check-equal? (matching-bracket "(f (g)" 0) (cons 0 #f) "an open bracket never closed")
  (check-equal? (car (matching-bracket "f)" 2)) 1)
  (check-equal? (matching-bracket "\"(\"" 1) #f "a bracket in a string is no bracket"))

(test-case "the enclosing open bracket"
  (check-equal? (enclosing-open "(a (b c) d)" 9) 0)
  (check-equal? (enclosing-open "(a (b c) d)" 5) 3)
  (check-false (enclosing-open "(a) b" 4)))
