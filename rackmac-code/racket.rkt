#lang racket/base
;; Racket, by the lexer that DrRacket has.
(require racket/string syntax-color/racket-lexer)
(provide racket-spans)

(define forms
  (for/hash ([w (in-list (string-split #<<words
#%module-begin and begin begin0 case case-lambda class class* cond contract-out delay do else export field for for* force if import inherit init init-field interface
lambda λ let let* let*-values let-syntax let-values letrec letrec-values link match match* match-lambda mixin module module* module+ new only-in except-in prefix-in rename-in all-defined-out struct-out
opaque or override parameterize parameterize* private protect-out provide public quasiquote quasisyntax quote rec require send set! set!-values shared struct super super-new syntax syntax-case syntax-id-rules
syntax-parse syntax-parser syntax-rules this unit unless unquote unquote-splicing when with-handlers with-handlers* with-syntax
words
))])
    (values w #t)))
(define (form? word) (or (hash-ref forms word #f) (string-prefix? word "define") (string-prefix? word "for/") (string-prefix? word "for*/") (string-prefix? word "let/")))

(define (racket-spans text)
  ;; a port that counts lines takes a line end of two characters for one
  (define in (open-input-string (string-replace text "\r" " ")))
  (port-count-lines! in)
  (let loop ([spans '()])
    (define-values (lexeme type _paren start end) (racket-lexer in))
    (cond [(eof-object? lexeme) (reverse spans)]
          [else
           (define kind
             (case type
               [(comment sexp-comment) 'comment]
               [(string) 'string]
               [(constant hash-colon-keyword) 'constant]
               [(symbol) (and (string? lexeme) (form? lexeme) 'keyword)]
               [(other) (and (string? lexeme) (string-prefix? lexeme "#lang") 'keyword)]
               [else #f]))
           (loop (if (and kind (< start end)) (cons (list (sub1 start) (sub1 end) kind) spans) spans))])))
