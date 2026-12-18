#lang racket/base
;; Token keys for syntax coloring. The old editor's highlighters are gone:
;; the text engine colors through its colorers (text-engine/code-colorers.rkt, lang-code-engine.rkt),
;; and `racket-token-key` is the key Racket's lexer gives each token there.
;;
;; `apply-highlight-spans!` and `highlight-markdown!` stay as no-ops only while lang-scribble.rkt,
;; lang-pollen.rkt and md-view.rkt, which still call them, are emptied (U removes them).
(provide apply-highlight-spans! highlight-markdown! racket-token-key)

(define (apply-highlight-spans! t spans) (void))
(define (highlight-markdown! t) (void))

(define racket-forms
  (for/hash ([s '("define" "define-values" "define-syntax" "define-syntax-rule" "lambda" "λ" "let" "let*"
                  "letrec" "let-values" "if" "cond" "case" "when" "unless" "begin" "set!" "and" "or"
                  "require" "provide" "struct" "class" "module" "for" "for/list" "for/fold" "for*"
                  "match" "with-handlers" "parameterize" "quote" "quasiquote" "define-command"
                  "define-mode" "else")])
    (values s #t)))

;; The key racket-lexer's token gets, for the engine's coloring worker (lang-code-engine.rkt's
;; colorer for racket-mode).
(define (racket-token-key lexeme type)
  (case type
    [(comment sexp-comment) 'comment]
    [(string) 'string]
    [(constant hash-colon-keyword) 'constant]
    [(error) 'error]
    [(symbol) (and (string? lexeme) (hash-ref racket-forms lexeme #f) 'keyword)]
    [else #f]))
