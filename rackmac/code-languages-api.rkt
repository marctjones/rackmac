#lang racket/base
;; Code languages' door for other extensions (fast path §2 rule 4: the only Code languages module another extension
;; may require). It holds the colorer protocol: Publishing's Pollen and Scribble Languages, a person's init.rkt and
;; docs/examples/ini-language.rkt color their files with it (rackmac/api exported these until Code languages' cut).
;; Requiring it also loads the code engine Language (lang-code-engine.rkt: prog-mode, racket-mode), so a Language a
;; dependent defines under prog-mode has its parent.
;; Every name is contracted here, at the door, as rackmac/api contracted them (shared rules: an api.rkt's names are
;; contracted from birth).
(require racket/contract/base
         (prefix-in cc: (only-in "code/colorers.rkt" register-code-colorer! lexer-colorer whole-text-colorer token-type-key))
         (only-in "lang-code-engine.rkt"))
(provide
 (contract-out
  ;; coloring a code Language in the text engine (#584; code/colorers.rkt has the protocol, README.md "Coloring a code
  ;; Language" the guide). make: (path-or-#f) -> colorer, for the Language and its children, gone when the extension
  ;; unloads. A colorer runs on a worker thread over a snapshot of the text: it calls nothing of the app's.
  ;; lexer-colorer takes a lexer of racket-lexer's shape, (port) -> (values lexeme type paren start end), that keeps
  ;; no state from line to line, and classify (lexeme type) -> a key or #f (token-type-key when left out);
  ;; whole-text-colorer takes (string) -> a list of (start end key). The keys: 'comment 'string 'constant 'keyword
  ;; 'error 'heading; any other is no color. A lexer that takes and returns a mode (7 values) is not supported.
  [register-code-colorer! (-> symbol? (procedure-arity-includes/c 1) any)]
  [lexer-colorer (->* ((procedure-arity-includes/c 1)) ((procedure-arity-includes/c 2)) procedure?)]
  [whole-text-colorer (-> (procedure-arity-includes/c 1) procedure?)]
  [token-type-key (-> any/c any/c (or/c symbol? #f))]))

(define (register-code-colorer! mode make) (cc:register-code-colorer! mode make))
(define (lexer-colorer lexer [classify cc:token-type-key]) (cc:lexer-colorer lexer classify))
(define (whole-text-colorer spans-of) (cc:whole-text-colorer spans-of))
(define (token-type-key lexeme type) (cc:token-type-key lexeme type))
