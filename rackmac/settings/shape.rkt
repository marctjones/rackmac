#lang racket/base
;; What one entry of a `#lang rackmac/settings` file is: (name value), a plain word and one literal
;; datum, never evaluated ('x is read as x); or (name value language), the value for one Language
;; (`tfs-settings-scopes`), whose name is then (cons name language). Shared by the grammar (rackmac/settings/grammar.rkt)
;; and the module language (rackmac/settings/language.rkt), so `raco make` and the Settings dialog
;; agree; kept on its own so compiling a settings file loads nothing else.
(provide entry-shape settings-lang-line)

(define settings-lang-line "#lang rackmac/settings")

;; (values name value), or (values #f message) for anything that is not an entry.
(define (entry-shape stx)
  (define d (syntax->datum stx))
  (cond
    [(not (and (list? d) (<= 2 (length d) 3)))
     (values #f "a setting is (name value): a name and one value in parentheses")]
    [(not (symbol? (car d))) (values #f "a setting's name comes first, as a plain word")]
    [(and (= (length d) 3) (not (symbol? (caddr d))))
     (values #f "a setting's Language comes after its value, as a plain word such as markdown-mode")]
    [else
     (define v (cadr d))
     (values (if (= (length d) 3) (cons (car d) (caddr d)) (car d))
             (if (and (list? v) (= (length v) 2) (eq? (car v) 'quote)) (cadr v) v))]))
