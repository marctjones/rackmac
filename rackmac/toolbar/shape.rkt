#lang racket/base
;; What one entry of a `#lang rackmac/toolbar` file is (the old text-first surfaces design §11 (git history),
;; `tfs-toolbar-layout`): (command add) puts a button for the command on the toolbar, (command
;; hide) takes its button off; a third word limits either to one Language. Shared by the grammar
;; (rackmac/settings/grammar.rkt) and the module language (rackmac/toolbar/language.rkt), so
;; `raco make` and Rackmac agree. Nothing is evaluated. An entry's name is (cons command
;; language-or-#f); its value is add or hide.
(provide layout-shape toolbar-lang-line toolbar-entry-line)

(define toolbar-lang-line "#lang rackmac/toolbar")

(define (layout-shape stx)
  (define d (syntax->datum stx))
  (cond
    [(not (and (list? d) (<= 2 (length d) 3)))
     (values #f "a toolbar entry is (command add) or (command hide), with a Language after it if only for one")]
    [(not (symbol? (car d))) (values #f "a toolbar entry starts with a command's name, a plain word")]
    [(not (memq (cadr d) '(add hide))) (values #f "after the command comes add or hide")]
    [(and (= (length d) 3) (not (symbol? (caddr d)))) (values #f "a toolbar entry's Language is a plain word, such as markdown-mode")]
    [else (values (cons (car d) (and (= (length d) 3) (caddr d))) (cadr d))]))

(define (toolbar-entry-line command what language)
  (if language (format "(~a ~a ~a)" command what language) (format "(~a ~a)" command what)))
