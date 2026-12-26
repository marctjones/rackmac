#lang racket/base
;; Settings as data (docs/KERNEL.md §8.4): what a setting is, and one line of what the person has set. The file and its text are
;; the settings part's (docs/REDESIGN.md §3.12).
(require racket/match "scope.rkt")
(provide (struct-out setting-spec) make-setting-spec (struct-out setting-line) datum->scope)

(struct setting-spec (name contract default doc scopes) #:transparent)
(define (make-setting-spec name contract default #:doc doc #:scopes [scopes scope-levels])
  (setting-spec name contract default doc scopes))

;; value: any. scope: where the line applies. line: its number in the file.
(struct setting-line (name value scope line) #:transparent)

;; A scope as the file has it; #f for everywhere. One document cannot be named: its number does not outlive the session.
(define (datum->scope d)
  (match d
    [#f everywhere]
    [(list 'folder (? string? folder)) (in-folder folder)]
    [(list 'folder (? string? folder) (? symbol? kind)) (in-folder folder #:kind kind)]
    [(list 'region (? symbol? name)) (in-region name)]
    [(list 'region (? symbol? name) (? symbol? kind)) (in-region name #:kind kind)]
    [(list 'mode (? symbol? name)) (in-mode name)]
    [(list 'mode (? symbol? name) (? symbol? kind)) (in-mode name #:kind kind)]
    [(list 'kind (? symbol? name)) (in-kind name)]
    [_ (error 'settings "not a scope: ~s" d)]))
