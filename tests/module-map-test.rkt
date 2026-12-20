#lang racket/base
;; tools/module-map.rkt (docs/DEVELOPMENT.md, "Finding your way in the code"): the map entry, the reverse
;; dependencies and `who-uses`, on rackmac/fuzzy.rkt, a small module that changes rarely.
(require rackunit racket/string racket/list "../tools/module-map.rkt")

(define entry (module-entry "rackmac/fuzzy.rkt"))
(check-true (string-prefix? entry "rackmac/fuzzy.rkt  [shell]"))
(check-true (string-contains? entry "fuzzy-filter*"))          ; provides
(check-true (string-contains? entry "rackmac/picker.rkt"))     ; used by

(check-not-false (member "rackmac/picker.rkt" (dependents-of "rackmac/fuzzy.rkt")))   ; direct
(check-not-false (member "rackmac/ui/palette.rkt" (dependents-of "rackmac/fuzzy.rkt")))   ; through others (picker.rkt)

;; check-syntax: the definition, and a use in another module found from its compiled requires
(define-values (providers hits) (who-uses 'fuzzy-filter* '("rackmac/picker.rkt")))
(check-equal? providers '("rackmac/fuzzy.rkt"))
(check-true (for/or ([h (in-list hits)])
              (and (eq? (car h) 'def) (string-prefix? (cadr h) "rackmac/fuzzy.rkt:"))))
(check-true (for/or ([h (in-list hits)])
              (and (eq? (car h) 'use) (string-prefix? (cadr h) "rackmac/picker.rkt:"))))
