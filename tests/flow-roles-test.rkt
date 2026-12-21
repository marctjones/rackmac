#lang racket/base
;; rackmac-flow's paragraph roles are roles of the document style sheet (rackmac#730): the model may not
;; require rackmac/doc-style.rkt (tests/format-layering-test.rkt), so it names the roles itself, and this
;; test keeps the two lists in step. A role the model gains must get a style, or the editor could not
;; draw it.
(require rackunit "../rackmac/doc-style.rkt" "../rackmac-flow/main.rkt")

(test-case "every flow role has an entry in the style sheet"
  (define styled (map doc-style-role (document-styles)))
  (for ([r (in-list flow-roles)])
    (check-not-false (memq r styled) (format "~a is a flow role with no document style" r))))

(test-case "every heading level the style sheet has is a flow role"
  (for ([n (in-range 1 7)])
    (check-not-false (memq (string->symbol (format "heading-~a" n)) flow-roles))
    (check-equal? (heading-level (string->symbol (format "heading-~a" n))) n)))
