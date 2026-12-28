#lang racket/base
;; Blanks in a text that is used again (rackmac #1018).
(require rackunit rackcheck racket/string "../blanks.rkt")

(define (with . pairs) (lambda (name) (hash-ref (apply hash pairs) name #f)))

(test-case "each name is one blank, in the order they come"
  (check-equal? (blank-names "Dear {{Client}}, by {{ due  day }}: {{client}} and {{matter}}") '("Client" "due day" "matter"))
  (check-equal? (blank-names "{{}} {{ }} {client} {{a\nb}} {{x}y}}") '())
  (check-equal? (blank-names "") '())
  (check-equal? (blank-names "{{{name}}}") '("name")))
(test-case "a blank is filled wherever it stands, and one without a value stays"
  (check-equal? (fill-blanks "{{Client}} owes {{ client }} {{sum}}." (with "client" "A & B \\1")) "A & B \\1 owes A & B \\1 {{sum}}.")
  (check-equal? (fill-blanks "{{a}}" (with "a" "{{b}}" "b" "no")) "{{b}}" "what is put in is not looked at again")
  (check-equal? (fill-blanks "{{a}}|" (with "a" "")) "|"))
(test-case "a block of code is left as it is"
  (define text "{{a}}\n```mermaid\nx{{a}}\n```\n{{a}}\n~~~\n{{b}}")
  (check-equal? (fill-blanks text (with "a" "1" "b" "2")) "1\n```mermaid\nx{{a}}\n```\n1\n~~~\n{{b}}")
  (check-equal? (blank-names text) '("a")))
(test-case "without values nothing changes, whatever the text is"
  (check-property
   (property ([parts (gen:list (gen:one-of '("{{" "}}" "a" " " "\n" "```" "~~~" "{{x}}" "\r\n" "\u201C")))])
     (define text (string-append* parts))
     (check-equal? (fill-blanks text (lambda (_) #f)) text)
     (check-equal? (fill-blanks text (lambda (_) "{{x}}")) (fill-blanks text (lambda (_) "{{x}}"))))))
(test-case "the places of the blanks are those in the text"
  (define text "a {{B}}\r\n~~~\n{{c}}\n~~~\n{{ d }}")
  (check-equal? (for/list ([p (blank-places text)]) (list (substring text (car p) (cadr p)) (caddr p))) '(("{{B}}" "b") ("{{ d }}" "d"))))
