#lang racket/base
;; What a key types in a text of some kind, where that is more than the key: Return and Tab in a program.
;;
;;   (register! 'typing-key 'enter (lambda (record context) transaction-or-#f) #:scope (in-kind 'code))
;;
;; The text view does it at once, as it does with a letter, so that what is typed after it comes after it; a command would come later. So it has to be quick.
;; key: as Rally writes one, such as 'tab or '(shift tab). With #f the key does what it does without this. In a text that is only read none of them counts.
(require racket/contract/base racket/list "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide typing-key-kind (contract-out [typing-keys-for (-> workspace? view-id? list?)]))      ; (key . procedure) each
(define-registry-kind typing-key
  #:key (lambda (k) (or (symbol? k) (and (pair? k) (list? k)))) #:value (procedure-arity-includes/c 2) #:combine 'all #:access '(documents read)
  #:doc "What a key types in a text of a kind, such as Return in a program, which begins the next line where this one begins.")
(define (typing-keys-for w view)
  (for/list ([e (in-list (remove-duplicates (resolve-every 'typing-key (scope-chain w (current-registry) view)) equal? #:key entry-key))]) (cons (entry-key e) (entry-value e))))
