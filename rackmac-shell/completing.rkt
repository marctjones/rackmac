#lang racket/base
;; What is offered while a person types in a text: a kind of document says what could stand at the caret.
;;
;;   (register! 'text-completions 'markdown (lambda (view before text position) (cons 12 (list (cons "Prices" "Prices]]")))) #:scope (in-kind 'markdown))
;;
;; It is asked after each letter, on a thread of its own, so it may read a file. before is the text up to the caret, or the end
;; of it; text is all of it, as a rope, and position where the caret is in it. It answers where in before the words start that a choice takes the place of, and the choices, each what the list shows and what is put in.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" element? set-property! signal-peek)
         (only-in "../rally/rally/editor.rkt" completion completions editor-state-text rope-ref-string rope?)
         "../rackmac-kernel/main.rkt" "registry-changes.rkt" "workspace.rkt")
(provide (contract-out [offer-completions! (-> element? view-id? void?)]))     ; in this text view, which shows something of that view's document

(define-registry-kind text-completions
  #:key symbol?
  #:value (-> view-id? string? rope? exact-nonnegative-integer? (or/c #f (cons/c exact-nonnegative-integer? (listof (cons/c string? string?)))))
  #:access '(documents read)
  #:doc "What could be typed at the caret in a kind of document.")

(define longest 400)      ; characters before the caret that are looked at

(define (offer-completions! element view)
  (set-property! element 'completions
                 (lambda (state position)
                   (define text (editor-state-text state))
                   (define start (max 0 (- position longest)))
                   (define before (rope-ref-string text start position))
                   (define w (signal-peek workspace-signal))
                   (define found
                     (for/or ([e (in-list (if (view-record w view) (resolve-every 'text-completions (chain-at w view)) '()))]) ((entry-value e) view before text position)))
                   (and found (pair? (cdr found))
                        (completions (+ start (car found)) (for/list ([c (in-list (cdr found))]) (completion (car c) (cdr c))))))))
