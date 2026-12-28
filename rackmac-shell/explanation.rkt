#lang racket/base
;; Words for the person in a window of their own, for a part that has more to say than the line of messages holds.
(require (only-in "../rally/rally/main.rkt" ask-choice call-soon) (only-in "../rally/rally/element.rkt" menu-label-text)
         "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide show-explanation)

;; offer: a command that has a button too, which runs it where the person was.
(define-command (show-explanation [title string-type] [words string-type] [offer symbol-type #:optional])
  #:title "Show an Explanation" #:help "Shows words in a window, with a button for a command."
  (let* ([view (context-view ctx)]
         [entry (and offer (or (resolve 'command offer (context-scope ctx)) (raise-argument-error 'show-explanation "the name of a command" offer)))]
         [buttons (if entry (list (menu-label-text (command-title (entry-value entry))) "OK") '("OK"))])
    (call-soon (lambda ()
                 (ask-choice #f title buttons (lambda (answer) (when (and entry (eqv? answer 0)) (run-from-window! view offer)))
                             #:detail words #:default (sub1 (length buttons)))))
    (void)))
