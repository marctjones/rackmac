#lang rackmac/part
(require rackmac/days)
(define-command (insert-date ctx)
  "Puts today's date where the caret is."
  #:key "Mod+Alt+Shift+D"
  (insert-text! ctx (today)))
