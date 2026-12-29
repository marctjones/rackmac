#lang rackmac/part
;; Puts a word in brackets after what is selected. It asks for the word, and Cmd+Shift+J (Ctrl+Shift+J) runs it.

(define-command (add-in-brackets ctx [word string-type #:prompt "What to put in brackets"])
  "Puts a word of yours in brackets after the selected words."
  #:title "Add in Brackets…"
  #:key "Mod+Shift+J"
  #:applies in-text?
  (insert-text! ctx (string-append " (" word ")")))
