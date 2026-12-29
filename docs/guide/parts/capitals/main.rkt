#lang rackmac/part
;; Your command. Change it, then choose Tools > Load This Part. While it is on, Tools > Run This Definition puts a change to use at once.

(define-command (capitals ctx)
  "Puts the selected words in capitals."
  #:title "Capitals"
  (replace-selection! ctx (string-upcase (selected-text ctx))))
