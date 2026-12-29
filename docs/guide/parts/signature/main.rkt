#lang rackmac/part
;; Puts the text of ~/Documents/signature.txt where the caret is. The file is the only one this part can read.

(define-command (insert-signature ctx)
  "Puts your signature where the caret is."
  #:applies in-text?
  (define signature-file (granted '(file "~/Documents/signature.txt" read)))
  (insert-text! ctx (bytes->string/utf-8 (file-read signature-file))))
