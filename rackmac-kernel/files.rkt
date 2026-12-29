#lang racket/base
;; For the program that holds the person's documents: writing a file whole, and which files a part may be handed (docs/KERNEL.md §7.6.2).
(require racket/contract/base "private/places.rkt" "private/whole-file.rkt")
(provide
 (contract-out
  [write-whole-file! (-> path-string? bytes? void?)]     ; raises when it could not, and then the file is as it was
  [may-be-granted? (-> path? boolean?)]                  ; #f for what is Rackmac's own, whatever was approved
  [real-place (-> path? path?)]                          ; a complete path with no link in it. It need not exist; raises for a link to what is not there
  [below? (-> path? path? boolean?)]))                   ; whether the first is the second, or in it, wherever links lead
