#lang racket/base
;; A command of the person's own, Fetch It, which puts a file that is elsewhere into the document, and so has a question asked first (docs/TRUST.md, section 17).
(require "only-on-github.rkt" "person.rkt" racket/contract/base racket/file
         "../../approvals.rkt" (only-in "../../own-command.rkt" make-own-command!) (only-in "../../parts.rkt" change-own-files!) (only-in "../../window.rkt" open-shell!))
(provide (contract-out [make-asker! (-> void?)]))     ; on the interface thread

(define (make-asker!)
  (define secret (build-path person "elsewhere.txt"))
  (display-to-file "from elsewhere" secret #:exists 'truncate)
  (define folder (make-own-command! "Fetch It"))
  (define program
    (list "#lang rackmac/part"
          "(define-command (fetch-it ctx) #:title \"Fetch It\" \"Fetches.\""
          (format "  (insert-text! ctx (bytes->string/utf-8 (file-read (granted '(file ~s read))))))" (path->string secret))))
  (change-own-files! folder (lambda () (display-lines-to-file program (build-path folder "main.rkt") #:exists 'truncate)))
  (load-with-approval! folder #:owner (open-shell!)))
