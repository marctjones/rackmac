#lang rackmac/part
;; Opening and saving a person's files (docs/REDESIGN.md §3.2). It asks for nothing of its own: each call hands it a grant for the
;; one file, which ends with the call. The window looks afterwards whether the file has what it was to have, and writes it itself
;; when it has not. The copies of unsaved work do not come through here.
(provide start)

(define (start _grants)
  (provide-service! 'files
                    #:open (lambda (file) (file-read file))
                    #:save (lambda (file content) (file-write! file content))))
