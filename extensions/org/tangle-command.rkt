#lang rackmac/part
;; Write Code to Files: the files that the blocks of code make (tangling.rkt), in a folder that the person chooses. Rackmac asks for the folder, keeps them in it, and asks before it replaces
;; what it did not write itself. Nothing is run.
(require racket/string rackmac/markdown rackmac/shell rackmac/text "tangling.rkt")
(provide add-tangling!)

;; read-org: the text of a file -> what was read. here, org?: the scope of Org files, and whether a context is of one.
(define (add-tangling! read-org here org?)
  (define (tangle ctx)
    (define-values (files left) (files-in (read-org (rope->string (document-text (context-value ctx)))) (or (note-name ctx) "Untitled")))
    (when (null? files) (error "No block of code in this file says which file it goes into. Add :tangle and a name to its first line, such as #+begin_src python :tangle report.py"))
    (run-named-command 'write-files ctx (map (lambda (f) (apply file-to-make f)) files) (string-join left " and ")))
  (register! 'command 'org-tangle
             (make-command 'org-tangle tangle #:title "Write Code to &Files\u2026" #:repeatable? #f #:applies org?
                           #:help "Writes the blocks of code to the files that :tangle in their first lines names, in a folder that you choose. Nothing is run.")
             #:scope here)
  (register! 'menu-item 'org-tangle (menu-item 'org-tangle 'org-format 55 15) #:scope here))
