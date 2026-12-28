#lang racket/base
;; Tasks in files that are no Markdown notes, such as an outline of another program's (rackmac #1023). A part that brings a kind of text says which tasks one has and
;; how one is changed, under the name of its kind:
;;
;;   (register! 'text-tasks 'org (task-format find change add dates))
;;
;; Rackmac does the rest: it lists such files among the notes in the person's folders, reads them, with what is open and not saved, looks again when one changes,
;; shows the tasks in Today, reminds of what has a time, and writes what the change says. So the part opens no file. It gets the texts of files of its own kinds only, by the grant (notes tasks).
(require racket/contract/base racket/list
         "../rackmac-kernel/main.rkt" "entries.rkt" "file-names.rkt" (only-in "files.rkt" kind-for))
(provide (contract-out
          [task-format-of (-> path? (or/c #f task-format?))]        ; for a file with this name; #f for a Markdown note, and for what no part knows the tasks of
          [task-formats-of (-> (listof path?) (hash/c path? task-format? #:immutable #t))]       ; of those that have one
          [own-format (-> symbol? symbol? any/c)]                   ; what an entry of the first kind says of the second, a kind of document, when the same part brought both; or #f
          [task-endings (-> (listof string?))]                      ; of the names of such files: "org"
          [task-formats (-> any/c)]))                               ; another value when one came, went or was replaced

(define-registry-kind text-tasks
  #:key symbol? #:value task-format? #:role 'task #:access '(notes tasks)
  #:doc "Finds the open tasks in a text of a kind, for Today, and says how one is changed.")

;; Only the part that has the kind may say what is in its files: another could read them by naming the kind.
(define (own-format what kind)
  (define its-kind (registry-lookup 'document-kind kind))
  (define its (registry-lookup what kind))
  (and its its-kind (eq? (entry-owner its) (entry-owner its-kind)) (entry-value its)))
(define (format-for kind) (own-format 'text-tasks kind))
(define (task-formats-of paths) (for*/hash ([p (in-list paths)] [f (in-value (task-format-of p))] #:when f) (values p f)))
(define (task-format-of path)
  (and (not (note-name? (path->string path))) (format-for (document-kind-name (kind-for path)))))
(define (task-endings)
  (remove-duplicates
   (for*/list ([e (in-list (registry-entries 'text-tasks))] #:when (format-for (entry-key e))
               [pattern (in-list (document-kind-files (entry-value (registry-lookup 'document-kind (entry-key e)))))]
               [m (in-value (regexp-match #px"^[*][.]([^*?.]+)$" pattern))] #:when m)
     (string-foldcase (second m)))))
(define (task-formats) (map entry-id (registry-entries 'text-tasks)))
