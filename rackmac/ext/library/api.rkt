#lang racket/base
;; The Library's door for other extensions (fast path §2 rule 4: the only Library module another extension
;; may require). It holds what the Library's dependents use and nothing else:
;;   - the Library index and New Note (index-api.rkt, with its contracts): Tags, Matters, and a person's
;;     init.rkt (rackmac/api exported these until the fast path's Library cut);
;;   - the Library folders: `library-folder-paths` (Matters, Publishing's Scribble preview) and
;;     `selected-library-folder` (Templates);
;;   - New Note's checks: `confirm-add-folder-first?` and `sanitize-note-filename` (Templates);
;;   - `wiki-export-text` (Export: a note's [[links]] as plain text, for a Word file).
;; Recents' and wiki links' names are not here: Markdown reaches them through core registries
;; (ENGINE-CUT), so Markdown does not depend on the Library.
;; Every name is contracted here, at the door (shared rules: an api.rkt's names are contracted from birth).
(require racket/contract/base
         "index-api.rkt"
         (only-in "folders.rkt" library-folder-paths selected-library-folder)
         (only-in "new-note.rkt" confirm-add-folder-first? sanitize-note-filename)
         (only-in "wiki.rkt" wiki-export-text))
(provide (all-from-out "index-api.rkt")
         (contract-out
          ;; the `library-folders` setting: the folders in order
          [library-folder-paths (-> (listof string?))]
          ;; where a new note goes: the folder chosen in the sidebar, else the first Library folder, else #f
          [selected-library-folder (-> (or/c path-string? #f))]
          ;; a parameter holding the "Add a Library folder first?" question; a test parameterizes the answer
          [confirm-add-folder-first? (parameter/c (-> any/c))]
          ;; a title made safe as a file name, or #f when nothing is left of it
          [sanitize-note-filename (-> string? (or/c string? #f))]
          ;; a note's text with its [[links]] written for export
          [wiki-export-text (->* (string? (or/c path-string? #f)) (#:index any/c) string?)]))
