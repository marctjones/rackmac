#lang racket/base
;; The Library for extensions (docs/PLATFORM-DESIGN.md §3, gap G3; findings M1, M2, M6): what
;; rackmac/api exports from the Library index (index.rkt) and New Note (new-note.rkt), with contracts.
;;
;; Read-only. The queries read the app's index (the one enable-library-index! opened at launch);
;; an extension cannot open another index, write to it, or reach SQL. Each answers '() or #f when
;; no index is open or it is being rebuilt, never raises for that, and is cheap enough to call from
;; a panel's rows thunk. Paths go in as path-strings and come out as complete strings, the same keys
;; the hook 'library-index-changed (paths) reports. Dates are "YYYY-MM-DD" strings. `pos` is a
;; 0-based offset into the note's text, `line` is 1-based, `context` the whole source line.
;; index.rkt's header says exactly what each query matches.
;;
;; Results are structs read by their accessors (no constructors are exported):
;;   index-note:    path title name
;;   index-heading: path level text pos line
;;   index-link:    path kind ('wiki 'file 'url) target heading resolved pos line context
;;   index-task:    path kind ('checkbox 'heading) state ('open 'in-progress 'done 'cancelled) keyword text due
;;                  pos line, then the outline grammar's fields (docs/OUTLINE-FORMAT.md; index-facts.rkt's
;;                  task-fact): start on at done created priority id every warn estimate after people tags
;;                  inherited-tags inherited-people workflow section fields mismatch?
;;   index-date:    path date keyword pos line context
;;   index-hit:     path title snippet
;;
;; One write is offered: new-note! creates a note in the Library and opens it (it reaches the index
;; through the file, like any save).
(require racket/contract/base
         (prefix-in i: "index.rkt")
         (only-in "index.rkt" index-note? index-note-path index-note-title index-note-name
                  index-heading? index-heading-path index-heading-level index-heading-text index-heading-pos index-heading-line
                  index-link? index-link-path index-link-kind index-link-target index-link-heading index-link-resolved
                  index-link-pos index-link-line index-link-context
                  index-task? index-task-path index-task-kind index-task-state index-task-keyword index-task-text
                  index-task-due index-task-pos index-task-line
                  index-task-start index-task-on index-task-at index-task-done index-task-created index-task-priority index-task-id
                  index-task-every index-task-warn index-task-estimate index-task-after index-task-people index-task-tags
                  index-task-inherited-tags index-task-inherited-people index-task-workflow index-task-section
                  index-task-fields index-task-mismatch?
                  index-date? index-date-path index-date-date index-date-keyword index-date-pos index-date-line index-date-context
                  index-hit? index-hit-path index-hit-title index-hit-snippet)
         (only-in "folders.rkt" library-folder-paths)
         (only-in "new-note.rkt" new-library-note!))

(define date/c (and/c string? #px"^\\d{4}-\\d{2}-\\d{2}$"))
(define state/c (or/c 'open 'in-progress 'done 'cancelled))
(define field-value/c (or/c string? (listof string?)))
(define counted/c (listof (cons/c string? exact-nonnegative-integer?)))

(provide
 index-note? index-note-path index-note-title index-note-name
 index-heading? index-heading-path index-heading-level index-heading-text index-heading-pos index-heading-line
 index-link? index-link-path index-link-kind index-link-target index-link-heading index-link-resolved
 index-link-pos index-link-line index-link-context
 index-task? index-task-path index-task-kind index-task-state index-task-keyword index-task-text
 index-task-due index-task-pos index-task-line
 index-task-start index-task-on index-task-at index-task-done index-task-created index-task-priority index-task-id
 index-task-every index-task-warn index-task-estimate index-task-after index-task-people index-task-tags
 index-task-inherited-tags index-task-inherited-people index-task-workflow index-task-section
 index-task-fields index-task-mismatch?
 index-date? index-date-path index-date-date index-date-keyword index-date-pos index-date-line index-date-context
 index-hit? index-hit-path index-hit-title index-hit-snippet
 (contract-out
  ;; the Library folders, as the Library setting holds them (complete paths)
  [library-folders (-> (listof string?))]
  ;; the first pass over the Library is done (before it, queries may answer short)
  [library-index-ready? (-> boolean?)]
  ;; files indexed by name only, and why ('cloud-only 'too-large 'binary 'unreadable), by path
  [library-index-skipped (-> (listof (cons/c string? symbol?)))]
  ;; notes: every indexed file, by title; one by path
  [library-index-notes (-> (listof index-note?))]
  [library-index-note (-> path-string? (or/c index-note? #f))]
  ;; a note's facts
  [library-index-headings (-> path-string? (listof index-heading?))]
  [library-index-note-tags (-> path-string? (listof string?))]
  [library-index-note-fields (-> path-string? (listof (cons/c string? field-value/c)))]
  [library-index-note-field (-> path-string? string? (or/c field-value/c #f))]
  [library-index-links (-> path-string? (listof index-link?))]
  [library-index-links-to (-> path-string? (listof index-link?))]
  ;; across the Library
  [library-index-all-tags (-> counted/c)]
  [library-index-notes-with-tag (-> string? (listof index-note?))]
  [library-index-notes-with-field (->* (string?) ((or/c string? #f)) (listof index-note?))]
  [library-index-field-values (-> string? counted/c)]
  [library-index-resolve-wiki (-> string? (listof index-note?))]
  ;; #:tag and #:person match the task's own or inherited ones; #:id its `^id`; #:started-by D keeps
  ;; tasks with no start date or one on or before D
  [library-index-tasks (->* () (#:path (or/c path-string? #f) #:state (or/c state/c (listof state/c) #f)
                                #:due-from (or/c date/c #f) #:due-to (or/c date/c #f) #:due? (or/c boolean? 'any)
                                #:tag (or/c string? #f) #:person (or/c string? #f) #:id (or/c string? #f)
                                #:started-by (or/c date/c #f))
                            (listof index-task?))]
  [library-index-dates (->* () (#:path (or/c path-string? #f) #:from (or/c date/c #f) #:to (or/c date/c #f)
                                #:keyword (or/c string? #f))
                            (listof index-date?))]
  [library-index-search (->* (string?) (#:limit exact-positive-integer? #:open string? #:close string? #:phrase? any/c)
                             (listof index-hit?))]
  [library-index-search-paths (->* (string?) (#:limit exact-positive-integer? #:phrase? any/c) (listof string?))]
  ;; a new note in the Library, opened and made current; #f when there is no Library folder
  [new-note! (->* () (#:text string? #:name (or/c string? #f)) any/c)]))

;; The same queries without #:index: an extension reads the app's index only.
(define (library-folders) (library-folder-paths))
(define (library-index-ready?) (i:library-index-ready?))
(define (library-index-skipped) (i:library-index-skipped))
(define (library-index-notes) (i:library-index-notes))
(define (library-index-note p) (i:library-index-note p))
(define (library-index-headings p) (i:library-index-headings p))
(define (library-index-note-tags p) (i:library-index-note-tags p))
(define (library-index-note-fields p) (i:library-index-note-fields p))
(define (library-index-note-field p key) (i:library-index-note-field p key))
(define (library-index-links p) (i:library-index-links p))
(define (library-index-links-to p) (i:library-index-links-to p))
(define (library-index-all-tags) (i:library-index-all-tags))
(define (library-index-notes-with-tag tag) (i:library-index-notes-with-tag tag))
(define (library-index-notes-with-field key [value #f]) (i:library-index-notes-with-field key value))
(define (library-index-field-values key) (i:library-index-field-values key))
(define (library-index-resolve-wiki target) (i:library-index-resolve-wiki target))
(define (library-index-tasks #:path [p #f] #:state [state #f] #:due-from [from #f] #:due-to [to #f] #:due? [due? 'any]
                             #:tag [tag #f] #:person [person #f] #:id [id #f] #:started-by [started-by #f])
  (i:library-index-tasks #:path p #:state state #:due-from from #:due-to to #:due? due?
                         #:tag tag #:person person #:id id #:started-by started-by))
(define (library-index-dates #:path [p #f] #:from [from #f] #:to [to #f] #:keyword [kw #f])
  (i:library-index-dates #:path p #:from from #:to to #:keyword kw))
(define (library-index-search text #:limit [limit 50] #:open [open "["] #:close [close "]"] #:phrase? [phrase? #f])
  (i:library-index-search text #:limit limit #:open open #:close close #:phrase? phrase?))
(define (library-index-search-paths text #:limit [limit 50] #:phrase? [phrase? #f])
  (i:library-index-search-paths text #:limit limit #:phrase? phrase?))
(define (new-note! #:text [text ""] #:name [name #f]) (new-library-note! #:text text #:name name))
