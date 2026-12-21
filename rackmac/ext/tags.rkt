#lang racket/base
;; Tags: the Library sidebar's Tags section (#296; the old UI design §2.1 (git history)), as a built-in extension
;; (docs/PLATFORM-DESIGN.md §3, G3, step 3). Every tag in the Library with the number of notes that
;; carry it; choosing one opens its note, or asks which when several carry it.
;;
;; A tag is `#name` in a note's text or `tags:` in its front matter. The Library index finds them
;; (never inside code, matching without regard to case); this extension only reads it, through
;; the Library's door (rackmac/ext/library/api: its library-index-* queries), and shows the result as a 'sidebar panel, which the
;; Library sidebar hosts between Folders and the Outline. Search Library's `tag:name` reads the same
;; index and stays in core.
;;
;; Written as an outside author would: it requires rackmac/api, the Library's door rackmac/ext/library/api
;; (fast path rule 4: the one Library module another extension may require) and Racket's own libraries,
;; and nothing else (tests/tags-ext-test.rkt checks the imports).
(require racket/list racket/string
         "../api.rkt"                         ; an outside extension writes (require rackmac/api)
         "library/api.rkt")                ; ... and (require rackmac/ext/library/api)

(provide tag-rows open-tag! choose-tagged-note empty-tags-text)

(declare-extension! #:name "Tags" #:version "0.1" #:requires-api 1
                    #:doc "The Library's tags, with how many notes carry each, in the sidebar.")

(define empty-tags-text "No tags yet.")

;; One row per tag, by name without regard to case: "#name  3"; the row's data is the tag.
(define (tag-rows)
  (for/list ([t (in-list (sort (library-index-all-tags) string-ci<? #:key car))])
    (panel-row (car t) (list (format "#~a  ~a" (car t) (cdr t))) (car t))))

;; (tag notes) -> the chosen note's path, or #f. A parameter so tests answer it.
(define choose-tagged-note
  (make-parameter
   (lambda (tag notes)
     (pick (format "Notes tagged #~a" tag)
           (for/list ([n (in-list notes)]) (list (index-note-title n) (index-note-path n) (index-note-path n)))
           #:detail-heading "Where"))))

;; Opens the note with this tag; with several, the one chosen.
(define (open-tag! tag)
  (define notes (library-index-notes-with-tag tag))
  (cond
    [(null? notes) (void)]
    [(null? (cdr notes)) (set-current-buffer! (open-file! (index-note-path (car notes))))]
    [else (define p ((choose-tagged-note) tag notes))
          (when p (set-current-buffer! (open-file! p)))]))

(define-panel tags
  #:title "Tags"
  #:place 'sidebar
  #:view (panel-list-view #:rows tag-rows
                          #:empty empty-tags-text
                          #:refresh-on '(library-index-changed))
  #:actions (list (panel-action "Open" (lambda (r) (open-tag! (panel-row-data r))) #:default? #t)))
;; The startup smoke's check of Tags (hardening item 11): the panel's rows come back as a list.
(register-smoke-check! "tags"
  (lambda ()
    (define rows (tag-rows))
    (list (list? rows) (format "the Tags panel lists ~a row~a" (length rows) (if (= 1 (length rows)) "" "s")))))
