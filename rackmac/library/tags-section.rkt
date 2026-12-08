#lang racket/base
;; The Tags section (#296 tags; docs/UI-DESIGN.md §2.1): every tag in the Library with the number
;; of notes that carry it, in the sidebar. A tag is `#name` in a note's text or `tags:` in its
;; front matter; the index (index.rkt, index-facts.rkt) finds them -- never inside code, matching
;; without regard to case -- and this module turns them into rows for the painted list
;; (ui/outline.rkt) and says what choosing one does: the notes with that tag, to pick one.
;; Search Library (search-ui.rkt) takes the same tag as `tag:name`.
(require racket/list racket/string racket/path
         "index.rkt" "../ui/outline.rkt" "../editor.rkt" "../picker.rkt")
(provide tag-rows tag-row-name choose-tagged-note open-tag! empty-tags-text)

(define empty-tags-text "No tags yet.")

;; One row per tag, by name without regard to case: "#name  3".
(define (tag-rows #:index [idx (current-library-index)])
  (define tags (sort (library-index-all-tags #:index idx) string-ci<? #:key car))
  (if (null? tags)
      (list (empty-outline-row empty-tags-text))
      (for/list ([t (in-list tags)])
        (heading-row 1 (format "#~a  ~a" (car t) (cdr t)) (car t)))))

(define (tag-row-name row) (outline-row-data row))

;; (tag notes) -> the chosen note's path, or #f. A parameter so tests answer it.
(define choose-tagged-note
  (make-parameter
   (lambda (tag notes)
     (pick (format "Notes tagged #~a" tag)
           (for/list ([n (in-list notes)]) (list (index-note-title n) (index-note-path n) (index-note-path n)))
           #:detail-heading "Where"))))

(define (open-tag! tag #:index [idx (current-library-index)])
  (define notes (library-index-notes-with-tag tag #:index idx))
  (cond
    [(null? notes) (void)]
    [(null? (cdr notes)) (set-current-buffer! (open-file! (index-note-path (car notes))))]
    [else (define p ((choose-tagged-note) tag notes))
          (when p (set-current-buffer! (open-file! p)))]))
