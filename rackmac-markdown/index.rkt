#lang racket/base
;; What a Library index stores about a note (design §6.2, mdlib-index-api #328), extracted in
;; one walk: `index-document` returns the front matter's fields and every heading, link, tag,
;; task and date, each list in document order with document offsets; `document-links` and the
;; rest are accessors over it, for a caller that wants one list.
;;
;; A separate module, `rackmac-markdown/index`, not re-exported by `main.rkt`: the app's
;; `rackmac/headings.rkt` defines its own `document-headings`, and a module that requires both
;; it and the app's `markdown-lib.rkt` (which re-exports all of `main.rkt`) would see the name
;; twice. A consumer opts in, with a prefix where it has its own names.
;;
;; Coverage: paragraphs, headings and table cells at any depth (block quotes, list items), and
;; whatever the parser made inside emphasis, strong, strikethrough, link and image text (a link
;; in an image's description, say; the parser makes no tags, dates or autolink literals inside
;; a link's text). Code spans, code blocks, raw HTML and HTML blocks hold none. Links are `link` nodes of every kind
;; (inline, reference, autolinks, autolink literals) and `wiki-link`s; an image is not a link.
;; Tasks are the list items with a task state; a heading with a keyword (TODO/WAITING/DONE)
;; is a task too, and a caller finds those among the headings by `heading-keyword`. Front
;; matter's fields are as its reader left them: #f with no front matter, else the entries it
;; understood (keys it could not read are skipped, never the whole block); splitting a `tags:` field into tags is the caller's choice. (Design §6.2 calls the
;; document-level function `front-matter-fields`, but that is already the front-matter
;; struct's field accessor, exported by `main.rkt`, so here it is `document-front-matter`.)
(require racket/contract/base "ast.rkt" "inlines.rkt")
(provide (struct-out document-index)
         (contract-out
          [index-document (-> document? document-index?)]
          [document-headings (-> document? (listof heading?))]
          [document-links (-> document? (listof (or/c link? wiki-link?)))]
          [document-images (-> document? (listof image?))]
          [document-tags (-> document? (listof tag?))]
          [document-tasks (-> document? (listof list-item?))]
          [document-dates (-> document? (listof date-ref?))]
          [document-front-matter (-> document? (or/c #f (listof (cons/c string? any/c))))]))

(struct document-index (front-matter headings links images tags tasks dates) #:transparent)

(define (index-document doc)
  (define front #f)
  (define headings '()) (define links '()) (define images '()) (define tags '()) (define tasks '()) (define dates '())
  (define (inlines! xs)
    (for ([x (in-list xs)])
      (cond
        [(tag? x) (set! tags (cons x tags))]
        [(date-ref? x) (set! dates (cons x dates))]
        [(wiki-link? x) (set! links (cons x links))]
        [(link? x) (set! links (cons x links)) (inlines! (link-children x))]
        [(image? x) (set! images (cons x images)) (inlines! (image-children x))]
        [(emph? x) (inlines! (emph-children x))]
        [(strong? x) (inlines! (strong-children x))]
        [(strike? x) (inlines! (strike-children x))]
        [else (void)])))
  (define (blocks! bs)
    (for ([b (in-list bs)])
      (cond
        [(paragraph? b) (inlines! (cell-inlines (paragraph-inlines b)))]
        [(heading? b) (set! headings (cons b headings)) (inlines! (cell-inlines (heading-inlines b)))]
        [(table? b)
         (for* ([row (in-list (cons (table-head b) (table-rows b)))] [c (in-list row)])
           (inlines! (cell-inlines (table-cell-inlines c))))]
        [(block-quote? b) (blocks! (block-quote-children b))]
        [(list-block? b) (blocks! (list-block-children b))]
        [(list-item? b)
         (when (list-item-task b) (set! tasks (cons b tasks)))
         (blocks! (list-item-children b))]
        [(front-matter? b) (unless front (set! front b))]
        [else (void)])))
  (blocks! (document-children doc))
  (document-index (and front (front-matter-fields front))
                  (reverse headings) (reverse links) (reverse images) (reverse tags) (reverse tasks) (reverse dates)))

(define (document-headings doc) (document-index-headings (index-document doc)))
(define (document-links doc) (document-index-links (index-document doc)))
(define (document-images doc) (document-index-images (index-document doc)))
(define (document-tags doc) (document-index-tags (index-document doc)))
(define (document-tasks doc) (document-index-tasks (index-document doc)))
(define (document-dates doc) (document-index-dates (index-document doc)))
(define (document-front-matter doc) (document-index-front-matter (index-document doc)))
