#lang racket/base
;; A Docling document (docling-core's DoclingDocument, schema 1.x) read through the lossless
;; JSON of docling/json.rkt, and walked in reading order into the blocks the Docling view shows
;; (docs/DOCLING-MODE-DESIGN.md). Only what Docling itself says is used: labels, levels, list
;; markers as stored, the five formatting flags, links, content layers, table cells, picture
;; data and comments; nothing is inferred. Pure (no GUI).
;;
;; Reading order is the body tree: `body`'s children in order, each item's children after it.
;; Groups are structure, not blocks: a list's items are one level deeper, an inline group is
;; one paragraph whose runs are its children (Docling's serializers join them with a space),
;; other groups (sections, chapters, slides, sheets) just contain. Comments are not blocks:
;; a commented item's `comments` point at notes-layer items, and the block carries them.
(require racket/list racket/string "json.rkt")
(provide (struct-out block) (struct-out run) (struct-out cell) (struct-out comment)
         docling-document? docling-version docling-blocks docling-item docling-layers
         parse-comment-text format-comment-text author-initials seconds->comment-time new-comment-ref? picture-text? float-captions graph-entries)

;; kind: 'text, 'table, 'picture or 'other (key-value and form items, shown, not modeled).
;; label: Docling's own label ("title", "section_header", "list_item", "caption", ...).
;; layer: "body", "furniture", "background" or "invisible". depth: list nesting (0 outside).
;; page: the first provenance page number, or #f. level: a heading's level. marker/enumerated:
;; a list item's marker as stored. runs: for text. cells/rows/cols: for a table. image: a
;; picture's image URI (often a data: URI), or #f; image-size: its (width . height) as the
;; document records it, or #f. comments: the comments on this item.
(struct block (kind label ref layer depth page level marker enumerated runs cells rows cols image image-size comments)
  #:transparent)
;; One piece of a paragraph: its text, Docling's formatting flags, its link and its item.
(struct run (text bold italic underline strike script link ref) #:transparent)
;; A table cell, by its grid offsets (end exclusive, as Docling stores them).
(struct cell (row col end-row end-col text column-header row-header) #:transparent)
;; A comment, split out of Docling's "[author: Name (JR), time: ...]: text" convention.
(struct comment (author initials time text ref) #:transparent)

(define (docling-document? d)
  (and (jdoc? d) (jobj? (jdoc-value d))
       (equal? (jref (jdoc-value d) "schema_name") "DoclingDocument")))

(define (docling-version d) (jref (jdoc-value d) "version"))

;; The item a "#/texts/3"-style reference names, or #f.
(define (docling-item d ref)
  (define m (and (string? ref) (regexp-match #rx"^#/([a-z_]+)(?:/([0-9]+))?$" ref)))
  (and m
       (let ([v (jref (jdoc-value d) (cadr m))])
         (cond
           [(not (caddr m)) (and (jobj? v) v)]
           [(list? v) (let ([k (string->number (caddr m))]) (and (< k (length v)) (list-ref v k)))]
           [else #f]))))

(define (ref-of x) (and (jobj? x) (jref x "$ref")))
(define (children-of it) (filter values (map ref-of (jref it "children" '()))))
(define (layer-of it) (jref it "content_layer" "body"))
(define (label-of it) (jref it "label" ""))
(define (group-ref? ref) (regexp-match? #rx"^#/groups/" ref))
(define (page-of it)
  (define p (jref* it "prov" 0 "page_no"))
  (and p (jnumber p)))

;; Which content layers occur in the document (for the view's toggles).
(define (docling-layers d)
  (define v (jdoc-value d))
  (remove-duplicates
   (for*/list ([k (in-list '("texts" "groups" "tables" "pictures" "key_value_items" "form_items"))]
               [it (in-list (jref v k '()))])
     (layer-of it))))

;; ---- runs and comments --------------------------------------------------------------------

(define (flag fm key) (eq? (jref fm key #f) #t))

(define (item-run d ref)
  (define it (docling-item d ref))
  (define fm (and it (jref it "formatting" #f)))
  (define fm* (if (jobj? fm) fm (jobj '())))
  (define link (and it (jref it "hyperlink" #f)))
  (run (if it (jref it "text" "") "")
       (flag fm* "bold") (flag fm* "italic") (flag fm* "underline") (flag fm* "strikethrough")
       (let ([s (jref fm* "script" "baseline")]) (if (member s '("sub" "super")) (string->symbol s) 'baseline))
       (and (string? link) link)
       ref))

;; Docling's Word reader writes a comment's author and time into its text:
;; "[author: John Reviewer (JR), time: 2026-01-04T05:48:07.000+00:00]: text", either part
;; optional. Returns (values author initials time text); text alone when there is no prefix.
(define comment-rx
  #px"^\\[(?:author: (.*?)(?: \\(([^()]*)\\))?)?(?:, )?(?:time: ([^\\]]*))?\\]: (.*)$")
(define (parse-comment-text s)
  (define m (regexp-match comment-rx s))
  (if (and m (or (cadr m) (cadddr m)))
      (values (cadr m) (caddr m) (cadddr m) (list-ref m 4))
      (values #f #f #f s)))

;; The inverse: what a comment's item says. Either part of the prefix may be missing, and with
;; neither the text stands alone, as `parse-comment-text` reads it.
(define (format-comment-text author initials time text)
  (define who (and author (not (string=? author ""))
                   (if (and initials (not (string=? initials ""))) (format "author: ~a (~a)" author initials) (format "author: ~a" author))))
  (define at (and time (not (string=? time "")) (format "time: ~a" time)))
  (define parts (filter values (list who at)))
  (if (null? parts) text (format "[~a]: ~a" (string-join parts ", ") text)))

;; "Marc Jones" -> "MJ".
(define (author-initials name)
  (list->string (for/list ([w (in-list (string-split name))] #:when (char-alphabetic? (string-ref w 0)))
                  (char-upcase (string-ref w 0)))))

;; Seconds since the epoch -> "2026-01-04T05:48:07.000+00:00", the form Docling's Word reader writes.
(define (seconds->comment-time secs)
  (define d (seconds->date secs #f))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (format "~a-~a-~aT~a:~a:~a.000+00:00" (date-year d) (two (date-month d)) (two (date-day d))
          (two (date-hour d)) (two (date-minute d)) (two (date-second d))))

;; A comment made here has a reference of its own that is not a `#/…` one, until it is saved.
(define (new-comment-ref? ref) (and (string? ref) (regexp-match? #rx"^new:comment:" ref)))

;; A comment reference names a comment_section group (its texts are the comment) or a text.
(define (item-comments d it)
  (for*/list ([c (in-list (jref it "comments" '()))]
              [ref (in-value (ref-of c))]
              #:when ref
              [text-ref (in-list (if (group-ref? ref)
                                     (let ([g (docling-item d ref)]) (if g (children-of g) '()))
                                     (list ref)))]
              [t (in-value (docling-item d text-ref))]
              #:when t)
    (define-values (author initials time text) (parse-comment-text (jref t "text" "")))
    (comment author initials time text text-ref)))

;; ---- tables -------------------------------------------------------------------------------

(define (table-cells data)
  (for/list ([c (in-list (jref data "table_cells" '()))])
    (define (n k [default 0]) (or (jnumber (jref c k #f)) default))
    (define row (n "start_row_offset_idx"))
    (define col (n "start_col_offset_idx"))
    (cell row col
          (n "end_row_offset_idx" (add1 row)) (n "end_col_offset_idx" (add1 col))
          (jref c "text" "")
          (eq? (jref c "column_header" #f) #t) (eq? (jref c "row_header" #f) #t))))

;; ---- key-value and form graphs ------------------------------------------------------------------

;; A key-value region's or form's `graph` as a list: each key cell, in order, with the texts of the cells
;; its links reach (`to_value` from it, `to_key` to it), and the cells no link reaches. Returns
;; (values entries loose), entries as (cons key-text value-texts); #f entries when there is no graph.
(define (graph-entries it)
  (define g (and (jobj? it) (jref it "graph" #f)))
  (cond
    [(not (jobj? g)) (values #f '())]
    [else
     (define cells (let ([c (jref g "cells" '())]) (if (list? c) c '())))
     (define links (let ([l (jref g "links" '())]) (if (list? l) l '())))
     (define (id c) (jnumber (jref c "cell_id" #f)))
     (define by-id (for/hash ([c (in-list cells)] #:when (id c)) (values (id c) c)))
     (define (text-of i) (let ([c (hash-ref by-id i #f)]) (if c (jref c "text" "") "")))
     (define values-of (make-hash))
     (define reached (make-hash))
     (for ([l (in-list links)])
       (define from (jnumber (jref l "source_cell_id" #f)))
       (define to (jnumber (jref l "target_cell_id" #f)))
       (define-values (k v) (case (jref l "label" "") [("to_value") (values from to)] [("to_key") (values to from)] [else (values #f #f)]))
       (when (and k v)
         (hash-update! values-of k (lambda (vs) (cons v vs)) '())
         (hash-set! reached k #t) (hash-set! reached v #t)))
     (define keys (for/list ([c (in-list cells)] #:when (equal? (jref c "label" "") "key")) (id c)))
     (values (for/list ([k (in-list keys)]) (cons (text-of k) (map text-of (reverse (hash-ref values-of k '())))))
             (for/list ([c (in-list cells)] #:unless (or (equal? (jref c "label" "") "key") (hash-ref reached (id c) #f)))
               (jref c "text" "")))]))

;; ---- floats: captions, rich cells, text inside pictures ----------------------------------------

(define (refs-of xs) (filter values (map ref-of xs)))

;; The caption items a table or picture names, in order.
(define (float-captions it) (refs-of (jref it "captions" '())))

;; A float's children that are its captions, footnotes or references: content of their own, not part
;; of the picture or table.
(define (float-own-parts it)
  (append (float-captions it) (refs-of (jref it "footnotes" '())) (refs-of (jref it "references" '()))))

;; The groups a table's rich cells name (`table_cells[].ref`): the Word and XBRL readers put them under
;; the table, and the grid already shows their text.
(define (rich-cell-refs it)
  (filter values (for/list ([c (in-list (or (jref* it "data" "table_cells") '()))]) (ref-of (jref c "ref" #f)))))

;; Whether the item `ref` is text a converter found inside a picture (a chart's labels, a scanned
;; figure's words): a descendant of a picture that is not one of its captions, footnotes or references.
(define (picture-text? d ref)
  (let loop ([ref ref] [n 0])
    (define it (docling-item d ref))
    (define parent (and it (ref-of (jref it "parent" #f))))
    (cond
      [(or (not parent) (> n 64)) #f]
      [(regexp-match? #rx"^#/pictures/" parent)
       (or (not (member ref (float-own-parts (docling-item d parent)))) (loop parent (add1 n)))]
      [else (loop parent (add1 n))])))

;; ---- the walk -----------------------------------------------------------------------------

;; Blocks in reading order. Furniture (page headers and footers) and background items are
;; included when `furniture?`, invisible ones when `invisible?`, text found inside pictures when
;; `picture-text?`; the notes layer never is (it holds comments, which ride on the items they
;; annotate). A table's rich cells are never blocks: the grid shows them (table_cells[].ref).
(define (docling-blocks d #:furniture? [furniture? #t] #:invisible? [invisible? #f] #:picture-text? [picture-text? #t])
  (define seen (make-hash))
  (define (shown? it)
    (case (layer-of it)
      [("notes") #f]
      [("furniture" "background") furniture?]
      [("invisible") invisible?]
      [else #t]))
  (define (text-block it ref depth runs)
    (define label (label-of it))
    (block 'text label ref (layer-of it) depth (page-of it)
           (and (equal? label "section_header") (or (jnumber (jref it "level" #f)) 1))
           (and (equal? label "list_item") (jref it "marker" ""))
           (and (equal? label "list_item") (eq? (jref it "enumerated" #f) #t))
           runs #f #f #f #f #f (item-comments d it)))
  ;; An inline group's runs (its text children, in order) and every ref it covers.
  (define (inline-runs g)
    (for/list ([r (in-list (children-of g))]
               #:when (regexp-match? #rx"^#/texts/" r))
      (hash-set! seen r #t)
      (item-run d r)))
  (define (walk ref depth)
    (cond
      [(hash-ref seen ref #f) '()]
      [else
       (hash-set! seen ref #t)
       (define it (docling-item d ref))
       (cond
         [(not it) '()]
         [(not (shown? it)) '()]
         [(group-ref? ref)
          (define label (label-of it))
          (cond
            [(member label '("list" "ordered_list"))
             (append-map (lambda (c) (walk c (add1 depth))) (children-of it))]
            [(equal? label "inline")
             (list (struct-copy block (text-block it ref depth (inline-runs it)) [label "text"]
                                [comments (append* (item-comments d it)
                                                   (for/list ([c (in-list (children-of it))])
                                                     (let ([t (docling-item d c)]) (if t (item-comments d t) '()))))]))]
            [(equal? label "comment_section") '()]
            [else (append-map (lambda (c) (walk c depth)) (children-of it))])]
         [(regexp-match? #rx"^#/texts/" ref)
          (define kids (children-of it))
          ;; A list item (or any text) with no text of its own whose first child is an inline
          ;; group: the group is its content (Docling's Word reader writes list items that way).
          (define absorbed
            (and (equal? (jref it "text" "") "") (pair? kids) (group-ref? (car kids))
                 (let ([g (docling-item d (car kids))])
                   (and g (equal? (label-of g) "inline") (car kids)))))
          (define runs
            (if absorbed
                (begin0 (inline-runs (docling-item d absorbed)) (hash-set! seen absorbed #t))
                (list (item-run d ref))))
          (cons (text-block it ref depth runs)
                (append-map (lambda (c) (walk c depth)) (if absorbed (cdr kids) kids)))]
         [(regexp-match? #rx"^#/tables/" ref)
          (define data (jref it "data" (jobj '())))
          (define rich (rich-cell-refs it))
          (cons (block 'table (label-of it) ref (layer-of it) depth (page-of it) #f #f #f '()
                       (table-cells data)
                       (or (jnumber (jref data "num_rows" #f)) 0) (or (jnumber (jref data "num_cols" #f)) 0)
                       #f #f (item-comments d it))
                (append-map (lambda (c) (walk c depth))
                            (filter (lambda (c) (not (member c rich))) (children-of it))))]
         [(regexp-match? #rx"^#/pictures/" ref)
          (define uri (jref* it "image" "uri"))
          (define w (jnumber (jref* it "image" "size" "width")))
          (define h (jnumber (jref* it "image" "size" "height")))
          (define own (float-own-parts it))
          (cons (block 'picture (label-of it) ref (layer-of it) depth (page-of it) #f #f #f '() #f #f #f
                       (and (string? uri) uri) (and w h (cons w h)) (item-comments d it))
                (append-map (lambda (c) (walk c depth))
                            (filter (lambda (c) (or picture-text? (member c own))) (children-of it))))]
         [else
          (cons (block 'other (label-of it) ref (layer-of it) depth (page-of it) #f #f #f '() #f #f #f #f #f
                       (item-comments d it))
                (append-map (lambda (c) (walk c depth)) (children-of it)))])]))
  (define body (jref (jdoc-value d) "body"))
  (if body (append-map (lambda (c) (walk c 0)) (children-of body)) '()))
