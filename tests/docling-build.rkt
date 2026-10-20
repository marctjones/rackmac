#lang racket/base
;; Small Docling documents for tests, built from a description: the shapes the ground-truth fixtures
;; lack (text inside a picture, rich table cells, captions in both places converters put them,
;; key-value graphs, pages). Keys are written in docling-core's order, `schema_name` first, so the
;; Language sniffs them.
;;
;; (docling-doc #:texts (list (txt "#/body" "title" "A") ...) #:body '("#/texts/0" ...) ...)
;; Items are given as association lists (key . value), values as jsexpr-like data: strings, numbers,
;; #t/#f, 'null, lists, and nested association lists (an `obj`).
(require racket/string racket/list racket/file racket/class)
(provide (struct-out obj) docling-doc->string ref refs txt grp tbl pic kv cell-at prov-at
         write-docling-file samples-dir sample-path)

(struct obj (fields))                       ; an ordered JSON object: list of (key . value)

(define (ref r) (obj (list (cons "$ref" r))))
(define (refs rs) (map ref rs))

(define (json-string s)
  (string-append "\"" (regexp-replace* #rx"\n" (regexp-replace* #rx"[\"\\\\]" s "\\\\&") "\\\\n") "\""))
(define (->json v [indent 0])
  (define pad (make-string (* 2 (add1 indent)) #\space))
  (define end (make-string (* 2 indent) #\space))
  (cond
    [(obj? v)
     (if (null? (obj-fields v)) "{}"
         (string-append "{\n"
                        (string-join (for/list ([f (in-list (obj-fields v))])
                                       (string-append pad (json-string (car f)) ": " (->json (cdr f) (add1 indent))))
                                     ",\n")
                        "\n" end "}"))]
    [(list? v)
     (if (null? v) "[]"
         (string-append "[\n" (string-join (for/list ([x (in-list v)]) (string-append pad (->json x (add1 indent)))) ",\n")
                        "\n" end "]"))]
    [(string? v) (json-string v)]
    [(eq? v #t) "true"] [(eq? v #f) "false"] [(eq? v 'null) "null"]
    [(exact-integer? v) (number->string v)]
    [(real? v) (number->string (exact->inexact v))]
    [else (error '->json "cannot write ~e" v)]))

(define (prov-at page [l 10] [t 20] [r 200] [b 60])
  (obj `(("page_no" . ,page)
         ("bbox" . ,(obj `(("l" . ,l) ("t" . ,t) ("r" . ,r) ("b" . ,b) ("coord_origin" . "TOPLEFT"))))
         ("charspan" . (0 0)))))

;; A text item: self_ref and children are filled in by `docling-doc`.
(define (txt parent label text #:children [children '()] #:layer [layer "body"] #:prov [prov '()]
             #:level [level #f] #:formatting [fm #f] #:orig [orig text] #:extra [extra '()])
  (list 'texts parent children layer label prov
        (append `(("orig" . ,orig) ("text" . ,text))
                (if fm `(("formatting" . ,(obj fm))) '())
                (if level `(("level" . ,level)) '())
                extra)))
(define (grp parent label name #:children [children '()] #:layer [layer "body"])
  (list 'groups parent children layer label #f `(("name" . ,name))))
(define (cell-at r c text #:end-row [er (add1 r)] #:end-col [ec (add1 c)] #:header [header #f] #:row-header [rh #f] #:ref [cref #f])
  (obj (append `(("row_span" . ,(- er r)) ("col_span" . ,(- ec c))
                 ("start_row_offset_idx" . ,r) ("end_row_offset_idx" . ,er)
                 ("start_col_offset_idx" . ,c) ("end_col_offset_idx" . ,ec)
                 ("text" . ,text) ("column_header" . ,header) ("row_header" . ,rh))
               (if cref `(("ref" . ,(ref cref))) '()))))
(define (tbl parent rows cols cells #:children [children '()] #:captions [captions '()] #:prov [prov '()])
  (list 'tables parent children "body" "table" prov
        `(("captions" . ,(refs captions)) ("references" . ()) ("footnotes" . ())
          ("data" . ,(obj `(("table_cells" . ,cells) ("num_rows" . ,rows) ("num_cols" . ,cols)))))))
(define (pic parent #:children [children '()] #:captions [captions '()] #:prov [prov '()])
  (list 'pictures parent children "body" "picture" prov
        `(("captions" . ,(refs captions)) ("references" . ()) ("footnotes" . ()) ("annotations" . ()))))
;; A key-value region: keys, each with its values: ((key value ...) ...), plus unlinked cells.
(define (kv parent entries #:label [label "key_value_region"] #:loose [loose '()] #:prov [prov '()] #:kind [kind 'key_value_items])
  (define cells '()) (define links '()) (define n 0)
  (define (cell! label text) (set! cells (cons (obj `(("label" . ,label) ("cell_id" . ,n) ("text" . ,text) ("orig" . ,text))) cells))
    (begin0 n (set! n (add1 n))))
  (for ([e (in-list entries)])
    (define k (cell! "key" (car e)))
    (for ([v (in-list (cdr e))])
      (define vi (cell! "value" v))
      (set! links (cons (obj `(("label" . "to_value") ("source_cell_id" . ,k) ("target_cell_id" . ,vi))) links))))
  (for ([t (in-list loose)]) (cell! "value" t))
  (list kind parent '() "body" label prov
        `(("captions" . ()) ("references" . ()) ("footnotes" . ())
          ("graph" . ,(obj `(("cells" . ,(reverse cells)) ("links" . ,(reverse links))))))))

;; The document's JSON. `items` are txt/grp/tbl/pic/kv results in array order per kind (their index in
;; their own array is their reference); `body` the body's children.
(define (docling-doc->string items #:body body #:name [name "test"] #:origin [origin #f] #:pages [pages '()])
  (define arrays (make-hash))
  (for ([it (in-list items)])
    (hash-update! arrays (car it) (lambda (l) (append l (list it))) '()))
  (define (array kind)
    (for/list ([it (in-list (hash-ref arrays kind '()))] [k (in-naturals)])
      (define-values (parent children layer label prov fields) (apply values (cdr it)))
      (obj (append `(("self_ref" . ,(format "#/~a/~a" kind k)) ("parent" . ,(ref parent)) ("children" . ,(refs children))
                     ("content_layer" . ,layer))
                   (if (eq? kind 'groups) `(("name" . ,(cdr (assoc "name" fields))) ("label" . ,label))
                       `(("label" . ,label) ("prov" . ,prov)))
                   (if (eq? kind 'groups) '() fields)))))
  (->json
   (obj `(("schema_name" . "DoclingDocument") ("version" . "1.10.0") ("name" . ,name)
          ,@(if origin `(("origin" . ,(obj `(("mimetype" . ,origin) ("binary_hash" . 1) ("filename" . "x"))))) '())
          ("furniture" . ,(obj '(("self_ref" . "#/furniture") ("children" . ()) ("content_layer" . "furniture")
                                 ("name" . "_root_") ("label" . "unspecified"))))
          ("body" . ,(obj `(("self_ref" . "#/body") ("children" . ,(refs body)) ("content_layer" . "body")
                            ("name" . "_root_") ("label" . "unspecified"))))
          ("groups" . ,(array 'groups)) ("texts" . ,(array 'texts)) ("pictures" . ,(array 'pictures))
          ("tables" . ,(array 'tables)) ("key_value_items" . ,(array 'key_value_items)) ("form_items" . ,(array 'form_items))
          ("pages" . ,(obj (for/list ([p (in-list pages)]) (cons (number->string p) (page-obj p)))))))))

(define (page-obj p)
  (obj `(("size" . ,(obj '(("width" . 612.0) ("height" . 792.0)))) ("page_no" . ,p))))

(define (write-docling-file dir text [name "built"])
  (define p (make-temporary-file (string-append name "~a.json") #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string text o)))
  p)

;; The ten real samples (docs/DOCLING-MODE-DESIGN.md §11.1), when RACKMAC_DOCLING_SAMPLES names their folder.
(define samples-dir (getenv "RACKMAC_DOCLING_SAMPLES"))
(define (sample-path name) (and samples-dir (let ([p (build-path samples-dir name)]) (and (file-exists? p) p))))
