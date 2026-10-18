#lang racket/base
;; Random Docling documents for the property tests (docling-sync-law-test.rkt,
;; docling-edit-law-test.rkt): the shapes Docling's readers write, small enough to read in a
;; failure: plain paragraphs, section headers (sometimes with a paragraph nested under them),
;; inline groups of formatted runs, lists whose items are plain or absorb an inline group, items
;; with provenance (floats written as lexemes) and an `orig` that is not always the `text`, and
;; text with non-ASCII characters. Written the way Python writes them (indent 2, \uXXXX).
(require racket/list racket/string "../rackmac/docling/json.rkt")
(provide random-docling-string random-words)

(define words '("the" "contract" "shall" "be" "governed" "by" "law" "party" "clause" "naïve" "café"
                "—" "§" "日本" "😀" "x" "Agreement" "section" "3.2" "(a)" "shall not"))

(define (pick rng xs) (list-ref xs (random (length xs) rng)))
(define (chance rng n) (zero? (random n rng)))
(define (random-words rng [max-words 6])
  (string-join (for/list ([_ (in-range (add1 (random max-words rng)))]) (pick rng words)) " "))

(define (ref-obj ref) (jobj (list (cons "$ref" ref))))
(define (flt s) (jnum (string->number s) s))

(define (prov-of rng text)
  (if (chance rng 2)
      (list (jobj (list (cons "page_no" 1)
                        (cons "bbox" (jobj (list (cons "l" (flt "72.0")) (cons "t" (flt "700.5")) (cons "r" (flt "300.25"))
                                                 (cons "b" (flt "690.0")) (cons "coord_origin" "BOTTOMLEFT"))))
                        (cons "charspan" (list 0 (string-length text))))))
      '()))

;; texts and groups are built into growing lists; a ref is the item's position.
(define (random-docling-string rng [paragraphs (add1 (random 7 rng))])
  (define texts '())
  (define groups '())
  (define (next-ref kind) (format "#/~a/~a" kind (length (if (equal? kind "texts") texts groups))))
  (define (add-text! make)
    (define ref (next-ref "texts"))
    (set! texts (append texts (list (make ref))))
    ref)
  (define (add-group! make)
    (define ref (next-ref "groups"))
    (set! groups (append groups (list (make ref))))
    ref)
  (define (set-item! ref f)
    (define-values (k i) (apply values (let ([m (regexp-match #rx"^#/([a-z]+)/([0-9]+)$" ref)]) (list (cadr m) (string->number (caddr m))))))
    (define (up xs) (for/list ([x xs] [j (in-naturals)]) (if (= j i) (f x) x)))
    (if (equal? k "texts") (set! texts (up texts)) (set! groups (up groups))))
  (define (formatting rng)
    (jobj (list (cons "bold" (chance rng 4)) (cons "italic" (chance rng 4)) (cons "underline" (chance rng 6))
                (cons "strikethrough" (chance rng 8))
                (cons "script" (if (chance rng 8) (pick rng '("sub" "super")) "baseline")))))
  (define (text-item ref parent label text
                     #:level [level #f] #:marker [marker #f] #:enumerated [enumerated #f] #:fmt? [fmt? #f])
    (jobj (append
           (list (cons "self_ref" ref) (cons "parent" (ref-obj parent)) (cons "children" '())
                 (cons "content_layer" "body") (cons "label" label)
                 (cons "prov" (prov-of rng text))
                 (cons "orig" (if (chance rng 5) (string-append text " ") text))
                 (cons "text" text))
           (if fmt? (list (cons "formatting" (formatting rng))) '())
           (if (and fmt? (chance rng 6)) (list (cons "hyperlink" "https://example.com/a")) '())
           (if level (list (cons "level" level)) '())
           (if enumerated (list (cons "enumerated" enumerated) (cons "marker" marker)) '()))))
  (define (add-child! parent child)
    (set-item! parent (lambda (it) (jset it "children" (append (jref it "children") (list (ref-obj child)))))))
  (define body-children '())
  (define (inline-group! parent n)
    (define g (add-group! (lambda (ref) (jobj (list (cons "self_ref" ref) (cons "parent" (ref-obj parent)) (cons "children" '())
                                                    (cons "content_layer" "body") (cons "name" "group") (cons "label" "inline"))))))
    (for ([_ (in-range n)])
      (define r (add-text! (lambda (ref) (text-item ref g "text" (random-words rng 3) #:fmt? #t))))
      (add-child! g r))
    g)
  (for ([_ (in-range paragraphs)])
    (case (random 5 rng)
      [(0 1) (set! body-children (append body-children (list (add-text! (lambda (ref) (text-item ref "#/body" "text" (random-words rng) #:fmt? (chance rng 2)))))))]
      [(2) (define h (add-text! (lambda (ref) (text-item ref "#/body" "section_header" (random-words rng 3) #:level (add1 (random 3 rng))))))
           (set! body-children (append body-children (list h)))
           (when (chance rng 2)
             (define c (add-text! (lambda (ref) (text-item ref h "text" (random-words rng)))))
             (add-child! h c))]
      [(3) (set! body-children (append body-children (list (inline-group! "#/body" (+ 2 (random 3 rng))))))]
      [else
       (define l (add-group! (lambda (ref) (jobj (list (cons "self_ref" ref) (cons "parent" (ref-obj "#/body")) (cons "children" '())
                                                       (cons "content_layer" "body") (cons "name" "list") (cons "label" "list"))))))
       (set! body-children (append body-children (list l)))
       (define ordered? (chance rng 2))
       (for ([k (in-range (add1 (random 3 rng)))])
         (define absorb? (chance rng 2))
         (define it (add-text! (lambda (ref) (text-item ref l "list_item" (if absorb? "" (random-words rng 4))
                                                         #:enumerated ordered? #:marker (if ordered? (format "~a." (add1 k)) "")))))
         (add-child! l it)
         (when absorb?
           (define g (inline-group! it (+ 2 (random 2 rng))))
           (add-child! it g)))]))
  (define v
    (jobj (list (cons "schema_name" "DoclingDocument") (cons "version" "1.10.0") (cons "name" "generated")
                (cons "furniture" (jobj (list (cons "self_ref" "#/furniture") (cons "children" '()) (cons "content_layer" "furniture")
                                              (cons "name" "_root_") (cons "label" "unspecified"))))
                (cons "body" (jobj (list (cons "self_ref" "#/body") (cons "children" (map ref-obj body-children))
                                         (cons "content_layer" "body") (cons "name" "_root_") (cons "label" "unspecified"))))
                (cons "groups" groups) (cons "texts" texts) (cons "pictures" '()) (cons "tables" '())
                (cons "key_value_items" '()) (cons "form_items" '()) (cons "pages" (jobj '())))))
  (jdoc->string (jdoc v 2 "," ": " #t "")))
