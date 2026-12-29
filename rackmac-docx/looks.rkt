#lang racket/base
;; What a document's styles and lists make of a paragraph, as the properties of text.rkt, for an editor's commands; and the numbers of its
;; lists after an edit. All of it comes from the definitions in the file, and from reading a made-up paragraph the way any is read, so
;; that it cannot say anything else than the reader does.
;;
;; A document may lack what a command needs: many files have no style for a heading, or no list. Then the ones here are used, under names that
;; are the same each time: a list that the file has not is named "bullets" or "numbers-1", "numbers-2" and so on, in 'word-number. They
;; are put in the file when it is saved (with-definitions).
(require racket/contract/base racket/list racket/string
         "format.rkt" "model.rkt" "numbering.rkt" "ops.rkt" "package.rkt" "styles.rkt" "text.rkt" "xml.rkt")
(define properties/c (listof (cons/c any/c any/c)))
(provide (contract-out
          ;; The document without its content: enough for what is below, and small enough to be kept.
          [docx-definitions (-> docx? docx?)]
          ;; (list id name level of-break of-letters) for each paragraph style, plain data that cannot change, as text.rkt gives. id: as in 'word-style. The first one is what a paragraph has
          ;; that names none.
          [docx-style-looks (-> docx? (listof (list/c (or/c #f string?) string? (or/c #f exact-positive-integer?) properties/c properties/c)))]
          ;; What the break of an item says, at a level from 0.
          [docx-list-look (-> docx? string? (integer-in 0 8) properties/c)]
          [docx-list-kind (-> docx? string? (integer-in 0 8) (or/c 'bullet 'number 'other))]
          ;; A bulleted list of the document's own, or "bullets".
          [docx-bullets (-> docx? string?)]
          ;; The labels of numbered paragraphs, given in order as (list list-id level).
          [docx-labels (-> docx? (listof (list/c string? (integer-in 0 8))) (listof string?))]
          ;; The document with these styles, a name and the w:style each, where it has none of the name; and their ids.
          [with-named-styles (-> docx? (listof (list/c string? x?)) (values docx? (listof string?)))]
          ;; The document with the styles and lists that are named here and it has not, and list name -> its number in the document.
          [with-definitions (-> docx? (listof string?) (listof string?) (values docx? (hash/c string? string?)))]))

(define (docx-definitions d)
  (define (needed? part) (not (or (equal? (part-name part) (docx-main d)) (regexp-match? #rx"/(media|embeddings|fonts)/|/(comments|footnotes|endnotes)[^/]*$" (part-name part)))))
  (docx (pkg (filter needed? (pkg-parts (docx-pkg d)))) (docx-main d) (docx-xdoc* d) '() '() '()))
;; Of the main part only its first element, as nothing else of it is asked for.
(define (docx-xdoc* d) (let ([xd (docx-xdoc d)]) (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd) [kids '()])])))

(define (item name value) (x name (list (cons 'w:val value)) '()))

;; ---- styles -----------------------------------------------------------------------------------------

(define styles-type "http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles")
(define styles-content-type "application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml")

;; id, name, level, half points, space before in twips
(define own-styles '(("Title" "Title" #f 56 0) ("Heading1" "heading 1" 0 32 240) ("Heading2" "heading 2" 1 26 160) ("Heading3" "heading 3" 2 24 160)
                     ("Heading4" "heading 4" 3 22 120) ("Heading5" "heading 5" 4 21 120) ("Heading6" "heading 6" 5 20 120)))
(define (style-element s normal)
  (define-values (id name level size before) (apply values s))
  (define halves (number->string size))
  (x 'w:style (list '(w:type . "paragraph") (cons 'w:styleId id))
     (append (list (item 'w:name name))
             (if normal (list (item 'w:basedOn normal) (item 'w:next normal)) '())
             (list (x 'w:qFormat '() '())
                   (x 'w:pPr '() (append (list (x 'w:keepNext '() '()) (x 'w:keepLines '() '())
                                               (x 'w:spacing (list (cons 'w:before (number->string before)) '(w:after . "80")) '()))
                                         (if level (list (item 'w:outlineLvl (number->string level))) '())))
                   (x 'w:rPr '() (list (x 'w:b '() '()) (x 'w:bCs '() '()) (item 'w:sz halves) (item 'w:szCs halves)))))))

(define (paragraph-styles d)
  (define table (styles-table (parse-styles (part-root d "styles"))))
  (filter (lambda (s) (equal? (style-type s) "paragraph")) (sort (hash-values table) string<? #:key (lambda (s) (or (style-id s) "")))))
(define (missing-styles d)
  (define its (paragraph-styles d))
  (filter (lambda (own) (not (for/or ([s (in-list its)]) (or (equal? (style-id s) (first own)) (string-ci=? (or (style-name s) "") (second own))))))
          own-styles))
(define (with-styles d wanted)
  (define new (filter (lambda (own) (member (first own) wanted)) (missing-styles d)))
  (cond
    [(null? new) d]
    [else
     (define normal (styles-default-para (parse-styles (part-root d "styles"))))
     (define elements (for/list ([s (in-list new)]) (style-element s normal)))
     (define-values (name xd) (definitions-part d styles-type "styles.xml" 'w:styles))
     (define root (xdoc-root xd))
     (struct-copy docx d [pkg (package-with-part (docx-pkg d) (docx-main d) name (struct-copy xdoc xd [root (struct-copy x root [kids (append (x-kids root) elements)])])
                                                 styles-type styles-content-type)])]))
;; Of styles that are given as (name element) each, those that the document has none of this name for are put in it. -> the document, and the id of each, in order.
(define (with-named-styles d wanted)
  (define have (parse-styles (part-root d "styles")))
  (define its (hash-values (styles-table have)))
  ;; a new paragraph style has what the document's usual one has, such as its font
  (define (on-usual e)
    (define usual (and (equal? (x-attr e 'w:type) "paragraph") (not (x-kid e 'w:basedOn)) (styles-default-para have)))
    (if usual
        (struct-copy x e [kids (append* (for/list ([k (in-list (x-kids e))]) (if (and (x? k) (eq? (x-name k) 'w:name)) (list k (x 'w:basedOn (list (cons 'w:val usual)) '())) (list k))))])
        e))
  (define (id-of name) (for/or ([s (in-list its)]) (and (string-ci=? (or (style-name s) "") name) (style-id s))))
  (define new (filter (lambda (w) (not (id-of (first w)))) wanted))
  (define-values (name xd) (definitions-part d styles-type "styles.xml" 'w:styles))
  (define root (xdoc-root xd))
  (values (if (null? new)
              d
              (struct-copy docx d [pkg (package-with-part (docx-pkg d) (docx-main d) name (struct-copy xdoc xd [root (struct-copy x root [kids (append (x-kids root) (map on-usual (map second new)))])])
                                                          styles-type styles-content-type)]))
          (for/list ([w (in-list wanted)]) (or (id-of (first w)) (x-attr (second w) 'w:styleId)))))

;; The part that the document has for this, or an empty one: its name and its content.
(define (definitions-part d type file element)
  (define r (for/first ([r (in-list (part-rels (docx-pkg d) (docx-main d)))] #:when (equal? (rel-type r) type)) r))
  (define name (if r (resolve-target (docx-main d) (rel-target r)) (string-append (cadr (regexp-match #rx"^(.*/|)[^/]*$" (docx-main d))) file)))
  (values name
          (or (package-xdoc (docx-pkg d) name)
              (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"" "\r\n" '() (x element (list (cons 'xmlns:w wml-ns)) '()) '()))))

(define (docx-style-looks d0)
  (define d (with-styles d0 (map first own-styles)))
  (define default (styles-default-para (parse-styles (part-root d "styles"))))
  (define its (filter (lambda (s) (not (equal? (style-id s) default))) (paragraph-styles d)))
  (define looks (paragraph-looks d (cons #f (for/list ([s (in-list its)]) (x 'w:pPr '() (list (item 'w:pStyle (style-id s))))))))
  (for/list ([id (in-list (cons default (map style-id its)))] [name (in-list (cons "Normal" (map (lambda (s) (or (style-name s) (style-id s))) its)))] [look (in-list looks)])
    (define level (assq 'word-outline (car look)))
    (list (fixed id) (fixed name) (and level (cdr level)) (car look) (cdr look))))
(define (fixed s) (and s (string->immutable-string s)))

;; ---- lists ------------------------------------------------------------------------------------------

(define (own-list? id) (regexp-match? #rx"^(bullets|numbers-[0-9]+)$" id))
(define (own-kind id) (if (string=? id "bullets") 'bullet 'number))
(define (with-lists d ids)
  (define-values (st names)
    (for/fold ([st (make-edit-state d)] [names (hash)]) ([id (in-list (remove-duplicates (filter own-list? ids)))])
      (define-values (st2 number) (add-list-definition st (own-kind id)))
      (values st2 (hash-set names id (number->string number)))))
  (values (edit-state-docx st) names))
(define (named names id) (hash-ref names id id))

(define (docx-list-look d0 id level)
  (define-values (d names) (with-lists d0 (list id)))
  (define ppr (x 'w:pPr '() (list (x 'w:numPr '() (list (item 'w:ilvl (number->string level)) (item 'w:numId (named names id)))))))
  (for/list ([p (in-list (car (first (paragraph-looks d (list ppr)))))])
    (if (eq? (car p) 'word-number) (cons 'word-number (cons (fixed id) (cddr p))) p)))
(define (docx-list-kind d id level)
  (cond [(own-list? id) (own-kind id)]
        [else (define root (part-root d "numbering")) (if root (num-level-kind root id level) 'other)]))
(define (docx-bullets d) (let ([n (find-num d 'bullet)]) (if n (fixed (number->string n)) "bullets")))

(define (docx-labels d0 items)
  (define-values (d names) (with-lists d0 (map first items)))
  (define-values (_its next-label!) (make-numbering (part-root d "numbering") (part-root d "styles")))
  (for/list ([i (in-list items)]) (label-text (next-label! (named names (first i)) (second i)))))

(define (with-definitions d styles lists) (with-lists (with-styles d styles) lists))
