#lang racket/base
;; Pure (no GUI): a parsed Markdown document's headings, and the plain text of inlines, for whatever
;; needs only the parse (the Library's index, library/index-facts.rkt). Moved here from rackmac/ by the
;; Markdown out-of-core cut, so the core requires no format library; rackmac/headings.rkt keeps the
;; capability (the providers, their hooks) and a `doc-heading` struct of its own, every format's.
;; This module's `doc-heading` is a different struct with the same fields, kept under its old name so
;; its users repoint by path alone. Not re-exported by main.rkt (rackmac-markdown/index.rkt has its
;; own `document-headings`, with nested headings too): require this module by its path.
;;
;; This walks the AST rackmac-markdown/main.rkt already exposes (document-blocks, block-inlines,
;; and every block/inline struct), so it needs no new mdlib API: `document-headings` is a pure
;; function of a `document?` the parser gives (rackmac-markdown/main.rkt).
(require racket/list racket/string "main.rkt")
(provide (struct-out doc-heading) document-headings inlines->text slug)

;; level: 1-6. start/end: the heading block's span, as offsets into the document text --
;; the same numbers the document's selection and the seam's positions use. text: the heading's
;; plain text.
(struct doc-heading (level start end text) #:transparent)

;; The document's top-level headings, in document order. A heading nested in a block quote or list
;; item is not an outline entry (#413): the Promote/Demote and Move Section commands
;; (rackmac/md-outline.rkt) only see top-level headings, and the sidebar must agree with them.
(define (document-headings doc)
  (for/list ([b (in-list (document-blocks doc))] #:when (heading? b))
    (doc-heading (heading-level b) (block-start b) (block-end b) (heading-text b))))

(define (heading-text h) (string-trim (inlines->text (block-inlines h))))

;; The same idea as rackmac-markdown/html.rkt's internal `plain-text`, over the public inline
;; structs: text and code stay, markup (emphasis, links, wiki-links, tags...) is stripped to
;; its visible text.
(define (inlines->text xs) (apply string-append (map inline->text xs)))
(define (inline->text x)
  (cond
    [(text? x) (text-value x)]
    [(code-span? x) (code-span-value x)]
    [(emph? x) (inlines->text (emph-children x))]
    [(strong? x) (inlines->text (strong-children x))]
    [(strike? x) (inlines->text (strike-children x))]
    [(link? x) (inlines->text (link-children x))]
    [(image? x) (inlines->text (image-children x))]
    [(wiki-link? x) (or (wiki-link-alias x) (if (string=? (wiki-link-target x) "") (wiki-link-heading x) (wiki-link-target x)))]
    [(tag? x) (string-append "#" (tag-name x))]
    ;; A date's span includes its keyword ("due 2026-09-30"), so both are its visible text.
    [(date-ref? x) (if (date-ref-keyword x) (string-append (date-ref-keyword x) " " (date-ref-date x)) (date-ref-date x))]
    [(or (soft-break? x) (hard-break? x)) " "]
    [else ""]))

;; As GitHub and most others write one in a link: "What is left?" is what-is-left.
(define (slug s)
  (list->string
   (for*/list ([c (in-string (string-foldcase (string-trim s)))] #:when (or (memv c '(#\space #\- #\_)) (memq (char-general-category c) word-categories)))
     (if (char=? c #\space) #\- c))))
(define word-categories '(lu ll lt lm lo mn mc me nd nl no))
