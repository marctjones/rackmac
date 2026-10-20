#lang racket/base
;; The document style sheet (docs/DOCLING-MODE-DESIGN.md §11.7, decision R4): how headings, captions,
;; footnotes, code and the rest look, in one place for every kind of document Rackmac draws itself.
;; Markdown notes (md-style.rkt) take their heading sizes and named styles from here, the Docling view
;; (docling-view.rkt) its roles and paragraph spacing, and the .docx view the look of the labels it adds
;; (a placeholder's name: text the file does not style). Change an entry and all of them follow.
;;
;; Entries are keyed by role, because the kinds name the same thing differently: a note's "#" heading
;; and a Docling Title are both `heading-1`. Sizes multiply the document's base size (so zoom changes
;; them all), colors are roles of ui/tokens.rkt (so Dark Mode works), spacing is in body lines.
;; Pure data and lookups; set-document-style! is for tests and extensions, and tells the views.
(require "hook.rkt" (only-in "ui/tokens.rkt" current-appearance))
(provide (struct-out doc-style) document-style document-style-size heading-size heading-sizes
         note-style-names space-before-lines set-document-style! document-styles page-paper)

;; size: a multiplier of the base size. bold?/italic?: #t, #f. face: 'mono or #f. fg: a color role or #f
;; (the text's own). space-before: lines above a paragraph of this role (the Docling view; notes get
;; theirs from blank lines in the source).
(struct doc-style (role size bold? italic? face fg space-before) #:transparent)

(define styles
  (make-hasheq
   (for/list ([s (in-list
                  (list
                   ;;         role          size  bold italic face  fg        space before
                   (doc-style 'heading-1    1.6   #t   #f     #f    'heading  1.0)    ; a note's #, a Docling Title
                   (doc-style 'heading-2    1.35  #t   #f     #f    'heading  1.0)    ; ##, Docling Heading 1
                   (doc-style 'heading-3    1.15  #t   #f     #f    'heading  0.8)    ; ###, Heading 2
                   (doc-style 'heading-4    1.0   #t   #f     #f    'heading  0.6)
                   (doc-style 'heading-5    1.0   #t   #f     #f    'heading  0.6)
                   (doc-style 'heading-6    1.0   #t   #f     #f    'heading  0.6)
                   (doc-style 'body         1.0   #f   #f     #f    #f        0.5)    ; after body text
                   (doc-style 'under-heading 1.0  #f   #f     #f    #f        0.25)   ; body text just under a heading
                   (doc-style 'list         1.0   #f   #f     #f    #f        0.5)    ; a list's first item; none between items
                   (doc-style 'caption      0.88  #f   #t     #f    'text-2   0.25)   ; Word's Caption, docling-core's figcaption
                   (doc-style 'footnote     0.88  #f   #f     #f    #f        0.5)    ; Word's Footnote Text
                   (doc-style 'furniture    0.88  #f   #f     #f    'text-2   0.5)    ; Header, Footer
                   (doc-style 'page-number  0.8   #f   #f     #f    'text-2   0.5)    ; a page break's number
                   (doc-style 'code         0.93  #f   #f     'mono #f        0.5)
                   (doc-style 'script       0.75  #f   #f     #f    #f        0)      ; sub- and superscript
                   (doc-style 'placeholder  1.0   #f   #f     #f    'text-2   0)))])  ; a label Rackmac adds
     (cons (doc-style-role s) s))))

(define (document-styles) (sort (hash-values styles) symbol<? #:key doc-style-role))
(define (document-style role) (hash-ref styles role))
(define (document-style-size role) (doc-style-size (document-style role)))
(define (space-before-lines role) (doc-style-space-before (document-style role)))

;; Heading level n's size (1..6), as md-style.rkt's heading-sizes vector was.
(define (heading-size n) (document-style-size (string->symbol (format "heading-~a" n))))
(define (heading-sizes) (for/vector ([n (in-range 7)]) (and (> n 0) (heading-size n))))

;; The named single-role styles of a note ("Heading 1", "Markup", ...), as (name role).
(define note-style-names
  '(("Heading 1" heading-1) ("Heading 2" heading-2) ("Heading 3" heading-3)
    ("Heading 4" heading-4) ("Heading 5" heading-5) ("Heading 6" heading-6)
    ("Markup" markup) ("Strong" strong) ("Emphasis" emph) ("Code" code) ("Code Block" code-block)
    ("Link" link) ("Quote" quote)))

;; ---- the page in Dark Mode (§11.7, decision R5, rule C; the .docx half superseded 2026-10-20) ------------
;;
;; A page follows the appearance when Rackmac chooses its colors. Markdown and Docling store no colors, so
;; their page is simply the editor surface. A .docx file carries its author's text colors, highlights and
;; shading, chosen for white paper: its page is white in a light appearance and the dark surface in a dark
;; one, with the file's colors kept when readable and lightened when not (docx-theme.rkt, as Word's own dark
;; page does). The owner asked on 2026-10-20 for a dark mode for the .docx page; rule C had kept it white.
;; View > Editor Theme > Light (the palette's "Always Use a Light Page") makes every page light.
;; kind: 'markdown, 'docling or 'docx. Returns 'appearance (the editor theme's surface) or 'white.
(define (page-paper kind [appearance current-appearance])
  (case kind
    [(docx) (if (eq? appearance 'dark) 'appearance 'white)]
    [else 'appearance]))

;; Changes a role's entry; the views drop their cached styles and draw again ('document-styles-changed).
(define (set-document-style! role #:size [size #f] #:space-before [space #f])
  (define s (document-style role))
  (hash-set! styles role (struct-copy doc-style s
                                      [size (or size (doc-style-size s))]
                                      [space-before (or space (doc-style-space-before s))]))
  (run-hook 'document-styles-changed))
