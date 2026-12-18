#lang racket/base
;; What is left of the Markdown note's old styling layer (#268, #266). The styling itself, a parser
;; per note and one delta style per role stack, was the old editor's; a note is drawn by the
;; engine now (text-engine/md-engine-styles.rkt folds the role stacks, doc-style.rkt holds the
;; sheet, md-engine-view.rkt the view).
;;
;; Every export below stays only because a module outside the Markdown old-editor row still
;; requires it (pdf-export.rkt, buffer-api.rkt, spell.rkt, tests); each is dead and does nothing.
;; The unlink piece (U) moves or deletes them.
(require "doc-style.rkt")
(provide render-markdown! markdown-parser-document markdown-style-for
         note-style-names indent-step hang-indent)

;; Paragraph margins in points (UI-DESIGN §2.2): quotes and list items are indented `indent-step`
;; per level; an item's first line hangs `hang-indent` to the left.
(define indent-step 24)
(define hang-indent 16)

;; No parser is kept per note any more: the engine's structure field holds the parse.
(define (markdown-parser-document b) #f)

;; The old styling entry points: nothing is restyled here.
(define (render-markdown! b) (void))
(define (markdown-style-for base-name roles) #f)
