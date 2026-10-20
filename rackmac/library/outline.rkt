#lang racket/base
;; The Outline section's data (#298 outline-panel; docs/UI-DESIGN.md §2.1, §2.5): the current
;; document's headings, turned into rows for the painted list (rackmac/ui/outline.rkt), and what
;; activating one does. The fifth section of the Library sidebar, in its lower half, below
;; Folders; the future Backlinks panel (#305/E16.M1) shares that lower half beside it.
;;
;; rackmac/headings.rkt walks the parsed document into a flat, ordered heading list; this module
;; only turns that into outline-list% rows and moves the caret when one is activated.
;; rackmac/library/sidebar.rkt places the section (header + list) in the panel and wires the
;; live-update hook: `document-restyled`, run by md-style.rkt for md-restyle-region (an edited
;; region) and for the whole document (open, Language change) -- rebuilding from it is how the
;; Outline "updates from md-restyle-region" (#298's acceptance criterion).
(require racket/class racket/list "../headings.rkt" "../md-style.rkt" "../ui/outline.rkt" "../panel.rkt"
         (only-in "../document-view.rkt" buffer-document))
(provide empty-outline-text outline-rows-for heading-at-caret jump-to-heading!
         outline-panel-rows outline-panel-view)

(define empty-outline-text "No headings yet. Start a line with # to make one.")
;; A document with headings of its own kind (a Word document's Heading styles, a Docling page's) is not
;; told to type "#": its Language registered its own provider.
(define other-empty-outline-text "No headings in this document.")

;; Markdown's headings provider (headings are a Language capability, rackmac/headings.rkt): the
;; headings of `b`'s parsed document -- empty for a document with none, or with no parser yet (a
;; large file, where syntax coloring and this are both off). Other Languages register their own;
;; one without a provider has an empty Outline. Asked again after every restyle.
(define (markdown-buffer-headings b)
  (define doc (markdown-parser-document b))
  (if doc (document-headings doc) '()))
(register-headings-provider! 'markdown-mode markdown-buffer-headings #:refresh-on 'document-restyled)

;; A blank heading ("#" with nothing after it) still needs a label to click.
(define (heading-label h) (define t (doc-heading-text h)) (if (string=? t "") "(untitled heading)" t))

;; The current outline rows for buffer `b`: one heading-row per heading, in document order, or a
;; single unselectable empty-state row (docs/UI-DESIGN.md §2.5's empty-state copy).
(define (outline-rows-for b)
  (define hs (buffer-headings b))
  (if (null? hs)
      (list (empty-outline-row (let ([p (headings-provider-for (send b get-mode))])
                                 (if (or (not p) (eq? p markdown-buffer-headings)) empty-outline-text other-empty-outline-text))))
      (for/list ([h (in-list hs)]) (heading-row (doc-heading-level h) (heading-label h) h))))

;; The last heading `b`'s caret is at or past -- i.e. the section it is in -- or #f before the
;; first heading (or when there are none). Used to keep the Outline's selection on the caret's
;; section (docs/UI-DESIGN.md §2.5), the same idea as Recent/Folders following the open document.
(define (heading-at-caret b pos)
  (for/fold ([best #f]) ([h (in-list (buffer-headings b))] #:when (<= (doc-heading-start h) pos))
    h))

;; Moves the caret to the start of heading `h` in buffer `b` and scrolls it into view, like a
;; Find match (ui/find-bar.rkt's `step!`) -- the sidebar keeps the keyboard, so another click or
;; Up/Down can keep browsing the outline.
(define (jump-to-heading! b h)
  ;; a document a model owns (a .docx) is attached to its tab, and its view follows its own selection
  (send (buffer-document b) set-position (doc-heading-start h) (doc-heading-start h)))

;; ---- the Outline as a panel description -------------------------------------------------------
;; For the day the Library sidebar draws its sections with the panel renderers (docs/TEXT-FIRST-
;; SURFACES-DESIGN.md §6, `tfs-panels`): the same headings as a tree-view, each heading under the
;; nearest one above it with a lower level. Not registered as a panel: library/sidebar.rkt still
;; draws the Outline with ui/outline.rkt, and a registered copy would show it twice.

;; hs: headings in document order -> rows. A row's key is its level, label and how many earlier
;; headings share both, so it stays the same across edits that leave the headings alone (and the
;; selection survives a refresh); its data is the heading.
(define (outline-panel-rows hs)
  (define seen (make-hash))
  (define keyed
    (for/list ([h (in-list hs)])
      (define k (list (doc-heading-level h) (heading-label h)))
      (define n (hash-ref seen k 0))
      (hash-set! seen k (add1 n))
      (cons (append k (list n)) h)))
  ;; the headings until the first one at `level` or lower, as rows; and the rest
  (define (nest items level)
    (let loop ([items items] [acc '()])
      (cond
        [(or (null? items) (<= (doc-heading-level (cdar items)) level)) (values (reverse acc) items)]
        [else
         (define h (cdar items))
         (define-values (kids rest) (nest (cdr items) (doc-heading-level h)))
         (loop rest (cons (row (caar items) (list (heading-label h)) h #:children kids) acc))])))
  (define-values (rows rest) (nest keyed 0))
  rows)

;; document: a thunk giving the document whose headings are shown, or #f.
(define (outline-panel-view #:document document)
  (tree-view #:columns '("Outline")
             #:rows (lambda () (define b (document)) (outline-panel-rows (if b (buffer-headings b) '())))
             #:empty empty-outline-text
             #:refresh-on '(headings-changed current-buffer-changed)
             #:on-select (lambda (r) (define b (document)) (when b (jump-to-heading! b (row-data r))))))
