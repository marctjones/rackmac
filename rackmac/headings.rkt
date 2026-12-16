#lang racket/base
;; The heading outline of a parsed Markdown document (#298 outline-panel;
;; docs/UI-DESIGN.md §2.1, §2.5): every top-level `heading` block (ATX or setext, levels 1-6), in document
;; order (none nested in a block quote or list item, #413), with its span and its plain text (markup and inline styling stripped, for display).
;;
;; This walks the AST rackmac-markdown/main.rkt already exposes (document-blocks, block-inlines,
;; and every block/inline struct), so it needs no new mdlib API: `document-headings` is a pure
;; function of a `document?` from `markdown-parser-document` (md-style.rkt). Reusable beyond the
;; Outline sidebar (rackmac/library/outline.rkt) -- anything else that wants "the headings in
;; this document" (a heading picker, promote/demote commands, a table of contents export) can
;; require this module instead of re-walking the tree.
;;
;; Headings are also a Language capability (docs/TEXT-FIRST-SURFACES-DESIGN.md §8; DESIGN.md §1,
;; who owns the shared files): a Language registers a provider, a function from a document to its
;; `doc-heading`s, found through the Language's chain, so a child Language inherits its parent's.
;; The Docling mode and Word documents register their own. Each provider names the hook after which
;; its headings may have changed (its first argument the document); when it runs, so does
;; 'headings-changed, which the Outline listens to whatever the Language.
;;
;; A Language with no headings provider has its structure's outline (buffer-api.rkt's
;; buffer-structure and structure-outline; TEXT-ENGINE-DESIGN §4.5, S4 #561): Markdown's is its
;; top-level headings, on either engine and in either view, with no parse of the Outline's own.
;; A Language whose structure is paragraphs has none.
(require racket/class racket/list racket/string "markdown-lib.rkt" "mode.rkt" "hook.rkt" "owner.rkt"
         (only-in "buffer-api.rkt" buffer-structure structure-outline structure-provider-for
                  paragraph-structure-provider text-buffer? text-engine-buffer?
                  structure-heading-level structure-heading-from structure-heading-to structure-heading-text))
(provide (struct-out doc-heading) document-headings inlines->text
         register-headings-provider! headings-provider-for buffer-headings structure-headings)

;; ---- the capability ---------------------------------------------------------------------------

(define providers (make-hasheq))   ; Language name -> provider (document -> (listof doc-heading))

(define (register-headings-provider! lang provider #:refresh-on [refresh-on 'document-restyled])
  (unless (symbol? lang) (raise-argument-error 'register-headings-provider! "symbol?" lang))
  (unless (procedure? provider) (raise-argument-error 'register-headings-provider! "procedure?" provider))
  (define old (hash-ref providers lang #f))
  (define relay (lambda (doc . _) (run-hook 'headings-changed doc)))
  (hash-set! providers lang provider)
  (add-hook! refresh-on relay)
  (register-undo! 'headings-provider
                  (lambda ()
                    (if old (hash-set! providers lang old) (hash-remove! providers lang))
                    (remove-hook! refresh-on relay)))
  (void))

;; The provider of a Language or its nearest ancestor that has one, else #f.
(define (headings-provider-for lang)
  (and lang (for/or ([m (in-list (mode-chain lang))]) (hash-ref providers (mode-name m) #f))))

;; A document whose Language changes has another provider, or none.
(add-hook! 'mode-changed (lambda (doc) (run-hook 'headings-changed doc)))

;; A document's headings from its Language's provider, else from its structure.
(define (buffer-headings doc)
  (define p (headings-provider-for (send doc get-mode)))
  (if p (p doc) (structure-headings doc)))

;; Does `doc`'s Outline come from its structure? A text tab whose Language has no headings provider
;; and a structure provider other than paragraphs (which has no headings).
(define (structure-outlined? doc)
  (and (text-buffer? doc)
       (let ([lang (send doc get-mode)])
         (and (not (headings-provider-for lang))
              (not (eq? (structure-provider-for lang) paragraph-structure-provider))))))

;; The headings of `doc`'s structure, as doc-headings; '() when it has none. A text% tab too large
;; to style (buffer.rkt's large?) keeps an empty Outline, as it had before (no parse is made for it).
(define (structure-headings doc)
  (cond
    [(not (structure-outlined? doc)) '()]
    [(and (not (text-engine-buffer? doc)) (send doc large?)) '()]
    [else
     (for/list ([h (in-list (structure-outline (buffer-structure doc)))])
       (doc-heading (structure-heading-level h) (structure-heading-from h) (structure-heading-to h)
                    (structure-heading-text h)))]))

;; When a structure's headings may have changed. A text% tab's Markdown parse is current when the
;; Formatted view has restyled ('document-restyled; 'text-changed runs before that, and asking then
;; would parse the whole note again on every keystroke). An engine tab's structure field is updated
;; with its text, so 'text-changed is enough. The Source view of a text% tab has neither: its Outline
;; is made when asked (a tab switch, a Language change, a change of view).
(add-hook! 'document-restyled
           (lambda (doc . _) (when (structure-outlined? doc) (run-hook 'headings-changed doc))))
(add-hook! 'text-changed
           (lambda (doc) (when (and (text-engine-buffer? doc) (structure-outlined? doc)) (run-hook 'headings-changed doc))))
(add-hook! 'markdown-view-changed
           (lambda (doc) (when (structure-outlined? doc) (run-hook 'headings-changed doc))))

;; level: 1-6. start/end: the heading block's span, as offsets into the document text --
;; the same numbers `send buffer set-position` and `document-restyled` use. text: the heading's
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
    [(wiki-link? x) (or (wiki-link-alias x) (wiki-link-target x))]
    [(tag? x) (string-append "#" (tag-name x))]
    ;; A date's span includes its keyword ("due 2026-09-30"), so both are its visible text.
    [(date-ref? x) (if (date-ref-keyword x) (string-append (date-ref-keyword x) " " (date-ref-date x)) (date-ref-date x))]
    [(or (soft-break? x) (hard-break? x)) " "]
    [else ""]))
