#lang racket/base
;; What the active tab is, for the menus (docs/UI-DESIGN.md §2.10, "Menus follow the document"). One
;; place answers "what kind of document has the window now?", so a command's `#:when`, the menu bar
;; and the tests all ask the same questions. It asks buffers, not widgets, and sits below commands.rkt and frame.rkt.
;;
;; The kinds a tab can be (`active-kind`):
;;   start       no document: the start screen is showing (also while "Start Screen" is forced over tabs)
;;   markdown    a Markdown note -- `active-view` says 'formatted or 'source
;;   text        plain text
;;   code        Racket, Scribble, Pollen and every other Language under prog-mode
;;   docling     a Docling page -- `active-view` says 'reading, 'structure or 'json
;;   docx        a Word document in its native view
;;   table       a CSV or TSV file in the table grid
;;   text-first  the settings, shortcuts and toolbar layout files: text that Rackmac itself reads
;; and any kind a Language registers with `define-mode #:kind` (PLATFORM-DESIGN §10.3 point 3; #560): a
;; tab whose Language (or an ancestor) names one answers it before the list above is tried, so an
;; extension's provider gets its own menus instead of plain text's. The predicates below stay keyed
;; on the built-in Languages' names, since core sends their documents methods of their own classes:
;; a Language that names a built-in kind (D5b's table-mode, 'table) gets the menus that ask
;; `active-kind`, and the commands that ask a predicate keep asking for that Language by name.
;; Read-only and "a list has the keyboard" are not kinds but states a tab (or the window) can be in
;; on top of its kind: `document-read-only?` here, and commands.rkt's `projection-in-focus`.
;;
;; A kind owned by another module is recognised by its Language's name (docx-mode, docling-mode) or by
;; the local the owner sets, so this file needs none of those modules and nothing cycles.
(require racket/class racket/path
         "editor.rkt" "mode.rkt" "settings.rkt" "platform.rkt" (only-in "document.rkt" document-supports?))
(provide document-open? active-kind active-view kind-signature registered-kind
         set-start-screen-probe!
         document-read-only? editable-document? editable-text-document? text-document? zoomable-document?
         code-language? markdown-note? docling-page? docx-document? table-document? text-first-file?
         line-tools-document? editable-code?)

;; frame.rkt says whether the start screen is up, including when it was brought back over open tabs.
(define start-screen-probe (lambda () #f))
(define (set-start-screen-probe! p) (set! start-screen-probe p))

;; A real document is showing: not the start screen, and not the hidden placeholder tab that
;; stands in for "current" when there is none.
(define (document-open?)
  (and (not (no-document-open?)) (not (start-screen-probe))))

(define (mode-of [b (current-buffer)]) (send b get-mode))
(define (in-chain? sym [b (current-buffer)])
  (and (memq sym (map mode-name (mode-chain (mode-of b)))) #t))

;; A Markdown note on either editor: text%'s markdown-mode, or the engine's (lang-markdown-engine.rkt).
(define (markdown-note? [b (current-buffer)])
  (and (document-open?) (memq (mode-of b) '(markdown-mode markdown-engine-mode)) #t))
(define (docx-document? [b (current-buffer)]) (and (document-open?) (eq? (mode-of b) 'docx-mode)))
(define (table-document? [b (current-buffer)]) (and (document-open?) (eq? (mode-of b) 'table-mode)))
(define (docling-page? [b (current-buffer)]) (and (document-open?) (eq? (mode-of b) 'docling-mode)))
(define (code-language? [b (current-buffer)]) (and (document-open?) (in-chain? 'prog-mode b)))

;; Settings, Keyboard Shortcuts and Toolbar Layout are files of Racket that Rackmac itself reads
;; (docs/TEXT-FIRST-SURFACES-DESIGN.md): they edit like code but are not programs to Run.
(define text-first-names '("settings.rkt" "shortcuts.rkt" "toolbar.rkt"))
(define (text-first-file? [b (current-buffer)])
  (define p (and (document-open?) (send b get-path)))
  (and p
       (let ([here (simplify-path (path->complete-path p))])
         (for/or ([n (in-list text-first-names)])
           (equal? here (simplify-path (path->complete-path (build-path (config-dir) n))))))
       #t))

;; The kind the tab's Language registered (define-mode #:kind, its own or an ancestor's), or #f.
(define (registered-kind [b (current-buffer)])
  (define m (send b get-mode))
  (and m (mode-document-kind m)))

(define (active-kind)
  (define b (current-buffer))
  (cond [(not (document-open?)) 'start]
        [(registered-kind b) => values]
        [(docx-document? b) 'docx]
        [(table-document? b) 'table]
        [(docling-page? b) 'docling]
        [(markdown-note? b) 'markdown]
        [(text-first-file? b) 'text-first]
        [(code-language? b) 'code]
        [else 'text]))

;; Show Structure is a global setting registered by the Docling view; absent in a build without it.
(define (structure-shown?)
  (and (find-setting 'docling-show-labels) (setting-ref 'docling-show-labels) #t))

;; The view within a kind, or #f for a kind with one: 'formatted / 'source for a note,
;; 'reading / 'structure / 'json for a Docling page.
(define (active-view)
  (define b (current-buffer))
  (case (active-kind)
    [(markdown) (send b local-ref 'markdown-view 'formatted)]
    [(docling) (cond [(send b local-ref 'docling-source #f) 'json]
                     [(structure-shown?) 'structure]
                     [else 'reading])]
    [else #f]))

(define (document-read-only?)
  (and (document-open?) (send (current-document) read-only-reason) #t))

;; The document can be changed: one is open and it has no read-only reason.
(define (editable-document?) (and (document-open?) (not (send (current-document) read-only-reason))))

;; A document edited as text by position (document.rkt's `text` capability: a buffer%; a .docx keeps its
;; text in a model and a view, so it is not one).
(define (text-document?) (and (document-open?) (document-supports? (current-document) 'text)))
(define (editable-text-document?) (and (text-document?) (editable-document?)))

;; View > Zoom In, Out and Actual Size apply: the document draws its text at the app's text size
;; (document.rkt's `zoom` capability: a text% tab, and the new engine's; G1).
(define (zoomable-document?) (and (document-open?) (document-supports? (current-document) 'zoom)))

;; Toggle Comment, Duplicate Line, Indent and the other code editor's line commands.
(define (editable-code?) (and (code-language?) (editable-document?)))

;; Sort Lines, Swap, Wrap and the other text tools work on lines the person types. A Docling page
;; is a rendering of a JSON model whose text is edited in place, so they stay off it.
(define (line-tools-document?) (and (editable-text-document?) (not (docling-page?))))

;; What changes the menu bar's shape (which menus and groups exist): frame.rkt rebuilds when this
;; differs from the shape it built for.
(define (kind-signature) (list (active-kind) (active-view) (document-read-only?)))
