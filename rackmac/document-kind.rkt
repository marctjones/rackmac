#lang racket/base
;; What the active tab is, for the menus (docs/UI-DESIGN.md §2.10, "Menus follow the document"). One
;; place answers "what kind of document has the window now?", so a command's `#:when`, the menu bar
;; and the tests all ask the same questions. It asks buffers, not widgets, and sits below commands.rkt and frame.rkt.
;;
;; The kinds a tab can be (`active-kind`):
;;   start       no document: the start screen is showing (also while "Start Screen" is forced over tabs)
;;   text        plain text, and the built-in kinds: markdown (`active-view` 'formatted or 'source), code
;;               (every Language under prog-mode), docling ('reading, 'structure or 'json), docx, table
;;   text-first  the settings, shortcuts and toolbar layout files: text that Rackmac itself reads
;; Every kind but start and text-first is one a Language names with `define-mode #:kind` (PLATFORM-DESIGN
;; §10.3 point 3; #560; hardening 1): the built-in Languages name the ones above, an extension's names
;; its own, and a child Language inherits its parent's. So the core names no Language here, and an
;; extension's provider gets its own menus instead of plain text's. A kind with more than one view
;; registers how to tell them apart (`register-kind-view!`), as Markdown and Docling do.
;; Read-only and "a list has the keyboard" are not kinds but states a tab (or the window) can be in
;; on top of its kind: `document-read-only?` here, and commands.rkt's `projection-in-focus`.
(require racket/class racket/path
         "editor.rkt" "mode.rkt" "settings.rkt" "platform.rkt" "owner.rkt" (only-in "document.rkt" document-supports?))
(provide document-open? active-kind active-view kind-signature registered-kind register-kind-view!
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

;; The tab's document is of this kind: the kind its Language (or an ancestor) names.
(define ((kind? k) [b (current-buffer)]) (and (document-open?) (eq? (registered-kind b) k)))
(define markdown-note? (kind? 'markdown))
(define docx-document? (kind? 'docx))
(define table-document? (kind? 'table))
(define docling-page? (kind? 'docling))
(define code-language? (kind? 'code))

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
        [(text-first-file? b) 'text-first]   ; before the kind: settings.rkt is a code Language's file
        [(registered-kind b) => values]
        [else 'text]))

;; The view within a kind, or #f for a kind with one: 'formatted / 'source for a note,
;; 'reading / 'structure / 'json for a Docling page. The kind's owner registers (buffer -> symbol).
(define views (make-hasheq))
(define (register-kind-view! kind view)
  (define old (hash-ref views kind #f))
  (hash-set! views kind view)
  (register-undo! 'kind-view (lambda () (if old (hash-set! views kind old) (hash-remove! views kind)))))
(define (active-view)
  (define view (hash-ref views (active-kind) #f))
  (and view (view (current-buffer))))

;; Why the open tab cannot be changed, or #f. A tab with no document attached (a .docx that could not
;; be read opens as one) answers for itself: its buffer%'s read-only reason says why.
(define (open-read-only-reason)
  (send (or (current-document) (current-buffer)) read-only-reason))

(define (document-read-only?)
  (and (document-open?) (open-read-only-reason) #t))

;; The document can be changed: one is open and it has no read-only reason.
(define (editable-document?) (and (document-open?) (not (open-read-only-reason))))

;; A document edited as text by position (document.rkt's `text` capability: a buffer%; a .docx keeps its
;; text in a model and a view, so it is not one).
(define (text-document?) (and (document-open?) (document-supports? (current-document) 'text)))
(define (editable-text-document?) (and (text-document?) (editable-document?)))

;; View > Zoom In, Out and Actual Size apply: the document draws its text at the app's text size
;; (document.rkt's `zoom` capability: the engine's documents; G1).
(define (zoomable-document?) (and (document-open?) (document-supports? (current-document) 'zoom)))

;; Toggle Comment, Duplicate Line, Indent and the other code editor's line commands.
(define (editable-code?) (and (code-language?) (editable-document?)))

;; Sort Lines, Swap, Wrap and the other text tools work on lines the person types. A Docling page
;; is a rendering of a JSON model whose text is edited in place, so they stay off it.
(define (line-tools-document?) (and (editable-text-document?) (not (docling-page?))))

;; What changes the menu bar's shape (which menus and groups exist): frame.rkt rebuilds when this
;; differs from the shape it built for.
(define (kind-signature) (list (active-kind) (active-view) (document-read-only?)))
