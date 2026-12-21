#lang racket/base
;; The two views of a Markdown document (#269, docs/PRODUCT.md, "Two views of a Markdown document"): Formatted and Markdown
;; Source. Both are a styling layer over the same text: switching changes styles, never a
;; character, and nothing enters undo. A note is in the engine, where the view is a field of its
;; state (text-engine/md-engine-view.rkt, md-engine-styles.rkt); this module holds the choice
;; (the document local `markdown-view`, the setting and the per-file memory).
;;
;; No editor.rkt here: modes.rkt requires this module, and editor.rkt requires modes.rkt. The
;; command, the status segment and the per-document memory's hooks are in md-view-commands.rkt.
(require racket/class
         "../../hook.rkt" "../../settings.rkt"
         ;; a note in the engine: its view is a field of its state (md-engine-styles.rkt)
         "md-engine-view.rkt"
         ;; the core's view registries: the setter Templates calls, the hook, and "view for this path" (the
         ;; Library's recents answers it; with the Library left out nothing is remembered)
         (only-in "../../text-engine/note-view.rkt" state-note-view register-note-view-setter!
                  remembered-note-view remember-note-view!)
         (only-in "../../buffer.rkt" large-file-threshold))
(provide markdown-view set-markdown-view! markdown-view-label
         enable-markdown-view-memory! remember-markdown-view!
         markdown-engine-view-open! markdown-long-note?)

(define views '(formatted source))

(define-setting markdown-default-view
  #:contract (lambda (v) (and (memq v views) #t))
  #:default 'formatted
  #:category "Notes"
  #:choices '((formatted . "Formatted") (source . "Markdown Source"))
  #:doc "How Markdown notes open: formatted like a page, or as plain Markdown source.")

;; ---- per-document memory ("view for this path", text-engine/note-view.rkt) --------------------
;; Off until the launch turns it on (the 'launch-enable launch point, fast path rule 5), like recent-files tracking,
;; so tests that open notes never read or write the real recents store. The memory itself is whoever registered it (the Library's
;; recents.rktd, library/recents.rkt).
(define memory? #f)
(define (enable-markdown-view-memory! [on? #t]) (set! memory? (and on? #t)))
(add-hook! 'launch-enable enable-markdown-view-memory!)   ; #269: each note's view, remembered in recents.rktd

(define (remembered-view b)
  (define p (and memory? (send b get-path)))
  (and p (remembered-note-view p)))

(define (remember-markdown-view! b)
  (define p (and memory? (send b get-path)))
  (when p (remember-note-view! p (markdown-view b))))

;; ---- the view -------------------------------------------------------------------------------

;; The state's view field answers (text-engine/note-view.rkt, TEXT-API); the tab's own record is only for a tab
;; with no engine document yet.
(define (markdown-view b)
  (define d (engine-markdown-note b))
  (or (and d (state-note-view (send d get-state)))
      (send b local-ref 'markdown-view 'formatted)))

;; What the status segment shows: #f for documents that are not Markdown.
(define (markdown-view-label b)
  (and (memq (send b get-mode) '(markdown-mode))
       (if (eq? (markdown-view b) 'source) "Markdown" "Formatted")))

;; Is note b long enough to open in Source? A note is measured in the engine's state.
(define (markdown-long-note? b)
  (define d (engine-markdown-note b))
  (and d (> (engine-markdown-length d) (large-file-threshold))))

;; A Markdown note in the engine, once its document is attached (lang-markdown-engine.rkt's load and
;; new-tab): a long note opens in Source, else the remembered view, else the setting; set on the engine's view field. Source there is
;; the engine's own decoration set (md-engine-styles.rkt).
(define (markdown-engine-view-open! b)
  (define d (engine-markdown-note b))
  (when d
    (define view
      (cond [(memq (send b local-ref 'markdown-view #f) views) => car]
            [(markdown-long-note? b) 'source]
            [(remembered-view b)]
            [else (setting-ref 'markdown-default-view)]))
    (send b local-set! 'markdown-view view)
    (set-engine-markdown-view! d view)))

;; Switch `b` to `view`. The engine refuses a switch inside an edit group (md-engine-view.rkt): then
;; nothing is recorded, so the status segment and View's checkmark keep saying what is drawn.
(define (set-markdown-view! b view)
  (unless (memq view views) (raise-argument-error 'set-markdown-view! "(or/c 'formatted 'source)" view))
  (define d (engine-markdown-note b))
  (when (and d (not (eq? view (markdown-view b))) (set-engine-markdown-view! d view))
    (send b local-set! 'markdown-view view)
    (remember-markdown-view! b)
    (run-hook 'note-view-changed b)))       ; the core's: frame.rkt (the status bar, the toolbar), headings.rkt

;; Templates and other features switch a note's view through the core (set-buffer-note-view!), without this module.
(register-note-view-setter! 'markdown-mode set-markdown-view!)
