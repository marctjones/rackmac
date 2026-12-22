#lang racket/base
;; Markdown as a kind of document (docs/KERNEL.md §3.3): text, with a look computed from its grammar. Requiring this module
;; registers it.
;;
;; The look is a derived field, a decoration set. The kernel computes it off the typing path from a snapshot, and moves the one
;; there is with each edit until the next arrives.
(require (only-in "../../rally/editor.rkt" decoration-set?)
         "../../rackmac-kernel/main.rkt" (only-in "../decorations.rkt")   ; which has text-decorations
         "../outline.rkt" (only-in "markdown-commands.rkt") "markdown-look.rkt" "markdown-parse.rkt")
(provide markdown-kind show-markdown-source)

(define markdown-kind
  (make-document-kind 'markdown
                      #:parent 'text #:type 'text
                      #:value/c text-value?
                      #:decode (document-kind-decode text-kind)
                      #:empty (document-kind-empty text-kind)
                      #:files '("*.md" "*.markdown")
                      #:examples (list (make-text-value "") (make-text-value "# A heading\n\n- **bold** and *italic*\n- [a link](notes.md)\n"))
                      #:place-message text-value-string
                      #:doc "Notes in Markdown: plain text whose marks say what is a heading, a list or a link."))
(register! 'document-kind 'markdown markdown-kind)

(define-derived markdown-look
  #:kind 'markdown
  #:compute (lambda (value) (formatted-look (parsed value)))
  #:debounce 40
  #:doc "How the note looks when formatted: styles, and what is shown in place of the marks.")

;; Until the first look is there the text shows as it is.
(define ((shown-by look->source) value)
  (define look (text-value-field value 'markdown-look))
  (if (decoration-set? look) (list (look->source look)) '()))

;; The outline reads the look too, so it costs no parse and its places move with the text.
(register! 'text-outline 'markdown
           (lambda (value)
             (define look (text-value-field value 'markdown-look))
             (if (decoration-set? look) (map (lambda (h) (apply outline-entry h)) (look-headings look (text-value-text value))) '()))
           #:scope (in-kind 'markdown))

;; One name in two scopes: where the mode is on its entry is the nearer, and stands in for the kind's.
(register! 'text-decorations 'markdown (shown-by values) #:scope (in-kind 'markdown))
(register! 'text-decorations 'markdown (shown-by source-look) #:scope (in-mode 'markdown-source #:kind 'markdown))
(register! 'mode 'markdown-source
           (mode-spec 'markdown-source "Markdown Source" "Shows every character of a note, with its marks." '(markdown)))

(define-command (show-markdown-source)
  #:title "Show Markdown Source"
  #:help "Shows the note with every mark, or formatted again."
  #:applies (lambda (ctx) (and (context-view ctx) (context-record ctx) (eq? (document-record-kind (context-record ctx)) 'markdown)))
  (let* ([w (context-workspace ctx)]
         [view (context-view ctx)]
         [on? (and (memq 'markdown-source (view-state-modes (hash-ref (workspace-views w) view))) #t)])
    (make-transaction 'workspace (mode-change view 'markdown-source (not on?)) #:base (workspace-version w) #:undoable? #f)))
