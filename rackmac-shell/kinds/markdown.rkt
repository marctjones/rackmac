#lang racket/base
;; Markdown as a kind of document (docs/KERNEL.md §3.3): text, with a look computed from its grammar. Requiring this module
;; registers it.
;;
;; The look is a decoration set that is computed in the background (derived.rkt), and the one there is moves with each edit until
;; the next arrives.
(require racket/string (only-in "../../rally/rally/editor.rkt" decoration-set?)
         (prefix-in md: "../../rackmac-markdown/main.rkt") (only-in "../../rackmac-markdown/links.rkt" link-at) (only-in "../../rackmac-markdown/headings.rkt" inlines->text)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document? document-text empty-rope make-document string->rope)
         (only-in "../commands.rkt" read-only-document?) "../derived.rkt" "../entries.rkt" "../workspace.rkt" "text.rkt" (only-in "../decorations.rkt")   ; which has text-decorations
         "../links.rkt" (only-in "../note-links.rkt" wiki-target) "../outline.rkt" (only-in "../spelling.rkt")   ; which has prose
         (only-in "markdown-arrivals.rkt") (only-in "markdown-code.rkt") (only-in "markdown-results.rkt") (only-in "markdown-commands.rkt") (only-in "markdown-headings.rkt") (only-in "markdown-tasks.rkt") (only-in "markdown-table-commands.rkt") (only-in "markdown-formulas.rkt") (only-in "markdown-view-commands.rkt") (only-in "markdown-links.rkt") "markdown-look.rkt" "markdown-parse.rkt")
(provide markdown-kind show-markdown-source)

(define markdown-kind
  (make-document-kind 'markdown
                      #:parent 'text
                      #:value/c document?
                      #:decode (document-kind-decode text-kind)
                      #:encode (document-kind-encode text-kind)
                      #:empty (document-kind-empty text-kind)
                      #:files '("*.md" "*.markdown")
                      #:examples (list (make-document empty-rope) (make-document (string->rope "# A heading\n\n- **bold** and *italic*\n- [a link](notes.md)\n")))
                      #:doc "Notes in Markdown: plain text whose marks say what is a heading, a list or a link."))
(register! 'document-kind 'markdown markdown-kind)

(void (register! 'derived 'markdown-look (derived (lambda (value) (formatted-look (parsed value))) 40) #:scope (in-kind 'markdown)
                 #:doc "How the note looks when formatted: styles, and what is shown in place of the marks."))
(define (look-of record) (hash-ref (document-record-derived record) 'markdown-look #f))

;; Until the first look is there the text shows as it is.
(define ((shown-by look->source) record)
  (define look (look-of record))
  (if (decoration-set? look) (list (look->source look)) '()))

;; The outline reads the look too, so it costs no parse and its places move with the text.
(register! 'text-outline 'markdown
           (lambda (record)
             (define look (look-of record))
             (if (decoration-set? look) (map (lambda (h) (apply outline-entry h)) (look-headings look (document-text (document-record-value record)))) '()))
           #:scope (in-kind 'markdown))

;; What spelling does not look at: code, where links go, tags, HTML, front matter and the marks themselves, and an address that stands as it is.
(define not-prose '(code code-block link-dest wiki-link tag html front-matter markup))
(register! 'prose 'markdown
           (lambda (record from to)
             (for/list ([r (in-list (md:style-runs (parsed (document-record-value record)) #:start from #:end to))]
                        #:when (or (ormap (lambda (role) (memq role not-prose)) (md:run-roles r))
                                   (let ([node (md:run-node r)]) (and (md:link? node) (memq (md:link-kind node) '(literal autolink))))))
               (list (md:run-start r) (md:run-end r) 'other))))

;; [[Note#Heading]] is the note of that name beside this one.
(register! 'text-links 'markdown
           (lambda (record position)
             (define l (link-at (parsed (document-record-value record)) position))
             (and l (document-link (md:inline-start l) (md:inline-end l) (if (md:link? l) (md:link-dest l) (wiki-target l)) (inlines->text (list l)))))
           #:scope (in-kind 'markdown))

;; The box of a task, which a click ticks. In Source it is three characters like others.
(register! 'text-links 'markdown-boxes
           (lambda (record position)
             (define box (and (not (read-only-document? record)) (md:task-box-at (parsed (document-record-value record)) position)))
             (and box (pressed-link (car box) (cdr box) "" "" 'mark-done (list (car box)))))
           #:scope (in-kind 'markdown))
(register! 'text-links 'markdown-boxes (lambda (_record _position) #f) #:scope (in-mode 'markdown-source #:kind 'markdown))

;; One name in two scopes: where the mode is on its entry is the nearer, and stands in for the kind's.
(register! 'text-decorations 'markdown (shown-by values) #:scope (in-kind 'markdown))
(register! 'text-decorations 'markdown (shown-by source-look) #:scope (in-mode 'markdown-source #:kind 'markdown))
(register! 'mode 'markdown-source
           (mode-spec 'markdown-source "Markdown Source" "Shows every character of a note, with its marks." '(markdown)))

(define-command (show-markdown-source)
  #:title "Show Markdown Source"
  #:help "Shows the note with every mark, or formatted again."
  #:applies (lambda (ctx) (and (context-view ctx) (context-record ctx) (eq? (document-record-kind (context-record ctx)) 'markdown)))
  (let* ([view (context-view ctx)]
         [on? (and (memq 'markdown-source (view-state-modes (view-of (context-workspace ctx) view))) #t)])
    (arrange! (mode-change view 'markdown-source (not on?)))))
