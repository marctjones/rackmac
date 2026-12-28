#lang racket/base
;; Markdown as a kind of document (docs/KERNEL.md §3.3): text, with a look computed from its grammar. The Markdown part
;; registers it (add-markdown-kind!).
;;
;; The look is a decoration set that is computed in the background (derived.rkt), and the one there is moves with each edit until
;; the next arrives.
(require racket/promise racket/string (only-in "../rally/rally/editor.rkt" decoration-set?)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/links.rkt" link-at) (only-in "../rackmac-markdown/headings.rkt" inlines->text)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/part/text.rkt" document? document-text empty-rope make-document string->rope)
         (only-in "commands.rkt" read-only-document?) "derived.rkt" "entries.rkt" "workspace.rkt" "kinds/text.rkt" (only-in "decorations.rkt")   ; which has text-decorations
         "links.rkt" (only-in "note-links.rkt" wiki-target) "outline.rkt" (only-in "spelling.rkt")   ; which has prose
         "markdown-look.rkt" "markdown-parse.rkt")
(provide markdown-kind add-markdown-kind!)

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
(define (look-of record) (hash-ref (document-record-derived record) 'markdown-look #f))
;; The outline is asked at every key, so it has a set of its own, which is small. Until that is there the look has them too.
(define (headings-of record) (or (hash-ref (document-record-derived record) 'markdown-headings #f) (look-of record)))

;; The look of a value, which both of what is computed from it ask for at about the same time: the last one is kept.
(define last-look (box (cons (make-weak-box #f) #f)))      ; (cons (weak-box text) promise)
(define (look-now value)
  (define text (document-text value))
  (let again ()
    (define last (unbox last-look))
    (cond
      [(eq? (weak-box-value (car last)) text) (force (cdr last))]
      [else
       (define its (cons (make-weak-box text) (delay/sync (formatted-look (parsed value)))))
       (if (box-cas! last-look last its) (force (cdr its)) (again))])))

;; Until the first look is there the text shows as it is.
(define ((shown-by look->source) record)
  (define look (look-of record))
  (if (decoration-set? look) (list (look->source look)) '()))

;; What spelling does not look at: code, where links go, tags, HTML, front matter and the marks themselves, and an address that stands as it is.
(define not-prose '(code code-block link-dest wiki-link tag html front-matter markup footnote))

(define (add-markdown-kind!)
  (register! 'kind-words 'markdown (kind-words (lambda (modes) (if (memq 'markdown-source modes) "Markdown Source" "Markdown")) "Markdown notes" #f 10))
  (register! 'document-kind 'markdown markdown-kind)
  (void (register! 'derived 'markdown-look (derived look-now 40) #:scope (in-kind 'markdown)
                   #:doc "How the note looks when formatted: styles, and what is shown in place of the marks."))
  (void (register! 'derived 'markdown-headings (derived (lambda (value) (heading-marks (look-now value))) 40) #:scope (in-kind 'markdown)
                   #:doc "What of the note's look its headings have."))
  ;; The outline reads those, so it costs no parse and its places move with the text.
  (register! 'text-outline 'markdown
             (lambda (record)
               (define marks (headings-of record))
               (if (decoration-set? marks) (map (lambda (h) (apply outline-entry h)) (look-headings marks (document-text (document-record-value record)))) '()))
             #:scope (in-kind 'markdown))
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
  (void))
