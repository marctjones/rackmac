#lang rackmac/part
;; Markdown as a kind of document: text, with a look computed from its grammar. The Markdown part registers it.
;;
;; The look is a decoration set that is computed in the background, and the one there is moves with each edit until
;; the next arrives.
(require rackmac/editor rackmac/shell rackmac/text
         (prefix-in md: rackmac/markdown)
         "markdown-look.rkt" "markdown-parse.rkt" "note.rkt")
(provide add-markdown-kind!)

(define (look-of record) (hash-ref (document-record-derived record) 'markdown-look #f))

;; Until the first look is there the text shows as it is.
(define ((shown-by look->source) record)
  (define look (look-of record))
  (if (decoration-set? look) (list (look->source look)) '()))

;; What spelling does not look at: code, where links go, tags, HTML, front matter and the marks themselves, and an address that stands as it is.
(define not-prose '(code code-block link-dest wiki-link tag html front-matter markup))

(define (add-markdown-kind!)
  (register! 'document-kind 'markdown
             (make-text-kind 'markdown #:files '("*.md" "*.markdown")
                             #:examples '("# A heading\n\n- **bold** and *italic*\n- [a link](notes.md)\n")
                             #:doc "Notes in Markdown: plain text whose marks say what is a heading, a list or a link."))
  (void (register! 'derived 'markdown-look (derived (lambda (value) (formatted-look (parsed value))) 40) #:scope here
                   #:doc "How the note looks when formatted: styles, and what is shown in place of the marks."))
  ;; The outline reads the look too, so it costs no parse and its places move with the text.
  (register! 'text-outline 'markdown
             (lambda (record)
               (define look (look-of record))
               (if (decoration-set? look) (map (lambda (h) (apply outline-entry h)) (look-headings look (document-text (document-record-value record)))) '()))
             #:scope here)
  (register! 'prose 'markdown
             (lambda (record from to)
               (for/list ([r (in-list (md:style-runs (parsed (document-record-value record)) #:start from #:end to))]
                          #:when (or (ormap (lambda (role) (memq role not-prose)) (md:run-roles r))
                                     (let ([node (md:run-node r)]) (and (md:link? node) (memq (md:link-kind node) '(literal autolink))))))
                 (list (md:run-start r) (md:run-end r) 'other))))
  ;; [[Note#Heading]] is the note of that name beside this one.
  (register! 'text-links 'markdown
             (lambda (record position)
               (define l (md:link-at (parsed (document-record-value record)) position))
               (and l (document-link (md:inline-start l) (md:inline-end l) (if (md:link? l) (md:link-dest l) (wiki-target l)) (md:inlines->text (list l)))))
             #:scope here)
  ;; The box of a task, which a click ticks. In Source it is three characters like others.
  (register! 'text-links 'markdown-boxes
             (lambda (record position)
               (define box (and (not (read-only-document? record)) (md:task-box-at (parsed (document-record-value record)) position)))
               (and box (pressed-link (car box) (cdr box) "" "" 'mark-done (list (car box)))))
             #:scope here)
  (register! 'text-links 'markdown-boxes (lambda (_record _position) #f) #:scope (in-mode 'markdown-source #:kind 'markdown))
  ;; One name in two scopes: where the mode is on its entry is the nearer, and stands in for the kind's.
  (register! 'text-decorations 'markdown (shown-by values) #:scope here)
  (register! 'text-decorations 'markdown (shown-by source-look) #:scope (in-mode 'markdown-source #:kind 'markdown))
  (register! 'mode 'markdown-source
             (mode-spec 'markdown-source "Markdown Source" "Shows every character of a note, with its marks." '(markdown)))
  (add-command! 'show-markdown-source "Show Markdown Source"
                "Shows the note with every mark, or formatted again."
                (lambda (ctx)
                  (let* ([view (context-view ctx)]
                         [its (view-of (signal-peek workspace-signal) view)]
                         [on? (and its (memq 'markdown-source (view-state-modes its)) #t)])
                    (arrange! (mode-change view 'markdown-source (not on?)))))
                #:applies in-note?))
