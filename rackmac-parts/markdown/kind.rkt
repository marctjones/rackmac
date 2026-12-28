#lang rackmac/part
;; Markdown as a kind of document (docs/KERNEL.md §3.3): text, with a look computed from its grammar.
;;
;; The look is a decoration set that is computed in the background, and the one there is moves with each edit until the next arrives.
(require racket/list rackmac/documents rackmac/editor rackmac/markdown rackmac/shell rackmac/text "look.rkt" "stands.rkt")
(provide add-kind!)

(define here (in-kind 'markdown))
(define in-source (in-mode 'markdown-source #:kind 'markdown))

(define (tree-of record) (parsed (document-record-value record)))
(define (made name record) (let ([its (hash-ref (document-record-derived record) name #f)]) (and (decoration-set? its) its)))
(define (look-of record) (made 'markdown-look record))

;; Until the first look is there the text shows as it is.
(define ((shown-by look->source) record)
  (define look (look-of record))
  (if look (list (look->source look)) '()))

;; What spelling does not look at: code, where links go, tags, HTML, front matter and the marks themselves, and an address that stands as it is.
(define not-prose '(code code-block link-dest wiki-link tag html front-matter markup footnote))

(define (add-kind!)
  (register! 'kind-words 'markdown (kind-words (lambda (modes) (if (memq 'markdown-source modes) "Markdown Source" "Markdown")) "Markdown notes" #f 10))
  (register! 'document-kind 'markdown
             (make-text-kind 'markdown #:parent 'text #:files '("*.md" "*.markdown")
                             #:examples '("" "# A heading\n\n- **bold** and *italic*\n- [a link](notes.md)\n")
                             #:doc "Notes in Markdown: plain text whose marks say what is a heading, a list or a link."))
  (register! 'derived 'markdown-look (derived (lambda (value) (let ([doc (parsed value)]) (formatted-look doc (stands-of doc)))) 40) #:scope here
             #:doc "How the note looks when formatted: styles, and what is shown in place of the marks.")
  (register! 'derived 'markdown-headings (derived (lambda (value) (headings-look (parsed value))) 40) #:scope here
             #:doc "What of the note's look its headings have.")
  ;; The outline is asked at every key, so it reads a set of its own, which is small, costs no parse, and moves with the text. Until that is there the look has the headings too.
  (register! 'text-outline 'markdown
             (lambda (record)
               (define marks (or (made 'markdown-headings record) (look-of record)))
               (if marks (map (lambda (h) (apply outline-entry h)) (look-headings marks (document-text (document-record-value record)))) '()))
             #:scope here)
  (register! 'prose 'markdown
             (lambda (record from to)
               (for/list ([r (in-list (md:style-runs (tree-of record) #:start from #:end to))]
                          #:when (or (ormap (lambda (role) (memq role not-prose)) (md:run-roles r))
                                     (let ([node (md:run-node r)]) (and (md:link? node) (memq (md:link-kind node) '(literal autolink))))))
                 (list (md:run-start r) (md:run-end r) 'other))))
  ;; [[Note#Heading]] is the note of that name beside this one.
  (register! 'text-links 'markdown
             (lambda (record position)
               (define l (link-at (tree-of record) position))
               (and l (document-link (md:inline-start l) (md:inline-end l) (if (md:link? l) (md:link-dest l) (wiki-target l)) (inlines->text (list l)))))
             #:scope here)
  ;; The box of a task, which a click ticks. In Source it is three characters like others.
  (register! 'text-links 'markdown-boxes
             (lambda (record position)
               (define box (and (not (read-only-document? record)) (md:task-box-at (tree-of record) position)))
               (and box (pressed-link (car box) (cdr box) "" "" 'mark-done (list (car box)))))
             #:scope here)
  (register! 'text-links 'markdown-boxes (lambda (_record _position) #f) #:scope in-source)
  ;; One name in two scopes: where the mode is on its entry is the nearer, and stands in for the kind's.
  (register! 'text-decorations 'markdown (shown-by values) #:scope here)
  (register! 'text-decorations 'markdown (shown-by source-look) #:scope in-source)
  (register! 'mode 'markdown-source (mode-spec 'markdown-source "Markdown Source" "Shows every character of a note, with its marks." '(markdown)))
  ;; Of any other kind of document it is there too, so that the View menu has it dimmed.
  (for ([scope (in-list (list everywhere here))] [applies (in-list (list (lambda (_ctx) #f) (lambda (ctx) (and (context-view ctx) #t))))])
    (register! 'command 'show-markdown-source
               (make-command 'show-markdown-source (lambda (ctx) (void (run-named-command 'switch-mode ctx 'markdown-source)))
                             #:title "Show Markdown Source" #:help "Shows the note with every mark, or formatted again." #:applies applies)
               #:scope scope)))
