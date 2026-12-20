#lang racket/base
;; Markdown's structure provider (TEXT-ENGINE-DESIGN §4.5, S1): rackmac-markdown's pure reparse, its
;; tree and its outline, registered for markdown-mode. Moved out of text-engine/structure.rkt by the
;; Markdown out-of-core cut: the engine keeps the registry and the paragraph provider, and this module,
;; Markdown's, registers into it (with owner undo). lang-markdown-engine.rkt requires it. The engine's
;; Markdown passes (text-engine/md-engine-*) know this provider by its name, 'markdown, not by binding.
;;
;; The tree is the parse and its outline. One memo per document (§4.5 item 3): content-keyed, so a hit
;; is right whichever state asks. The outline is made here, on the thread applying the transaction,
;; because a heading's plain text forces its lazy inline parse, which writes to the memo; a worker then
;; reads only immutable block-level fields and the outline.
(require racket/string
         "../../text-lib.rkt"
         (only-in "../../text-engine/structure.rkt" make-structure-provider register-structure-provider!
                  structure-report structure-heading structure-heading-from structure-heading-to)
         (only-in "../../../rackmac-markdown/headings.rkt" inlines->text)
         (prefix-in md: "../../../rackmac-markdown/main.rkt"))
(provide markdown-structure-provider)

(struct md-tree (doc outline))

(define (md-outline doc)
  ;; Top-level headings only, as headings.rkt and the Outline commands see them (#413).
  (for/list ([b (in-list (md:document-children doc))] #:when (md:heading? b))
    (structure-heading (md:heading-level b) (md:block-start b) (md:block-end b)
                       (string-trim (inlines->text (md:block-inlines b))))))

(define (md-parse memo t)
  (define s (text->string t))
  (define-values (doc rep) (md:reparse #f "" s (md:edit 0 0 s) memo))
  (md-tree doc (md-outline doc)))

(define (md-update memo old-tree old-text new-text cs)
  (define old-doc (md-tree-doc old-tree))
  (define old-s (md:document-text old-doc))
  (define reps (changes-replacements cs))
  ;; the new string from the old one and the replacements: one copy into a string made at its
  ;; size, much cheaper than reading the rope (F1: half the cost of building it with substring and
  ;; string-append, which copy everything twice)
  (define new-s
    (let ([new-s (make-string (text-length new-text))])
      (let loop ([rs reps] [at 0] [to 0])
        (cond
          [(null? rs) (string-copy! new-s to old-s at) new-s]
          [else
           (define r (car rs))
           (string-copy! new-s to old-s at (car r))
           (define to* (+ to (- (car r) at)))
           (string-copy! new-s to* (caddr r))
           (loop (cdr rs) (cadr r) (+ to* (string-length (caddr r))))]))))
  (define e (md:covering-edit (for/list ([r (in-list reps)]) (md:edit (car r) (cadr r) (caddr r))) new-s))
  (define-values (doc rep) (md:reparse old-doc old-s new-s e memo))
  (values (md-tree doc (md-outline-after (md-tree-outline old-tree) doc rep cs (md:edit-start e) (md:edit-end e)))
          (structure-report (md:change-report-ranges rep) (md:change-report-structure-changed? rep) rep)))

;; The old outline, shifted, when no top-level heading can have changed: the block sequence is the
;; old one, the reference definitions too, no heading's inlines changed, and the change [es, ee]
;; touches no heading. Otherwise made again (a heading's inline parse is a memo hit when unchanged).
(define (md-outline-after old doc rep cs es ee)
  (if (and (not (md:change-report-structure-changed? rep))
           (not (md:change-report-refmap-changed? rep))
           (not (ormap md:heading? (md:change-report-inline-changed rep)))
           (for/and ([h (in-list old)]) (or (< (structure-heading-to h) es) (> (structure-heading-from h) ee))))
      (for/list ([h (in-list old)])
        (if (< (structure-heading-to h) es)
            h
            (struct-copy structure-heading h
                         [from (changes-map-pos cs (structure-heading-from h) #:side 'after)]
                         [to (changes-map-pos cs (structure-heading-to h) #:side 'after)])))
      (md-outline doc)))

(define (md-kind b)
  (cond
    [(md:document? b) 'document] [(md:heading? b) 'heading] [(md:paragraph? b) 'paragraph]
    [(md:list-block? b) 'list] [(md:list-item? b) 'list-item] [(md:block-quote? b) 'block-quote]
    [(md:code-block? b) 'code-block] [(md:html-block? b) 'html-block]
    [(md:thematic-break? b) 'thematic-break] [(md:link-ref-def? b) 'link-reference-definition]
    [(md:table? b) 'table] [(md:table-cell? b) 'table-cell] [(md:front-matter? b) 'front-matter]
    [else 'block]))

(define (md-children b)
  (cond
    [(md:document? b) (md:document-children b)]
    [(md:block-quote? b) (md:block-quote-children b)]
    [(md:list-block? b) (md:list-block-children b)]
    [(md:list-item? b) (md:list-item-children b)]
    [(md:table? b) (append (md:table-head b) (apply append (md:table-rows b)))]
    [else '()]))

(define markdown-structure-provider
  (make-structure-provider 'markdown
                           #:parse md-parse #:update md-update
                           #:root md-tree-doc #:kind md-kind
                           #:range (lambda (b) (cons (md:block-start b) (md:block-end b)))
                           #:children md-children
                           #:outline md-tree-outline
                           #:make-memo (lambda () (md:make-parse-memo #:extensions md:all-extensions))))

(register-structure-provider! 'markdown-mode markdown-structure-provider)
