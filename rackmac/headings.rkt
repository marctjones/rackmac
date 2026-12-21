#lang racket/base
;; A document's heading outline: `doc-heading`s (level 1-6, span, plain text), in document order.
;; The struct is every format's: Word, Docling and the structure outline build it. Markdown's walk
;; of its own parse is the Markdown library's (rackmac-markdown/headings.rkt), not this module's.
;;
;; Headings are also a Language capability (#916 (old text-first surfaces design §8); DESIGN.md §1,
;; who owns the shared files): a Language registers a provider, a function from a tab (read through buffer-api.rkt) to its
;; `doc-heading`s, found through the Language's chain, so a child Language inherits its parent's.
;; The Docling mode and Word documents register their own. Each provider names the hook after which
;; its headings may have changed (its first argument the document); when it runs, so does
;; 'headings-changed, which the Outline listens to whatever the Language.
;;
;; A Language with no headings provider has its structure's outline (buffer-api.rkt's
;; buffer-structure and structure-outline; TEXT-ENGINE-DESIGN §4.5, S4 #561): Markdown's is its
;; top-level headings, on either engine and in either view, with no parse of the Outline's own.
;; A Language whose structure is paragraphs has none.
(require racket/class racket/list racket/string "mode.rkt" "hook.rkt" "owner.rkt"
         (only-in "buffer-api.rkt" buffer-structure structure-outline structure-provider-for
                  paragraph-structure-provider text-buffer? text-engine-buffer?
                  structure-heading-level structure-heading-from structure-heading-to structure-heading-text))
(provide (struct-out doc-heading)
         register-headings-provider! headings-provider-for buffer-headings structure-headings)

;; level: 1-6. start/end: the heading's span, as offsets into the document text (the numbers the
;; selection and the seam's positions use). text: its plain text.
(struct doc-heading (level start end text) #:transparent)

;; ---- the capability ---------------------------------------------------------------------------

(define providers (make-hasheq))   ; Language name -> provider (document -> (listof doc-heading))

(define (register-headings-provider! lang provider #:refresh-on [refresh-on 'text-changed])
  (unless (symbol? lang) (raise-argument-error 'register-headings-provider! "symbol?" lang))
  (unless (procedure? provider) (raise-argument-error 'register-headings-provider! "procedure?" provider))
  (define old (hash-ref providers lang #f))
  (define (relay doc . _) (run-hook 'headings-changed doc))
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

;; The headings of `doc`'s structure, as doc-headings; '() when it has none.
(define (structure-headings doc)
  (cond
    [(not (structure-outlined? doc)) '()]
    [else
     (for/list ([h (in-list (structure-outline (buffer-structure doc)))])
       (doc-heading (structure-heading-level h) (structure-heading-from h) (structure-heading-to h)
                    (structure-heading-text h)))]))

;; When a structure's headings may have changed. An engine tab's structure field is updated with its
;; text, so 'text-changed is enough; a change of Markdown view (Formatted, Source) asks again.
(add-hook! 'text-changed
           (lambda (doc) (when (and (text-engine-buffer? doc) (structure-outlined? doc)) (run-hook 'headings-changed doc))))
(add-hook! 'note-view-changed
           (lambda (doc) (when (structure-outlined? doc) (run-hook 'headings-changed doc))))
