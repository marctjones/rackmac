#lang racket/base
;; How a format joins the flowing-text model (rackmac#730; owner decision D1, 2026-12-21: lenses, not
;; conversion). A format keeps its own tree, the only way to write a file back byte for byte, and
;; offers the model a lens over it:
;;
;;   get  tree -> a flow-view: the document, plus what the document cannot show (the losses), so the
;;        editor can say so instead of dropping it silently.
;;   put  the original tree and an edited document -> the new tree, changing only what the edit
;;        touched. A lens may have no put (Markdown is source-first, decision D2: its text is what is
;;        saved, and its lens is for import, export and conversion only).
;;
;; Capabilities say which edits put can write back: a lens that cannot keep revisions or comments
;; says so, and the editor offers that feature another way (a diff, a session-only comment).
;;
;; The laws a lens must keep (rackmac-lens's state-lens-law-failures checks them, rackmac#727):
;; GetPut, put of an unedited get gives the original tree back (equal?); PutGet, get after put gives
;; the edited document back (for documents the lens can show); and with the format's reader and
;; writer, an untouched file writes back byte for byte.
(require racket/contract/base "model.rkt")

(provide
 (struct-out flow-view) (struct-out flow-loss)
 flow-lens?
 (contract-out
  [flow-capabilities (listof symbol?)]
  [make-flow-lens (->* (#:name symbol? #:get (-> any/c flow-view?))
                       (#:put (or/c #f (-> any/c flow-doc? any/c))
                        #:capabilities (listof (apply or/c flow-capabilities)))
                       flow-lens?)]
  [flow-lens-name (-> flow-lens? symbol?)]
  [flow-lens-capabilities (-> flow-lens? (listof symbol?))]
  [flow-lens-can? (-> flow-lens? symbol? boolean?)]
  [flow-lens-get (-> flow-lens? any/c flow-view?)]
  [flow-lens-put (-> flow-lens? any/c flow-doc? any/c)]))

;; doc: the flow-doc. losses: (listof flow-loss).
(struct flow-view (doc losses) #:transparent)
;; node: the id of the node standing for what was lost (an island, the paragraph whose property it
;; was), or #f for the whole document. what: a symbol naming the kind of thing ('field-code,
;; 'section-properties ...). detail: a sentence for the person.
(struct flow-loss (node what detail) #:transparent)

;;   put            the lens writes edits back at all
;;   put-marks      character formatting (bold, italic, links ...)
;;   put-styles     paragraph roles and list properties
;;   put-structure  inserting, removing and moving blocks; tables
;;   put-comments   the annotation layer and its 'comment marks
;;   put-revisions  the revision layer and its 'revision marks
;;   put-notes      footnote bodies
;;   put-meta       the metadata layer
(define flow-capabilities
  '(put put-marks put-styles put-structure put-comments put-revisions put-notes put-meta))

(struct flow-lens (name getter putter capabilities))

(define (make-flow-lens #:name name #:get get #:put [put #f] #:capabilities [caps '()])
  (when (and (not put) (pair? caps))
    (raise-arguments-error 'make-flow-lens "a lens without put can have no put capabilities"
                           "capabilities" caps))
  (flow-lens name get put (if put (cons 'put (remq 'put caps)) '())))

(define (flow-lens-can? l cap) (and (memq cap (flow-lens-capabilities l)) #t))

(define (flow-lens-get l tree)
  (define v ((flow-lens-getter l) tree))
  (unless (flow-view? v) (raise-result-error (flow-lens-name l) "flow-view?" v))
  v)

(define (flow-lens-put l tree doc)
  (unless (flow-lens-putter l)
    (raise-arguments-error 'flow-lens-put "this lens has no put: its format is saved from its own source"
                           "lens" (flow-lens-name l)))
  ((flow-lens-putter l) tree doc))
