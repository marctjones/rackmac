#lang racket/base
;; Public API of rackmac-docx (docs/RICH-DOCUMENTS-DESIGN.md §2): open a .docx into the model,
;; read its text in each revision view, save it with the round-trip guarantee of §2.3. Structs
;; are exported plainly; contracts sit on the functions at the collection boundary.
(require racket/contract/base "xml.rkt" "package.rkt" "model.rkt")

(provide (struct-out docx) (struct-out para) (struct-out tbl) (struct-out row) (struct-out cell)
         (struct-out run) (struct-out rev) (struct-out wrap)
         (struct-out x) (struct-out xcomment) (struct-out xpi)
         rev-author rev-date rev-id
         (contract-out
          [open-docx (-> (or/c path-string? bytes? pkg?) docx?)]
          [docx-with-body (-> docx? list? docx?)]
          [docx->bytes (->* (docx?) (#:force? boolean?) bytes?)]
          [save-docx! (->* (docx? path-string?) (#:force? boolean?) void?)]
          [document-text (->* (docx?) (#:view (or/c 'accepted 'original 'all)) string?)]
          [para-text (->* (para?) (#:view (or/c 'accepted 'original 'all)) string?)]
          [para-mark-revision (-> para? (or/c #f 'ins 'del 'moveFrom 'moveTo))]
          [all-paragraphs (-> list? (listof para?))]))
