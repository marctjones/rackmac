#lang racket/base
;; Public API of rackmac-docx (docs/RICH-DOCUMENTS-DESIGN.md §2): open a .docx into the model,
;; read its text in each revision view, its effective formatting, numbering labels (§3.2) and comments, accept and
;; reject tracked changes (§3.3), compare two versions into a redline (§1), save it with the
;; round-trip guarantee of §2.3. Structs
;; are exported plainly; contracts sit on the functions at the collection boundary.
(require racket/contract/base "xml.rkt" "package.rkt" "model.rkt" "revisions.rkt" "normalize.rkt" "compare.rkt" "numbering.rkt" "comments.rkt" "styles.rkt" "projection.rkt" "content.rkt" "protection.rkt" "report.rkt" "fields.rkt" "scrub.rkt"
         (only-in "objects.rkt" what-label what-status))

(provide (struct-out docx) (struct-out para) (struct-out tbl) (struct-out row) (struct-out cell)
         (struct-out run) (struct-out rev) (struct-out wrap)
         (struct-out x) (struct-out xcomment) (struct-out xpi)
         rev-author rev-date rev-id (struct-out revision) (struct-out label) (struct-out comment)
         (struct-out formatting) toggle-props
         (struct-out projection) (struct-out para-view) (struct-out table-view) (struct-out island-view)
         (struct-out span) (struct-out anchored-comment) (struct-out suggestion)
         object-char line-break-char page-break-char what-label what-status
         (struct-out content-item) (struct-out protection) override-warning
         (struct-out cell-view) (struct-out story-view) (struct-out note-view) (struct-out field) (struct-out theme)
         (contract-out
          [open-docx (-> (or/c path-string? bytes? pkg?) docx?)]
          [docx-with-body (-> docx? list? docx?)]
          [docx->bytes (->* (docx?) (#:force? boolean?) bytes?)]
          [save-docx! (->* (docx? path-string?) (#:force? boolean?) void?)]
          [document-text (->* (docx?) (#:view (or/c 'accepted 'original 'all)) string?)]
          [para-text (->* (para?) (#:view (or/c 'accepted 'original 'all)) string?)]
          [para-mark-revision (-> para? (or/c #f 'ins 'del 'moveFrom 'moveTo))]
          [all-paragraphs (-> list? (listof para?))]
          [accept-all (-> list? list?)]
          [reject-all (-> list? list?)]
          [accept-by-author (-> list? string? list?)]
          [reject-by-author (-> list? string? list?)]
          [resolve-revisions (-> list? (-> symbol? list? (or/c 'accept 'reject #f)) (values list? exact-nonnegative-integer?))]
          [list-revisions (-> list? (listof revision?))]
          [normalize-blocks (-> list? list?)]
          [compare-docx (->* ((or/c docx? path-string? bytes?) (or/c docx? path-string? bytes?))
                             (#:author string? #:date string?) docx?)]
          [compare-files (->* (path-string? path-string? path-string?) (#:author string?) void?)]
          [docx-numbering-labels (->* (docx?) (#:view (or/c 'accepted 'original)) hash?)]
          [format-number (-> exact-integer? string? (or/c string? #f))]
          [docx-comments (-> docx? (listof comment?))]
          [comment-threads (-> (listof comment?) (listof (cons/c comment? (listof comment?))))]
          [docx-formatting (-> docx? formatting?)]
          [paragraph-format (-> formatting? para? hash?)]
          [run-format (-> formatting? para? run? hash?)]
          [docx-projection (-> docx? projection?)]
          [projection-paragraphs (-> list? (listof para-view?))]
          [docx-report (-> docx? (listof content-item?))]
          [report-warnings (-> (listof content-item?) (listof content-item?))]
          [content-item-message (-> content-item? string?)]
          [docx-protection (-> docx? protection?)]
          [protection-reasons (-> protection? (listof string?))]
          [remove-protection-parts (->* (docx?) (#:track-revisions (or/c 'keep 'on 'off)) list?)]
          [track-revisions-parts (-> docx? boolean? list?)]
          [docx->package (->* (docx?) (#:force? boolean? #:parts list?) pkg?)]
          [docx-fields (-> docx? (listof field?))]
          [update-fields (->* (docx?) (#:track (or/c #f (cons/c string? string?))) (values docx? list? list?))]
          [scrub-package (->* (docx?) (#:revisions (or/c 'keep 'accept 'reject) #:comments? boolean? #:authors? boolean?
                                      #:properties? boolean? #:custom-properties? boolean? #:rsids? boolean?)
                              (values pkg? (listof string?)))]))
