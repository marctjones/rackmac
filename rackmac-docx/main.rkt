#lang racket/base
;; Public API of rackmac-docx (docs/RICH-DOCUMENTS-DESIGN.md §2): open a .docx into the model,
;; read its text in each revision view, its effective formatting, numbering labels (§3.2) and comments, accept and
;; reject tracked changes (§3.3), compare two versions into a redline (§1), save it with the
;; round-trip guarantee of §2.3. Structs
;; are exported plainly; contracts sit on the functions at the collection boundary.
(require racket/contract/base "xml.rkt" "package.rkt" "model.rkt" "revisions.rkt" "normalize.rkt" "compare.rkt" "numbering.rkt" "comments.rkt" "styles.rkt" "projection.rkt" "content.rkt" "protection.rkt" "report.rkt" "fields.rkt" "contents.rkt" "footnotes.rkt" (only-in "pictures.rkt" with-picture with-picture-width with-picture-description) "terms.rkt" "leftovers.rkt" "headers.rkt" "signatures.rkt" (except-in "sections.rkt" with-pages without-section-break section-number-at text-width section-start/c with-blocks section-elements with-section-elements with-section-child without-section-children own-references references-in-effect)
         (only-in "references.rkt" with-changes-answered with-reference with-references-updated old-references) "scrub.rkt" "ops.rkt" "comment-ops.rkt" "track.rkt" "page.rkt" "format.rkt"
         (except-in "text.rkt" run-properties alignment highlights paragraph-looks with-a-paragraph note-blocks) "looks.rkt" "plain.rkt" "write.rkt" (only-in "objects.rkt" what-label what-status))

(define loc/c (cons/c string? exact-nonnegative-integer?))
(define range/c (cons/c loc/c loc/c))
(define target/c (or/c string? (listof string?) range/c))

(provide docx-to-send selection-format paragraph-state toggle-run-format set-alignment change-indent set-line-spacing toggle-space
         style-id-for paragraph-style-ids set-paragraph-style list-kind-of toggle-list change-list-level set-hyperlink hyperlink-at (struct-out para-state)
         (struct-out docx) (struct-out para) (struct-out tbl) (struct-out row) (struct-out cell)
         (struct-out run) (struct-out rev) (struct-out wrap)
         (struct-out x) (struct-out xcomment) (struct-out xpi)
         rev-author rev-date rev-id (struct-out revision) (struct-out label) (struct-out comment)
         (struct-out formatting) toggle-props
         (struct-out projection) (struct-out para-view) (struct-out table-view) (struct-out island-view)
         (struct-out span) (struct-out anchored-comment) (struct-out suggestion)
         object-char line-break-char page-break-char what-label what-status
         (struct-out content-item) (struct-out protection) override-warning
         (struct-out edit-state) (struct-out changes) (struct-out exn:fail:docx-op) no-changes
         (struct-out page-geometry) default-page-geometry
         (struct-out word-text) docx->text docx-adds-spaces? note-label docx-footnotes docx-with-text plain-docx-bytes
         with-changes-answered with-all-answered changes-in? with-reference with-references-updated old-references with-footnote with-note-changed with-footnote-texts with-picture with-picture-width with-picture-description with-contents with-contents-updated without-contents (struct-out defined-term) defined-terms without-leftovers
         (struct-out page) docx-pages with-pages with-section-break without-section-break with-page-break (struct-out story) docx-stories docx-even-pages? with-story with-story-text with-first-page with-own-stories with-page-numbers with-story-picture docx-story-picture with-story-picture-width with-story-picture-description docx-page-starts with-page-start with-signatures
         docx-definitions docx-style-looks docx-list-look docx-list-kind docx-bullets docx-labels
         (struct-out cell-view) (struct-out story-view) (struct-out note-view) (struct-out field) (struct-out theme)
         (contract-out
          [open-docx (->* ((or/c path-string? bytes? pkg?)) (#:read-before? any/c) docx?)]   ; read-before?: as read-package has it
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
          [docx-projection (->* (docx?) (#:cache any/c) projection?)]
          [make-projection-cache (-> any/c)]
          [projection-paragraphs (-> list? (listof para-view?))]
          [docx-report (-> docx? (listof content-item?))]
          [report-warnings (-> (listof content-item?) (listof content-item?))]
          [content-item-message (-> content-item? string?)]
          [docx-protection (-> docx? protection?)]
          [protection-reasons (-> protection? (listof string?))]
          [protection-only-to-read (-> protection? (or/c #f (list/c string? boolean?)))]
          [tracked-only? (-> protection? boolean?)]
          [protection-restriction (-> protection? (or/c #f (list/c string? boolean?)))]
          [protection-opened-by? (-> docx? string? (or/c #t #f 'unknown))]
          [remove-protection-parts (->* (docx?) (#:track-revisions (or/c 'keep 'on 'off)) list?)]
          [track-revisions-parts (-> docx? boolean? list?)]
          [docx->package (->* (docx?) (#:force? boolean? #:parts list?) pkg?)]
          [docx-page-geometry (-> docx? page-geometry?)]
          [docx-fields (-> docx? (listof field?))]
          [update-fields (->* (docx?) (#:track (or/c #f (cons/c string? string?))) (values docx? list? list?))]
          [make-edit-state (-> docx? edit-state?)]
          [edit-state-can-undo? (-> edit-state? boolean?)]
          [edit-state-can-redo? (-> edit-state? boolean?)]
          [edit-state->package (-> edit-state? pkg?)]
          [edit-state->bytes (-> edit-state? bytes?)]
          [paragraph-length (-> para? exact-nonnegative-integer?)]
          [insert-text (-> edit-state? loc/c string? (values edit-state? changes?))]
          [delete-range (-> edit-state? range/c (values edit-state? changes?))]
          [split-paragraph (-> edit-state? loc/c (values edit-state? changes?))]
          [join-paragraphs (-> edit-state? string? (values edit-state? changes?))]
          [set-run-property (-> edit-state? range/c symbol? any/c (values edit-state? changes?))]
          [set-paragraph-property (-> edit-state? target/c symbol? any/c (values edit-state? changes?))]
          [apply-style (-> edit-state? target/c string? (values edit-state? changes?))]
          [set-list-level (-> edit-state? target/c (or/c #f exact-nonnegative-integer?) (or/c #f exact-nonnegative-integer?)
                              (values edit-state? changes?))]
          [add-comment (->* (edit-state? range/c string? #:author string?) (#:initials string? #:date string?)
                            (values edit-state? changes?))]
          [reply-to-comment (->* (edit-state? string? string? #:author string?) (#:initials string? #:date string?)
                                 (values edit-state? changes?))]
          [set-comment-done (-> edit-state? string? boolean? (values edit-state? changes?))]
          [edit-comment (-> edit-state? string? string? (values edit-state? changes?))]
          [delete-comment (-> edit-state? string? (values edit-state? changes?))]
          [accept (-> edit-state? (or/c 'all (cons/c 'author string?) range/c) (values edit-state? changes?))]
          [reject (-> edit-state? (or/c 'all (cons/c 'author string?) range/c) (values edit-state? changes?))]
          [undo (-> edit-state? (values edit-state? changes?))]
          [redo (-> edit-state? (values edit-state? changes?))]
          [edit-group (-> edit-state? (-> edit-state? (values edit-state? changes?)) (values edit-state? changes?))]
          [merge-changes (-> changes? changes? changes?)]
          [set-tracking (-> edit-state? (or/c #f hash?) edit-state?)]
          [tracking-handlers (-> (or/c string? (-> any/c)) hash?)]
          [merge-last-undo (-> edit-state? edit-state?)]
          [commit-docx (-> edit-state? docx? (values edit-state? changes?))]
          [call-with-id-source (-> docx? (-> any) any)]))
