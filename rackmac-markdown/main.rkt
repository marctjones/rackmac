#lang racket/base
;; Public API (design §6.2), the slice built so far: parsing, the parser object with its inline
;; memo and change report (mdlib-parser), `block-inlines`, what the editor consumes --
;; `style-runs`, `markup-tokens`, `block-layouts`, `block-at` (mdlib-runs) -- the HTML renderer,
;; line/column conversion, and the token-based edit operations (mdlib-edits, edits.rkt).
(require racket/contract/base
         "ast.rkt" "blocks.rkt" "edits.rkt" "html.rkt" "inlines.rkt" "parser.rkt" "runs.rkt" "serialize.rkt"
         (rename-in "lines.rkt"
                    [offset->line+col offset->line+col/index]
                    [line+col->offset line+col->offset/index]))

(provide (all-from-out "ast.rkt")
         leaf-block?
         parser? parse-memo? (struct-out change-report)
         (struct-out run) (struct-out layout) style-roles
         (contract-out
          [parse-document (->* (string?) (#:extensions extension-set?) document?)]
          [make-parser (->* () (#:extensions extension-set?) parser?)]
          [parser-parse! (-> parser? string? document?)]
          [parser-reparse! (-> parser? string? edit? (values document? change-report?))]
          [parser-document (-> parser? (or/c document? #f))]
          ;; the pure reparse (TEXT-ENGINE-DESIGN §4.5, #551): from any old document made through
          ;; the memo, not only the last one; old-document #f gives a full report
          [make-parse-memo (->* () (#:extensions extension-set?) parse-memo?)]
          [parse-memo-extensions (-> parse-memo? extension-set?)]
          [reparse (-> (or/c document? #f) string? string? edit? parse-memo?
                       (values document? change-report?))]
          [covering-edit (-> (listof edit?) string? edit?)]
          [document-blocks (-> document? (listof block?))]
          [block-inlines (-> leaf-block? (listof inline?))]
          [block-at (-> document? exact-nonnegative-integer? (or/c block? #f))]
          [style-runs (->* (document?) (#:start exact-nonnegative-integer? #:end exact-nonnegative-integer?)
                           (listof run?))]
          [markup-tokens (->* (document?) (#:start exact-nonnegative-integer? #:end exact-nonnegative-integer?)
                              (listof token?))]
          [block-layouts (-> document? (listof layout?))]
          [document->html (->* (document?) (#:unsafe? boolean?
                                             #:resolve-wiki (-> string? (or/c string? #f) string?))
                               string?)]
          [document->markdown (-> document? string?)]
          [offset->line+col (-> document? exact-nonnegative-integer?
                                 (values exact-nonnegative-integer? exact-nonnegative-integer?))]
          [line+col->offset (-> document? exact-nonnegative-integer? exact-nonnegative-integer?
                                exact-nonnegative-integer?)]
          ;; edit operations (edits.rkt): edits sorted, non-overlapping, offsets into the old text
          [apply-edits (-> string? (listof edit?) string?)]
          ;; sorted by (start, end), insertions at one point merged, no-ops (an edit whose text
          ;; equals what it replaces) dropped; overlap raises. Exported for the app's patch
          ;; library (rackmac/patch.rkt), so every grammar's edits are normalized the same way.
          [normalize-edits (-> string? (listof edit?) (listof edit?))]
          [map-position (->* ((listof edit?) exact-nonnegative-integer?) ((or/c 'after 'before))
                             exact-nonnegative-integer?)]
          [toggle-emphasis-edits (-> document? exact-nonnegative-integer? exact-nonnegative-integer?
                                     (or/c 'emph 'strong 'strike 'code)
                                     (values (listof edit?) exact-nonnegative-integer? exact-nonnegative-integer?))]
          [set-heading-level-edits (-> document? exact-nonnegative-integer? exact-nonnegative-integer?
                                       (integer-in 0 6) (listof edit?))]
          [toggle-list-edits (-> document? exact-nonnegative-integer? exact-nonnegative-integer?
                                 (or/c 'bullet 'ordered 'task) (listof edit?))]
          [toggle-quote-edits (-> document? exact-nonnegative-integer? exact-nonnegative-integer? (listof edit?))]
          [list-enter-edits (-> document? exact-nonnegative-integer?
                                (values (or/c #f (listof edit?)) (or/c #f exact-nonnegative-integer?)))]
          [indent-list-edits (-> document? exact-nonnegative-integer? exact-nonnegative-integer? (listof edit?))]
          [outdent-list-edits (-> document? exact-nonnegative-integer? exact-nonnegative-integer? (listof edit?))]
          [toggle-task-edits (-> document? exact-nonnegative-integer? (listof edit?))]
          [set-task-edits (-> document? exact-nonnegative-integer? (or/c 'open 'done 'cancelled) (listof edit?))]
          ;; one front-matter field, read and set on TEXT (edits.rkt); the edit is into `text`
          [front-matter-field (-> string? string? (or/c string? #f))]
          [front-matter-field-edit (-> string? string? string? edit?)]))

;; The keyword lists are the `heading-keywords` and `date-keywords` parameters' values now.
(define (parse-document text #:extensions [extensions no-extensions])
  (parse-blocks text #:extensions extensions))

(define (document-blocks doc) (document-children doc))

;; A block with inline content: paragraphs, headings, and table cells (mdlib-ext).
(define (leaf-block? b) (or (paragraph? b) (heading? b) (table-cell? b)))

;; The block's inline nodes with absolute (document) offsets, parsed and relocated on first
;; request and cached on the block (design §1.3).
(define (block-inlines b)
  (cell-inlines (cond [(paragraph? b) (paragraph-inlines b)] [(heading? b) (heading-inlines b)]
                      [else (table-cell-inlines b)])))

(define (offset->line+col doc offset)
  (offset->line+col/index (document-line-index doc) offset))

(define (line+col->offset doc line col)
  (line+col->offset/index (document-line-index doc) line col))
