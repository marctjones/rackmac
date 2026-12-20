#lang racket/base
;; The format registry (docs/TABULAR-MODE-DESIGN.md §3.2): each format a table can be read from and written
;; to, what it can hold (its capabilities), what saving a given table in it would lose, and the two commands
;; that write a table in a chosen format: Save As… (the document goes on as that file) and Export… (a copy).
;; Pure (no GUI, no file access): the host asks the person, reads and writes the bytes, and binds the file.
;;
;;   (find-format 'csv)  (format-for-path "matters.tsv")  (registered-formats)
;;   (register-table-format! fmt) -> void; an extension's format, removed again when the extension unloads
;;   (format-losses t fmt)        -> '() or a list of sentences: exactly what would be lost
;;   (loss-message t fmt)         -> #f, or one paragraph for the Save / Cancel sheet
;;   (export-table t fmt)         -> a `saved`; the table is not touched
;;   (save-table-as! t fmt #:confirm ask) -> a `saved`, or #f if the person cancelled; the table is rebased
;;                                   onto what was written (so untouched rows are verbatim in the next save)
;;
;; Nothing is lost silently and nothing is refused that the person can decide (decision 13): a table with
;; merged cells saved as CSV lists them before anything is written, and the writer then does what the list said.
;;
;; The registry starts empty: each format joins with `register-table-format!` from the extension that owns its reader
;; (Tables: CSV, TSV, semicolon; Markdown: pipe tables; Docling: its own). No format library is required here (F9).
(require racket/list racket/string
         "model.rkt" "../owner.rkt")
(provide (struct-out capabilities) (struct-out table-format) (struct-out saved)
         registered-formats register-table-format! find-format format-for-path format-capabilities
         format-losses loss-message
         read-format write-format export-table save-table-as!)

;; What a format can hold. header-rows: 'first (the first row only, by convention), 'one (exactly one) or 'any.
(struct capabilities (merged-cells header-rows row-headers row-sections alignment line-breaks caption byte-exact)
  #:transparent)

;; reader: (text extension) -> (values table problem-message-or-#f). writer: table -> (values text slice-or-#f).
;; rebase: #f, or (table text slice) -> void, pointing the table at the text just written.
(struct table-format (key name extensions capabilities reader writer rebase))

;; What a write produced. losses: the sentences the person confirmed. rebased?: the table now says it is the
;; text written (so the host need not read the file back).
(struct saved (text losses rebased?) #:transparent)

;; ---- the formats are registered by the extensions that own their readers (Tables: CSV, TSV, semicolon; Markdown: pipe tables)

;; The formats, in the order they were registered.
(define formats '())
(define (registered-formats) formats)

;; Adds `fmt` after the others; one with the same key is replaced. While an extension loads, its unload takes
;; `fmt` out again (owner undo).
(define (register-table-format! fmt)
  (unless (table-format? fmt) (raise-argument-error 'register-table-format! "table-format?" fmt))
  (define key (table-format-key fmt))
  (set! formats (append (filter (lambda (f) (not (eq? (table-format-key f) key))) formats) (list fmt)))
  (register-undo! 'table-format (lambda () (set! formats (remq fmt formats)))))

(define (find-format key) (findf (lambda (f) (eq? (table-format-key f) key)) formats))
(define (format-capabilities key) (table-format-capabilities (find-format key)))

;; The format whose extension ends the file name ("a.docling.json" before "a.json"), or #f.
(define (format-for-path path)
  (define name (string-downcase (let-values ([(base n dir?) (split-path path)]) (path->string* n))))
  (define candidates
    (for*/list ([f (in-list formats)] [e (in-list (table-format-extensions f))]
                #:when (string-suffix? name (string-append "." e)))
      (cons (string-length e) f)))
  (and (pair? candidates) (cdr (argmax car candidates))))
(define (path->string* p) (if (path? p) (path->string p) (format "~a" p)))

;; ---- what saving would lose ----------------------------------------------------------------------

(define (plural n one many) (format "~a ~a" n (if (= n 1) one many)))

;; Cells of the table that carry Docling's flags: only rows with no source of their own, or edited ones, can.
(define (flag-count t pred)
  (for*/sum ([i (in-range (table-nrows t))]
             [r (in-value (table-row t i))]
             #:when (or (not (row-src r)) (row-edited? r))
             [c (in-range (table-ncols t))])
    (if (pred (table-cell t i c)) 1 0)))

;; (listof (cons what sentence)): `what` names the capability for the "can't hold" sentence.
(define (loss-items t fmt)
  (define caps (table-format-capabilities fmt))
  (define merges (table-merges t))
  (define cap (let ([c (table-meta-ref t 'caption)]) (and (string? c) (positive? (string-length c)) c)))
  (define aligned (for/sum ([c (in-vector (table-columns t))]) (if (column-align c) 1 0)))
  (define h (table-header-rows t))
  (filter values
          (list
           (and (not (capabilities-merged-cells caps)) (pair? merges)
                (cons "merged cells"
                      (format "~a will be saved unmerged, with their text in the first cell."
                              (plural (length merges) "merged cell" "merged cells"))))
           (and (memq (capabilities-header-rows caps) '(first one)) (> h 1)
                (cons "header rows beyond the first"
                      (format "~a will be saved as one header row followed by ordinary rows." (plural h "header row" "header rows"))))
           (and (eq? (capabilities-header-rows caps) 'one) (zero? h) (> (table-nrows t) 0)
                (cons "a table without a header row"
                      "The first row will be saved as the header row."))
           (and (not (capabilities-row-headers caps))
                (let ([n (flag-count t cell-row-header?)])
                  (and (> n 0) (cons "row headers" (format "~a will be saved as ordinary cells." (plural n "row header" "row headers"))))))
           (and (not (capabilities-row-sections caps))
                (let ([n (flag-count t cell-row-section?)])
                  (and (> n 0) (cons "section rows" (format "~a will be saved as ordinary cells." (plural n "section row cell" "section row cells"))))))
           (and (not (capabilities-alignment caps)) (> aligned 0)
                (cons "column alignment"
                      (format "~a will lose ~a." (plural aligned "column" "columns") "its alignment")))
           (and (not (capabilities-caption caps)) cap
                (cons "the caption" "The caption will not be saved.")))))

(define (format-losses t fmt) (map cdr (loss-items t fmt)))

(define (join-and items)
  (cond [(null? items) ""]
        [(null? (cdr items)) (car items)]
        [else (string-append (string-join (drop-right items 1) ", ") " and " (last items))]))

;; One paragraph for the sheet before saving: what the format can't hold, then what happens to each; #f when
;; nothing would be lost.
(define (loss-message t fmt)
  (define items (loss-items t fmt))
  (and (pair? items)
       (string-append (format "~a can't hold ~a. " (table-format-name fmt) (join-and (map car items)))
                      (string-join (map cdr items) " "))))

;; ---- reading and writing -------------------------------------------------------------------------

;; (values table problem): problem is #f or a sentence fit to show.
(define (read-format fmt text #:extension [ext #f]) ((table-format-reader fmt) text ext))
;; (values text slice): slice is what `table-rebase!` takes, or #f for a format that has none.
(define (write-format fmt t) ((table-format-writer fmt) t))

;; Export…: a copy in the chosen format. Leaves the table, and whatever file it is bound to, alone. The
;; losses are listed so the host can tell the person; the host asks first with `loss-message`.
(define (export-table t fmt)
  (define-values (text slice) (write-format fmt t))
  (saved text (format-losses t fmt) #f))

;; Save As…: writes the table in the chosen format. When something would be lost, `confirm` is called with the
;; message and must return true to go on; with no `confirm` a lossy save is not made and the result is #f.
;; A lossless save in a format that reports row slices (the delimited ones) rebases the table onto the text, so
;; the document goes on as that file and its untouched rows are verbatim in the next save. A lossy save does
;; not: the table in memory still holds what the file does not, so the host reads the file's text back with
;; `read-format` and carries on with that. The host writes `saved-text` to the file.
(define (save-table-as! t fmt #:confirm [confirm #f])
  (define msg (loss-message t fmt))
  (cond
    [(and msg (not (and confirm (confirm msg)))) #f]
    [else
     (define-values (text slice) (write-format fmt t))
     (define rebase (table-format-rebase fmt))
     (define lossless? (not msg))
     ;; A lossy save is read back by the host (`read-format`) rather than rebased: the table in memory still
     ;; has what the file does not.
     (define rebased? (and rebase slice lossless? (begin (rebase t text slice) #t)))
     (saved text (format-losses t fmt) rebased?)]))
