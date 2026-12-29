#lang racket/base
;; A .docx document as a text with properties (docs/WORD-PROCESSOR.md, section 3): what an editor shows and changes, while the
;; package stays beside it. The names of the properties that Rally's text has too are Rally's, so that its text view draws them;
;; nothing here requires Rally. Every value is plain data that cannot change.
;;
;; Paragraphs. Each is a line, and what is said of it is on the "\n" that ends it, the last one's too. A line break inside
;; a paragraph is a "\n" as well, whose 'word-break is 'line, since a text view shows no other break as one: the paragraph ends at
;; the next "\n" without it.
;;
;; On characters:
;;   bold italic underline strike     #t
;;   link                             where it goes: an address, or "#name" for a place in the document
;;   heading                          1 to 6
;;   word-font word-size              a name; points
;;   word-color word-highlight        "#rrggbb"
;;   word-caps                        'all or 'small
;;   word-position                    'super or 'sub
;;   word-hidden word-moved           #t
;;   word-language                    the language it is in, such as "en-GB", or 'none where spelling is not to be checked. Not one of letter-keys: a change
;;                                    of it is no tracked change, and where a text says none the file keeps its own. What is typed gets that of the text beside it
;;   word-field                       the field's instruction, on its result
;;   inserted deleted                 (list author time); on a paragraph's break, of the break itself; on a row's, of the row
;;   word-was                         (list author time changed): a tracked change of the formatting. changed: a list of (key . value) with what each of
;;                                    these properties was where it was another, #f for none; on a paragraph's break, of the break's own letters
;;   (comment . id)                   (list author time words parent done?); parent: the id of the comment that it answers, or #f
;;   word-object                      (list what label detail), on one U+FFFC. A picture's detail is (list part width height
;;                                    description bytes), the bytes its file's, in whatever format that is; a chart's the same and two more, the bytes of the
;;                                    theme and of the colours that the chart brought with it, each #f for none; a note's (list number words). Of shapes and
;;                                    text boxes that can be drawn it is (list name width height name drawing 'drawing), a drawing of drawings.rkt as data
;;   foot                             on the mark of a footnote: which one of the file's it is, as Rally has it for what stands at a page's foot. docx-footnotes has
;;                                    the texts, in which the note's own number is a 'word-object that is a note-mark, without a detail
;;   word-break                       'page, on one U+000C
;; On all of a document whose changes are to be tracked: word-tracking, #t, or 'always when its author restricted it to that.
;; On all of one that is to be read and not changed until the person says so: only-to-read, as protection-only-to-read gives it. The program that shows it keeps
;; to that; here only a signed document cannot be changed.
;; On a paragraph's break:
;;   align indent-start indent-end indent-first space-before space-after     as Rally has them, in pixels: a point is 4/3 of one
;;   keep-with-next keep-together     #t, as Rally has them: no page ends between this paragraph and the next one, or inside it
;;   word-page-before                 #t on one that its own formatting starts a page with. Where else a page starts follows from 'word-break and 'word-section
;;   list-level                       from 1, on one that has a number or a bullet
;;   word-number                      (list list-id level label suffix), the label as it was when the file was read
;;   word-paragraph                   which one of the file's it is, or 'new for one made since. A break without it ends what write.rkt cannot
;;                                    change: what is in a content control or in a table in a cell, has a content control in it, or part of a field; and all of a
;;                                    document that is signed
;;   word-style                       the style's id
;;   word-spacing                     (list before after), twips or #f: the space round it that was chosen by hand since the file was read. The reader never says it
;;   word-shading word-borders word-line-spacing word-tabs        as styles.rkt gives them
;;   word-paragraph-was               as word-was, of the paragraph's style, number, alignment, indents and space. A number is (list list-id level)
;;   word-next                        what the break of a new paragraph after this one says, as a list of pairs, when its style asks for another style
;;   word-outline                     the paragraph's heading level, also where it has no words to be a 'heading
;;   word-section                     how the section after this paragraph begins, on the last paragraph of a section but the last one: next-page, continuous,
;;                                    even-page, odd-page or column
;; What the reader never says, for write.rkt: word-restored and word-paragraph-restored, #t where the change that the file has of the letters or of the
;; paragraph was rejected. The file then gets back what it says was there, also what this text knows nothing of.
;; On the breaks of a table: ends column-span row-span column-widths, as Rally has them, and how it looks (table-looks.rkt): fill cell-top cell-end cell-bottom cell-start
;; vertical-align cell-margins on a cell's, heading-row row-height on a row's, table-lines cell-margins table-indent table-align on the table's own. The looks are only read: what is said here of them is not written back.
;; word-style on the table's own.
;; Of one whose rows and columns can be changed (tables.rkt), what each of them is in the file, counted from 0. On the table's break:
;;   word-table                       which of the body's tables, or 'new
;;   word-columns                     a list with a place for each column: its number, or (list 'new n) for one made since beside that one
;; On a cell's:
;;   word-no-cell                     on one that no cell starts at: 'none where the row has no cell there, as one that begins later or ends earlier than the
;;                                    others; 'words where a merged cell covers one that has words in the file, which no program shows. No other says it
;;   cell-inserted cell-deleted       (list author time), where the cell is so as a tracked change, as every cell of a column is
;; On a row's:
;;   word-row                         (list table row), with 'new at the end for one made since beside that one; '(new) in a new table
(require racket/contract/base racket/list racket/match racket/string
         "xml.rkt" "package.rkt" "model.rkt" "grid.rkt" "styles.rkt" "numbering.rkt" "comments.rkt" "objects.rkt" (only-in "drawings.rkt" drawing->data drawing-height drawing-width drawings-of) (only-in "ops.rkt" paragraph-length)
         "table-looks.rkt" "protection.rkt")
(provide (contract-out
          ;; settings: (list from to key value) each, by where they start; no two of one key overlap
          [struct word-text ([string string?] [settings (listof list?)])]
          ;; part: the one that the body is from, whose references name its pictures and links, when that is another part of the file, such as a header.
          [docx->text (->* (docx?) (#:part (or/c #f string?)) word-text?)]
          ;; The texts of the footnotes, by what 'foot says on their marks.
          [docx-footnotes (-> docx? (hash/c string? word-text? #:immutable #t))]
          [note-blocks (-> string? string? x? list?)]      ; what is in a note, by the name of its part and its own
          ;; Whether the space after a paragraph and the one before the next are both left between them, Word's older way, which a document can ask for. Else the larger one is.
          [docx-adds-spaces? (-> docx? boolean?)]
          ;; Whether a table's words are in line with those around it, so that its edge is out by the margin of its cells, as before Word 2013. Else its edge is.
          [tables-out-by-margin? (-> docx? boolean?)]
          ;; The number of the nth footnote or endnote.
          [note-label (-> (or/c 'footnote 'endnote) exact-positive-integer? string?)]
          ;; What the reader says of a paragraph with each of these properties, or with none for #f: of its break, and of its letters.
          [paragraph-looks (->* (docx? (listof (or/c #f x?))) (#:next? boolean?) (listof (cons/c list? list?)))])
         run-properties alignment highlights with-a-paragraph letter-keys       ; for write.rkt
         numbered-tables)                                                      ; for tables.rkt

(struct word-text (string settings) #:transparent)
(define (note-label kind n) (string->immutable-string (format-number n (if (eq? kind 'footnote) "decimal" "lowerRoman"))))

(define (docx-adds-spaces? d)
  (define settings (part-root d "settings"))
  (define compat (and settings (x-kid settings 'w:compat)))
  (define older (and compat (x-kid compat 'w:doNotUseHTMLParagraphAutoSpacing)))
  (and older (not (member (x-attr older 'w:val) '("0" "false" "off")))))


(define (tables-out-by-margin? d)
  (define settings (part-root d "settings"))
  (define mode
    (for/or ([e (in-list (let ([compat (and settings (x-kid settings 'w:compat))]) (if compat (x-kids-named compat 'w:compatSetting) '())))])
      (and (equal? (x-attr e 'w:name) "compatibilityMode") (string->number (or (x-attr e 'w:val) "")))))
  (< (or mode 12) 15))

(define object-mark (string #\uFFFC))
(define page-mark (string #\page))

;; ---- the text as it is written -----------------------------------------------------------------------

;; Neighbours of one key with equal values are put in as one range, and of two that overlap the later one stands where they do: a
;; link inside a link, or a change inside a change of the same kind.
;; open: key -> (vector from to value), the last range of it.
(struct builder (out [at #:mutable] open [settings #:mutable]))
(define (make-builder) (builder (open-output-string) 0 (make-hash) '()))

(define (write-text! b s)
  (write-string s (builder-out b))
  (set-builder-at! b (+ (builder-at b) (string-length s))))

(define (put! b from to its-key value)
  (when (< from to)
    (define key (frozen its-key))
    (define before (hash-ref (builder-open b) key #f))
    (define v (frozen value))
    (cond
      [(and before (<= (vector-ref before 0) from (vector-ref before 1)) (equal? (vector-ref before 2) v))
       (vector-set! before 1 (max to (vector-ref before 1)))]
      [else
       (when before
         (vector-set! before 1 (min from (vector-ref before 1)))
         (when (< (vector-ref before 0) (vector-ref before 1)) (close-range! b key before)))
       (hash-set! (builder-open b) key (vector from to v))])))
(define (close-range! b key range)
  (set-builder-settings! b (cons (list (vector-ref range 0) (vector-ref range 1) key (vector-ref range 2)) (builder-settings b))))
(define (put-all! b from to properties)
  (for ([p (in-list properties)]) (put! b from to (car p) (cdr p))))

(define (built b)
  (for ([(key range) (in-hash (builder-open b))]) (close-range! b key range))
  (word-text (get-output-string (builder-out b)) (sort (builder-settings b) < #:key car)))

(define (frozen v)
  (cond [(string? v) (string->immutable-string v)]
        [(bytes? v) (bytes->immutable-bytes v)]
        [(pair? v) (cons (frozen (car v)) (frozen (cdr v)))]
        [(hash? v) (for/hasheq ([(k x) (in-hash v)]) (values k (frozen x)))]
        [else v]))

;; ---- values ------------------------------------------------------------------------------------------

(define (pixels twips) (/ twips 15))
(define (hex s) (and s (regexp-match? #px"^[0-9A-Fa-f]{6}$" s) (string-append "#" (string-downcase s))))
(define highlights
  (hash "yellow" "#ffff00" "green" "#00ff00" "cyan" "#00ffff" "magenta" "#ff00ff" "blue" "#0000ff" "red" "#ff0000" "darkBlue" "#000080"
        "darkCyan" "#008080" "darkGreen" "#008000" "darkMagenta" "#800080" "darkRed" "#800000" "darkYellow" "#808000"
        "darkGray" "#808080" "lightGray" "#c0c0c0" "black" "#000000" "white" "#ffffff"))

(define (given . pairs) (filter cdr pairs))

;; What was another before: (key . value) for each key whose value differs, with the old one.
(define (changed-from now old keys #:same? [same? equal?])
  (define (its pairs key) (let ([p (assq key pairs)]) (and p (cdr p))))
  (for/list ([key (in-list keys)] #:unless (same? (its now key) (its old key))) (cons key (its old key))))
(define letter-keys '(bold italic underline strike word-font word-size word-color word-highlight word-caps word-position word-hidden))
(define paragraph-keys '(word-style align indent-start indent-end indent-first space-before space-after list-level word-number
                         word-shading word-borders word-line-spacing word-tabs))
(define (change-in properties name) (and properties (x-kid properties name)))
;; The properties that a w:rPrChange or a w:pPrChange says were there.
(define (old-properties change name) (or (x-kid change name) (x name '() '())))

;; A run's formatting (styles.rkt) as properties. Word's own size and font stand where a file names none.
(define (run-properties h)
  (define (its key) (hash-ref h key #f))
  (define font (its 'font))
  (given (cons 'bold (its 'bold))
         (cons 'italic (its 'italic))
         (cons 'underline (not (member (or (its 'underline) "none") '("none"))))
         (cons 'strike (or (its 'strike) (its 'dstrike)))
         (cons 'word-font (if (string? font) font "Times New Roman"))
         (cons 'word-size (/ (or (its 'size) 20) 2))
         (cons 'word-color (hex (its 'color)))
         (cons 'word-highlight (or (hash-ref highlights (its 'highlight) #f) (hex (its 'shading))))
         (cons 'word-caps (cond [(its 'caps) 'all] [(its 'small-caps) 'small] [else #f]))
         (cons 'word-position (case (its 'vert-align) [("superscript") 'super] [("subscript") 'sub] [else #f]))
         (cons 'word-hidden (its 'vanish))
         (cons 'word-language (cond [(or (its 'no-proof) (member (its 'language) '("x-none" "zxx"))) 'none] [(member (its 'language) '(#f "")) #f] [else (its 'language)]))))

(define (alignment jc)
  (case jc
    [("center") 'center]
    [("right" "end") 'end]
    [("both" "distribute") 'justify]
    [else #f]))

(define (heading-level f props)
  (define level (hash-ref props 'outline-level #f))
  (define name (style-display-name (formatting-styles f) (hash-ref props 'style #f)))
  (cond [level (and (<= 0 level 5) (add1 level))]
        [(and name (regexp-match #px"^[Hh]eading ([1-6])$" name)) => (lambda (m) (string->number (cadr m)))]
        [else #f]))

;; Characters of a w:t that would be read as breaks. Word shows each as a space.
(define (one-line s) (regexp-replace* #rx"[\r\n\t\f\v]" s " "))

;; ---- fields ------------------------------------------------------------------------------------------

;; One that has begun and not ended. phase: 'code while its instruction is read, then 'result.
(struct field ([phase #:mutable] [code #:mutable]))
(define (field-link code)
  (cond [(regexp-match #px"^\\s*HYPERLINK\\s+\"([^\"]+)\"" code) => cadr]
        [(regexp-match #px"^\\s*HYPERLINK\\s+\\\\l\\s+\"([^\"]+)\"" code) => (lambda (m) (string-append "#" (cadr m)))]
        [else #f]))

;; What is shown of blocks, in order: paragraphs, tables, comment marks, and a pair from classify-block for what has a label only.
;; in-cell?: tables are given as the paragraphs of their cells, for a text has no table in a cell.
(define (items-of blocks in-cell?)
  (append*
   (for/list ([b (in-list blocks)])
     (cond
       [(para? b) (list b)]
       [(tbl? b)
        (if in-cell?
            (append* (for*/list ([r (in-list (rows-of (tbl-kids b)))] [c (in-list (cells-of (row-kids r)))]) (items-of (cell-kids c) #t)))
            (list b))]
       [(contents b) => (lambda (inside) (items-of (x->blocks inside) in-cell?))]
       [(and (x? b) (memq (x-name b) '(w:commentRangeStart w:commentRangeEnd))) (list b)]
       [(and (x? b) (classify-block b)) => list]
       [else '()]))))
(define (line-item? i) (or (para? i) (pair? i)))
(define no-paragraph (para #f '() #f '()))

;; ---- tables ------------------------------------------------------------------------------------------

(define (cell-change c name)
  (define properties (element-in (cell-kids (placed-cell c)) 'w:tcPr))
  (define e (and properties (x-kid properties name)))
  (and e (list (x-attr e 'w:author) (x-attr e 'w:date))))

;; Whether the document is signed, so that nothing in it can be changed.
(define (guarded? d) (protection-signed? (docx-protection d)))
;; The tables of the body whose rows and columns can be changed -> their numbers: those with nothing in a content control, and none where the document is
;; guarded. Its text says no numbers for the others, so whoever compares the two asks here.
(define (numbered-tables d)
  (define (plain? kids) (not (ormap contents kids)))
  (for/hasheq ([t (in-list (if (guarded? d) '() (filter tbl? (docx-body d))))] [i (in-naturals)]
               #:when (and (plain? (tbl-kids t)) (for/and ([r (in-list (tbl-kids t))] #:when (row? r)) (plain? (row-kids r)))))
    (values t i)))
;; The paragraphs of the body and of its tables' cells: not those in a table in a cell, nor any in a content control.
(define (own-paragraphs blocks)
  (append* (for/list ([b (in-list blocks)])
             (cond [(para? b) (list b)]
                   [(tbl? b) (for*/list ([r (in-list (tbl-kids b))] #:when (row? r) [c (in-list (row-kids r))] #:when (cell? c)
                                         [p (in-list (cell-kids c))] #:when (para? p))
                               p)]
                   [else '()]))))

;; ---- the document ------------------------------------------------------------------------------------

(define (docx->text d #:part [part #f])
  (define t (read-text (with-a-paragraph d) #t (or part (docx-main d))))
  (define its (docx-protection d))
  (define said
    (list (cons 'word-tracking (cond [(tracked-only? its) 'always] [else (protection-track-revisions? its)]))
          (cons 'only-to-read (protection-only-to-read its))
          (cons 'author-restriction (protection-restriction its))))
  (define end (string-length (word-text-string t)))
  (struct-copy word-text t [settings (append (for/list ([s (in-list said)] #:when (cdr s)) (list 0 end (car s) (cdr s))) (word-text-settings t))]))
;; Some programs write a body with nothing in it. It is read, and written to (write.rkt), as one with an empty paragraph, or there would be
;; nowhere to type.
(define (with-a-paragraph d)
  (define-values (section others) (partition (lambda (b) (and (x? b) (eq? (x-name b) 'w:sectPr))) (docx-body d)))
  (if (pair? (items-of others #f)) d (docx-with-body d (append others (list (para "only" '() #f '())) section))))
(define (paragraph-looks d pprs #:next? [next? #t])
  (define t (read-text (docx-with-body d (for/list ([ppr (in-list pprs)] [i (in-naturals)]) (para (format "look~a" i) '() ppr (list (run '() #f (list (x 'w:t '() '("x")))))))) next?))
  (define its (make-hasheqv))
  (for* ([s (in-list (word-text-settings t))] [i (in-range (first s) (second s))]) (hash-update! its i (lambda (l) (cons (cons (third s) (fourth s)) l)) '()))
  (for/list ([_ (in-list pprs)] [i (in-naturals)])
    (cons (filter (lambda (p) (not (eq? (car p) 'word-paragraph))) (hash-ref its (add1 (* 2 i)) '())) (hash-ref its (* 2 i) '()))))

;; next?: whether to say 'word-next. Not of a paragraph that is itself read for it.
(define (read-text d next? [part (docx-main d)])
  (define f (docx-formatting d))
  ;; the last paragraph of a section -> how the next one begins, which that one says itself
  (define section-ends
    (let ([ends (filter (lambda (p) (and (para-ppr p) (x-kid (para-ppr p) 'w:sectPr))) (all-paragraphs (docx-body d)))])
      (for/hasheq ([p (in-list ends)]
                   [next (in-list (if (null? ends) '() (append (map (lambda (p) (x-kid (para-ppr p) 'w:sectPr)) (rest ends))
                                                               (list (for/last ([b (in-list (docx-body d))] #:when (and (x? b) (eq? (x-name b) 'w:sectPr))) b)))))])
        (define type (and next (x-kid next 'w:type)))
        (values p (case (and type (x-attr type 'w:val)) [("continuous") 'continuous] [("evenPage") 'even-page] [("oddPage") 'odd-page] [("nextColumn") 'column] [else 'next-page])))))
  (define table-numbers (numbered-tables d))
  (define own
    (if (guarded? d)
        (hasheq)
        (for/hasheq ([p (in-list (own-paragraphs (docx-body d)))]) (values p #t))))
  (define b (make-builder))
  (define-values (its-numbering next-label!) (make-numbering (formatting-numbering f) (part-root d "styles")))
  (define targets (part-targets (docx-pkg d) part))
  (define (target-of id) (let ([r (hash-ref targets id #f)]) (and r (rel-target r))))          ; where it goes, a part's name when it is in the file
  (define next-styles
    (if next?
        (for*/hash ([root (in-value (part-root d "styles"))] #:when root [s (in-list (x-kids-named root 'w:style))]
                    [next (in-value (val-of s 'w:next))] #:when (and next (not (equal? next (x-attr s 'w:styleId)))))
          (values (x-attr s 'w:styleId) next))
        (hash)))
  (define next-memo (make-hash))
  (define (next-look style)
    (define next (hash-ref next-styles style #f))
    (and next (hash-ref! next-memo next (lambda () (car (first (paragraph-looks d (list (x 'w:pPr '() (list (x 'w:pStyle (list (cons 'w:val next)) '())))) #:next? #f)))))))
  (define comments (for/hash ([c (in-list (docx-comments d))]) (values (comment-id c) c)))
  (define comment-starts (make-hash))
  (define notes (hash 'footnote (note-words d "footnotes") 'endnote (note-words d "endnotes")))
  (define note-counts (make-hasheq))
  (define pictures (make-hash))     ; part -> its bytes, of pictures and of charts

  ;; What many paragraphs and runs have in common is worked out once.
  (define paragraph-memo (make-hash))
  (define (paragraph-props-of p table-style)
    (hash-ref! paragraph-memo (cons table-style (para-ppr p)) (lambda () (paragraph-format f p #:table-style table-style))))
  (define run-memo (make-hash))
  (define (run-properties-of p rpr table-style)
    (hash-ref! run-memo (list table-style (val-of (para-ppr p) 'w:pStyle) rpr)
               (lambda () (run-properties (run-format f p (run '() rpr '()) #:table-style table-style)))))

  ;; (word-was . value) in a list, for a run whose formatting was changed, or nothing.
  (define (letters-were p rpr table-style)
    (define change (change-in rpr 'w:rPrChange))
    (if change
        (list (cons 'word-was
                    (list (x-attr change 'w:author) (x-attr change 'w:date)
                          (changed-from (run-properties-of p rpr table-style) (run-properties-of p (old-properties change 'w:rPr) table-style) letter-keys))))
        '()))
  ;; The same of paragraphs, by their w:pPr. Read together, as each reading looks at all styles.
  (define (paragraphs-were pprs)
    (define (bare e) (x 'w:pPr '() (filter (lambda (k) (not (and (x? k) (memq (x-name k) '(w:rPr w:sectPr w:pPrChange))))) (x-kids e))))
    (define looks
      (if (null? pprs)
          '()
          (map car (paragraph-looks d (append* (for/list ([e (in-list pprs)]) (list (bare e) (bare (old-properties (change-in e 'w:pPrChange) 'w:pPr))))) #:next? #f))))
    (define (number-only pairs) (map (lambda (p) (if (eq? (car p) 'word-number) (cons 'word-number (take (cdr p) 2)) p)) pairs))
    (let loop ([pprs pprs] [looks looks] [found (hasheq)])
      (cond [(null? pprs) found]
            [else (define change (change-in (first pprs) 'w:pPrChange))
                  (loop (rest pprs) (cddr looks)
                        (hash-set found (first pprs) (list (x-attr change 'w:author) (x-attr change 'w:date)
                                                           (changed-from (number-only (first looks)) (number-only (second looks)) paragraph-keys))))])))
  (define known-changes (paragraphs-were (for*/list ([p (in-list (all-paragraphs (docx-body d)))] #:when (change-in (para-ppr p) 'w:pPrChange)) (para-ppr p))))
  (define (paragraph-was p)
    (define ppr (para-ppr p))
    (and (change-in ppr 'w:pPrChange) (or (hash-ref known-changes ppr #f) (hash-ref (paragraphs-were (list ppr)) ppr))))

  ;; ---- comments and notes

  (define (comment-mark! e)
    (define id (x-attr e 'w:id))
    (if (eq? (x-name e) 'w:commentRangeStart)
        (hash-set! comment-starts id (builder-at b))
        (comment! id (hash-ref comment-starts id #f))))
  (define (comment! id from)
    (define c (hash-ref comments id #f))
    (hash-remove! comment-starts id)
    (when (and c from) (put! b from (builder-at b) (cons 'comment id) (list (comment-author c) (comment-date c) (comment-text c) (comment-parent c) (and (comment-done? c) #t)))))

  (define (note-detail kind id)
    (define n (add1 (hash-ref note-counts kind 0)))
    (hash-set! note-counts kind n)
    (list (note-label kind n) (hash-ref (hash-ref notes kind) id "")))

  (define (picture-detail e)
    (define found (picture-in e))
    (define part (and found (target-of (first found))))
    (define its-bytes (bytes-of part))
    (and its-bytes (append (list part) (rest found) (list its-bytes))))
  (define (chart-detail e)
    (define found (chart-in e))
    (define part (and found (target-of (first found))))
    (define its-bytes (bytes-of part))
    (and its-bytes (append (list part) (rest found) (list its-bytes (bytes-of (part-of-type (docx-main d) "/theme")) (bytes-of (part-of-type part "/themeOverride"))))))
  (define drawing-of (drawings-of d #:part part (lambda (blocks) (let ([t (docx->text (docx-with-body d blocks) #:part part)]) (cons (word-text-string t) (word-text-settings t))))))
  (define (drawing-detail name e)
    (define its (drawing-of e))
    (and its (list name (* 4/3 (drawing-width its)) (* 4/3 (drawing-height its)) name (drawing->data its) 'drawing)))
  ;; One copy of a part, however often it is shown.
  (define (bytes-of part) (and part (hash-ref! pictures part (lambda () (let ([b (package-ref (docx-pkg d) part)]) (and b (bytes->immutable-bytes b)))))))
  ;; The first part of this type that a part leads to.
  (define (part-of-type from type)
    (for/first ([r (in-list (part-rels (docx-pkg d) from))] #:when (and (rel-type r) (string-suffix? (rel-type r) type) (rel-target r) (not (equal? (rel-mode r) "External"))))
      (resolve-target from (rel-target r))))

  ;; ---- a paragraph

  ;; ends: what its break ends in a table, or #f. on-break: more to say on it. before, after: the space there, in twips.
  (define (paragraph! p #:ends [ends #f] #:on-break [on-break '()] #:table-style [table-style #f] #:before [space-before 0] #:after [space-after 0])
    (define props (paragraph-props-of p table-style))
    (define (its key [default #f]) (hash-ref props key default))
    (define heading (heading-level f props))
    (define-values (list-id level) (its-numbering (para-ppr p)))
    (define number (and list-id (next-label! list-id level)))
    (define first-line? #t)
    (define line-from (builder-at b))
    (define paragraph-from (builder-at b))
    (define whole? #t)            ; whether its fields begin and end in it, and it has no content control
    (define mark-rpr (and (para-ppr p) (x-kid (para-ppr p) 'w:rPr)))

    (define (end-line! last?)
      (define at (builder-at b))
      (when heading (put! b line-from at 'heading heading))
      (write-text! b "\n")
      (define (say! key value) (when value (put! b at (add1 at) key value)))
      (define (say-length! key twips) (when (and twips (positive? twips)) (say! key (pixels twips))))
      (put-all! b at (add1 at) (run-properties-of p mark-rpr table-style))
      (say! 'align (alignment (its 'jc)))
      (define numbered? (and first-line? number (not (string=? (label-text number) ""))))
      ;; a list's item says its indent also when it has none, or it would get the usual one of its level
      (if numbered? (say! 'indent-start (pixels (max 0 (its 'ind-left 0)))) (say-length! 'indent-start (its 'ind-left)))
      (say-length! 'indent-end (its 'ind-right))
      (when first-line?
        (define in (if (its 'ind-hanging) (- (its 'ind-hanging)) (its 'ind-first-line 0)))
        (when (or numbered? (not (zero? in))) (say! 'indent-first (pixels in)))
        (say-length! 'space-before space-before))
      (when last? (say-length! 'space-after space-after))
      (when numbered? (say! 'list-level (add1 level)))
      (say! 'word-style (its 'style))
      (say! 'word-outline heading)
      (say! 'word-next (next-look (its 'style)))
      (say! 'word-shading (hex (its 'shading)))
      (say! 'word-borders (let ([h (its 'borders)]) (and h (positive? (hash-count h)) h)))
      (say! 'word-line-spacing (and (its 'line) (list (its 'line) (its 'line-rule "auto"))))
      (say! 'keep-with-next (and (its 'keep-next) #t))
      (say! 'keep-together (and (its 'keep-lines) #t))
      (say! 'word-page-before (and (its 'page-break-before) #t))
      (say! 'word-tabs (let ([l (its 'tabs '())]) (and (pair? l) l)))
      (cond
        [last?
         (when (and whole? (null? fields) (hash-ref own p #f) (= (- at paragraph-from) (paragraph-length p))) (say! 'word-paragraph (para-id p)))
         (when number (say! 'word-number (list list-id level (label-text number) (label-suffix number))))
         (say! 'word-section (hash-ref section-ends p #f))
         (say! 'ends ends)
         (say! 'word-paragraph-was (paragraph-was p))
         (put-all! b at (add1 at) (letters-were p mark-rpr table-style))
         (for ([m (in-list (if mark-rpr (x-elements mark-rpr) '()))]) (revised! at (add1 at) (x-name m) (x-attr m 'w:author) (x-attr m 'w:date)))
         (put-all! b at (add1 at) on-break)]
        [else (when number (say! 'word-number (list list-id level (label-text number) (label-suffix number))))
              (say! 'word-break 'line)
              (when ends (say! 'ends 'cell-paragraph))])
      (set! first-line? #f)
      (set! line-from (builder-at b)))

    (define fields '())           ; innermost first
    ;; around: what the containers say of all in them, as properties
    (define (emit! s properties around)
      (unless (or (string=? s "") (and (pair? fields) (eq? (field-phase (first fields)) 'code)))
        (define from (builder-at b))
        (write-text! b s)
        (define to (builder-at b))
        (put-all! b from to properties)
        (put-all! b from to around)
        (when (pair? fields)
          (put! b from to 'word-field (field-code (first fields)))
          (define link (ormap (lambda (x) (field-link (field-code x))) fields))
          (when link (put! b from to 'link link)))))
    (define (object! c detail properties around)
      (emit! object-mark (cons (cons 'word-object (list (car c) (what-label (car c)) detail)) properties) around))

    (define (item! e properties around)
      (case (x-name e)
        [(w:t w:delText) (emit! (one-line (x-text e)) properties around)]
        [(w:tab w:ptab) (emit! "\t" properties around)]
        [(w:noBreakHyphen w:softHyphen w:sym) (emit! (item-text e) properties around)]
        [(w:cr) (end-line! #f)]
        [(w:br) (if (member (x-attr e 'w:type) '("page" "column"))
                    (emit! page-mark (cons '(word-break . page) properties) around)
                    (end-line! #f))]
        [(w:fldChar)
         (case (x-attr e 'w:fldCharType)
           [("begin")
            (define form (x-kid e 'w:ffData))
            (define box (and form (x-kid form 'w:checkBox)))
            (when box (object! '(form-checkbox . #f) (if (checked-box? box) 'checked 'empty) properties around))
            (set! fields (cons (field 'code "") fields))]
           [("separate") (when (pair? fields) (set-field-phase! (first fields) 'result))]
           [("end") (if (pair? fields) (set! fields (rest fields)) (set! whole? #f))])]
        [(w:instrText w:delInstrText)
         (when (and (pair? fields) (eq? (field-phase (first fields)) 'code))
           (set-field-code! (first fields) (string-append (field-code (first fields)) (x-text e))))]
        [(w:commentReference)
         ;; one that has no range is on the character before it
         (define id (x-attr e 'w:id))
         (define said? (hash-has-key? (builder-open b) (cons 'comment id)))
         (unless (or said? (= (builder-at b) line-from)) (comment! id (hash-ref comment-starts id (sub1 (builder-at b)))))]
        [(w:footnoteReference)
         (define at (builder-at b))
         (define id (x-attr e 'w:id))
         (object! '(footnote . #f) (note-detail 'footnote id) properties around)
         (when id (put! b at (builder-at b) 'foot id))]
        [(w:footnoteRef w:endnoteRef) (object! '(note-mark . #f) #f properties around)]
        [(w:endnoteReference) (object! '(endnote . #f) (note-detail 'endnote (x-attr e 'w:id)) properties around)]
        [else
         (define c (classify-run-item e))
         (when c (object! c (or (case (car c) [(image) (picture-detail e)] [(chart) (chart-detail e)]
                                    [(shape group canvas drawing vml-shape text-box embedded) (drawing-detail (cdr c) e)] [else #f])
                                  (cdr c)) properties around))]))

    (define (inlines! kids around)
      (for ([i (in-list kids)])
        (cond
          [(run? i)
           (define properties (append (letters-were p (run-rpr i) table-style) (run-properties-of p (run-rpr i) table-style)))
           (for ([e (in-list (run-items i))] #:when (x? e)) (item! e properties around))]
          [(rev? i) (inlines! (rev-kids i) (append (revision (rev-kind i) (rev-author i) (rev-date i)) around))]
          [(wrap? i)
           (inlines! (wrap-kids i)
                     (case (wrap-name i)
                       [(w:hyperlink) (let ([to (link-target (wrap-attrs i))]) (if to (cons (cons 'link to) around) around))]
                       [(w:fldSimple) (cons (cons 'word-field (cdr (or (assq 'w:instr (wrap-attrs i)) '(#f . "")))) around)]
                       [else around]))]
          [(not (x? i)) (void)]
          [(memq (x-name i) '(w:commentRangeStart w:commentRangeEnd)) (comment-mark! i)]
          [(contents i) => (lambda (inside) (set! whole? #f) (inlines! (map x->inline (filter x? inside)) around))]
          [(memq (x-name i) markers) (void)]
          [else (define c (classify-inline i))
                (object! c (if (eq? (car c) 'equation) (x-text i) (cdr c)) (run-properties-of p #f table-style) around)])))

    (inlines! (para-kids p) '())
    (end-line! #t))

  (define (revised! from to name author date)
    (case name
      [(w:ins w:moveTo) (put! b from to 'inserted (list author date))]
      [(w:del w:moveFrom) (put! b from to 'deleted (list author date))]
      [else (void)]))
  (define (link-target attributes)
    (define (its name) (cdr (or (assq name attributes) '(#f . #f))))
    (define to (target-of (its 'r:id)))
    (define place (its 'w:anchor))
    (cond [(and to place) (string-append to "#" place)] [to to] [place (string-append "#" place)] [else #f]))

  ;; ---- blocks

  ;; The space before and after a paragraph, in twips, by the one that it is next to there: #f when it is the first or the last, and in a cell of that.
  ;; Automatic space is as web pages have it: a line's height, none between two items of one list, and none at the start of the text or at either end of a cell.
  ;; Which of two spaces side by side counts, docx-adds-spaces? says.
  (define (space-before p other table-style)
    (define (its key) (hash-ref (paragraph-props-of p table-style) key #f))
    (cond [(same-style-drops? p other table-style) 0]
          [(not (its 'spacing-before-auto)) (or (its 'spacing-before) 0)]
          [(or (not other) (one-list? p other table-style)) 0]
          [else automatic-space]))
  (define (space-after p other table-style in-cell?)
    (define (its key) (hash-ref (paragraph-props-of p table-style) key #f))
    (cond [(same-style-drops? p other table-style) 0]
          [(not (its 'spacing-after-auto)) (or (its 'spacing-after) 0)]
          [(or (one-list? p other table-style) (and in-cell? (not other))) 0]
          [else automatic-space]))
  (define (same-style-drops? p other table-style)
    (define its (paragraph-props-of p table-style))
    (and (para? other) (hash-ref its 'contextual-spacing #f) (equal? (hash-ref its 'style #f) (hash-ref (paragraph-props-of other table-style) 'style #f))))
  (define (one-list? p other table-style)
    (define (list-of p) (let ([id (hash-ref (paragraph-props-of p table-style) 'num-id #f)]) (and (not (equal? id "0")) id)))
    (and (para? other) (list-of p) (equal? (list-of p) (list-of other))))
  ;; Word's older way has less automatic space
  (define automatic-space (if (docx-adds-spaces? d) 100 280))

  ;; ends-at: what the break of the last line ends, for a cell; its other lines end a paragraph of it.
  (define (lines! items #:ends [ends #f] #:on-break [on-break '()] #:table-style [table-style #f])
    (define lines (filter line-item? items))
    (define last-line (and ends (pair? lines) (last lines)))
    (for/fold ([before #f]) ([i (in-list items)] [after (in-list (append (rest* items) '(#f)))])
      (define last? (eq? i last-line))
      (define line-ends (and ends (if last? ends 'cell-paragraph)))
      (define more (if last? on-break '()))
      (cond
        [(para? i)
         (paragraph! i #:ends line-ends #:on-break more #:table-style table-style
                     #:before (space-before i before table-style) #:after (space-after i after table-style (and ends #t)))
         i]
        [(pair? i) (block-object! i line-ends more) i]
        [(tbl? i) (table! i) i]
        [else (comment-mark! i) before]))
    (void))
  (define (block-object! c ends on-break)
    (define at (builder-at b))
    (write-text! b object-mark)
    (put! b at (add1 at) 'word-object (list (car c) (what-label (car c)) (cdr c)))
    (break! ends on-break))
  (define (break! ends properties)
    (define at (builder-at b))
    (write-text! b "\n")
    (when ends (put! b at (add1 at) 'ends ends))
    (put-all! b at (add1 at) properties))

  (define out-by-margin? (tables-out-by-margin? d))
  (define (table! t)
    (define properties (element-in (tbl-kids t) 'w:tblPr))
    (define style (or (val-of properties 'w:tblStyle) (default-table-style f)))
    (define widths (map (lambda (w) (and w (pixels w))) (table-widths t)))
    (define number (hash-ref table-numbers t #f))
    (define rows (rows-of (tbl-kids t)))
    (define placed-rows (place-rows rows))
    (define columns (table-columns widths placed-rows))
    (define-values (its-look look-of style-of) (table-looks (formatting-styles f) style t rows placed-rows columns out-by-margin?))
    (let loop ([rows rows] [placed-rows placed-rows] [i 0])
      (unless (null? rows)
        (row! (first placed-rows) (rest placed-rows) columns (lambda (column) (look-of i column)) (lambda (column) (style-of i column)))
        (define at (builder-at b))
        (break! 'row (given (cons 'word-row (and number (list number i))) (cons 'heading-row (heading-row? (first rows))) (cons 'row-height (row-height (first rows)))))
        (define trpr (element-in (row-kids (first rows)) 'w:trPr))
        (for ([m (in-list (if trpr (x-elements trpr) '()))]) (revised! at (add1 at) (x-name m) (x-attr m 'w:author) (x-attr m 'w:date)))
        (loop (rest rows) (rest placed-rows) (add1 i))))
    (break! 'table (append its-look
                           (given (cons 'column-widths (and (= (length widths) columns) (andmap values widths) widths))
                                  (cons 'word-style style) (cons 'word-table number) (cons 'word-columns (and number (range columns)))))))
  ;; Every row has a cell for each column. Those that a merged one covers are there and empty. look-of, style-of: of the cell at a column (table-looks.rkt)
  (define (row! cells below columns look-of style-of)
    (let loop ([column 0])
      (when (< column columns)
        (define c (cell-at cells column))
        (cond
          [(not c) (break! 'cell (cons '(word-no-cell . none) (look-of column))) (loop (add1 column))]
          [(eq? (placed-merge c) 'continue)
           (break! 'cell (if (hidden-words? c) '((word-no-cell . words)) '()))
           (for ([_ (in-range (sub1 (placed-span c)))]) (break! 'cell '()))
           (loop (+ column (placed-span c)))]
          [else
           (define its-rows (rows-covered c below))
           (define its-items (items-of (cell-kids (placed-cell c)) #t))
           (lines! (if (ormap line-item? its-items) its-items (append its-items (list no-paragraph)))
                   #:ends 'cell #:table-style (style-of column)
                   #:on-break (append
                               (look-of column)
                               (given (cons 'column-span (and (> (placed-span c) 1) (placed-span c)))
                                      (cons 'row-span (and (> its-rows 1) its-rows))
                                      (cons 'cell-inserted (cell-change c 'w:cellIns))
                                      (cons 'cell-deleted (cell-change c 'w:cellDel)))))
           (for ([_ (in-range (sub1 (placed-span c)))]) (break! 'cell '()))
           (loop (+ column (placed-span c)))]))))

  (lines! (items-of (docx-body d) #f))
  (built b))

;; w:smartTagPr and w:customXmlPr say something of the tag that they are in.
(define markers '(w:bookmarkStart w:bookmarkEnd w:proofErr w:permStart w:permEnd w:moveFromRangeStart w:moveFromRangeEnd
                  w:moveToRangeStart w:moveToRangeEnd w:customXmlInsRangeStart w:customXmlInsRangeEnd w:customXmlDelRangeStart
                  w:customXmlDelRangeEnd w:smartTagPr w:customXmlPr))
(define (rest* l) (if (null? l) '() (rest l)))
(define (val-of e name) (let ([k (and e (x-kid e name))]) (and k (x-attr k 'w:val))))

(define (revision kind author date)
  (define said (list author date))
  (case kind
    [(ins) `((inserted . ,said))]
    [(del) `((deleted . ,said))]
    [(moveTo) `((inserted . ,said) (word-moved . #t))]
    [else `((deleted . ,said) (word-moved . #t))]))

(define (default-table-style f)
  (for/first ([s (in-hash-values (styles-table (formatting-styles f)))] #:when (and (equal? (style-type s) "table") (style-default? s)))
    (style-id s)))

;; The notes of a part: id -> their words.
(define (note-words d part)
  (define root (part-root d part))
  (for/hash ([n (in-list (if root (x-elements root) '()))])
    (values (x-attr n 'w:id) (string-trim (blocks-text (x->blocks (x-kids n)))))))

;; All are read as one text, since each reading looks at all styles, with a line between two of them that no file can have.
(define between-notes "\uFDD0")
(define (docx-footnotes d)
  (define name (related-name (docx-pkg d) (docx-main d) "footnotes"))
  (define root (part-root d "footnotes"))
  (define notes      ; (cons id blocks)
    (for*/list ([n (in-list (if (and root name) (x-elements root) '()))]
                [id (in-value (x-attr n 'w:id))] #:when (and id (not (member (x-attr n 'w:type) '("separator" "continuationSeparator" "continuationNotice")))))
      (cons id (note-blocks name id n))))
  (define line (para "between" '() #f (list (run '() #f (list (x 'w:t '() (list between-notes)))))))
  (cond
    [(null? notes) (hash)]
    [else
     (define t (docx->text (docx-with-body d (append* (for/list ([n (in-list notes)]) (append (if (null? (cdr n)) (list no-paragraph) (cdr n)) (list line))))) #:part name))
     (define ends (map car (regexp-match-positions* (string-append between-notes "\n") (word-text-string t))))
     (define starts (cons 0 (map (lambda (e) (+ e 2)) (drop-right ends 1))))
     (for/hash ([n (in-list notes)] [text (in-list (stretches-of-text t (map cons starts ends)))]) (values (car n) text))]))
(define (note-blocks name id e) (read-story-blocks (x-kids e) (format "~a:~a:" name id)))
;; These stretches of a text, (from . to) each and in order, as texts of their own, without what is said of all of a document.
(define (stretches-of-text t stretches)
  (define-values (texts _left)
    (for/fold ([texts '()] [left (filter (lambda (s) (not (memq (third s) '(word-tracking only-to-read author-restriction)))) (word-text-settings t))]) ([s (in-list stretches)])
      (match-define (cons from to) s)
      (define-values (its others) (splitf-at (dropf left (lambda (s) (<= (second s) from))) (lambda (s) (< (first s) to))))
      (values (cons (word-text (string->immutable-string (substring (word-text-string t) from to))
                               (for/list ([s (in-list its)] #:when (> (second s) from)) (list* (max 0 (- (first s) from)) (- (min (second s) to) from) (cddr s))))
                    texts)
              ;; one that goes on into the next stretch counts there too
              (append (filter (lambda (s) (> (second s) to)) its) others))))
  (reverse texts))

;; A form's check box: as somebody left it, or as it was at first
(define (checked-box? box)
  (define said (or (x-kid box 'w:checked) (x-kid box 'w:default)))
  (and said (not (member (x-attr said 'w:val) '("0" "false" "off")))))
