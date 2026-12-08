#lang racket/base
;; The Docling Language's view (docs/DOCLING-MODE-DESIGN.md): a Docling document, a JSON file,
;; shown as the page it describes, and nothing more than it says. Each block of the reading
;; order (docling/model.rkt) is one paragraph: titles and section headers in the note heading
;; styles (a title as Docling's own Markdown writes "#", a level-1 section header as "##"),
;; list items indented with their stored marker, the runs of a paragraph with Docling's five
;; formatting flags and links, joined by a space as Docling's serializers join them; tables as
;; an aligned grid, pictures from their embedded image, page headers and footers dimmed,
;; comments in the shared Comments panel (annotations.rkt), and a thin "Page n" line where provenance
;; moves to another page. A gutter on the left names each block's label, so what a reader sees
;; and what an AI reading the file gets are visibly the same thing.
;;
;; The file is the JSON, kept losslessly (docling/json.rkt); the editor holds a rendering of it.
;; So the Language has a codec (DESIGN.md §1, Shared foundations item 2): its load half renders
;; the file's bytes, its save half writes the JSON, and Save and recovery go through it, never
;; through the rendering. The page is edited in place (docling-edit.rkt); only a schema newer than the mode reads is
;; read-only, with a reason (buffer% `set-read-only!`).
;; Switching to another Language puts the JSON back in the editor. Positions here are offsets in
;; the rendering, not in the file (docs/DOCLING-MODE-DESIGN.md §2).
;;
;; Sequencing (buffer.rkt `set-mode!`): on-enable swaps the text, the base restyle runs, then the
;; highlighter styles; a locked text% ignores style changes, so rendering and styling run with
;; write access. lang-docling.rkt registers the Language and its commands.
(require racket/class racket/gui/base racket/list racket/string racket/path racket/date
         "docling/json.rkt" "docling/model.rkt" "docling/sync.rkt" "docling/structure.rkt" "docling/floats.rkt" "docling/check.rkt" "docling/format.rkt" "docling-edit.rkt" "docling-table.rkt" "docling-picture.rkt" "docling-kv.rkt" "md-style.rkt" "doc-style.rkt" "hook.rkt" "settings.rkt" "theme.rkt" "editor.rkt" "strike.rkt" "annotations.rkt" "document.rkt" "headings.rkt"
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide docling-sniff-rx docling-view-enable! docling-view-disable! docling-highlight!
         docling-load! docling-save docling-rerender! docling-document-of
         docling-paragraph-label docling-paragraph-name docling-label-y docling-set-structure! docling-go-to-page! docling-paged? docling-compute-marks! docling-marks docling-paragraph-mark docling-goto-mark! docling-fix-mark! docling-map-paragraph! docling-use-original-text! docling-delete-picture-text! docling-strike-ranges gutter-width docling-restyle-edit!
         docling-edited-document docling-annotation-provider docling-headings docling-source-view?
         docling-show-source! docling-show-page! docling-format! docling-inline-format docling-link-prompt
         docling-split! docling-insert-break! docling-merge-back! docling-set-type! docling-move! docling-set-layer! docling-apply!
         docling-editable? docling-caret-info docling-at-paragraph-start?
         (struct-out layout))

;; A Docling file says what it is in its first key (docling-core writes `schema_name` first),
;; matched on the file's first bytes (`#:sniff`).
(define docling-sniff-rx #px#"^\\s*\\{\\s*\"schema_name\"\\s*:\\s*\"DoclingDocument\"")

;; Reading (the default) or Structure (docs/DOCLING-MODE-DESIGN.md §11.4, decisions R1 to R3): Structure
;; names each block in a gutter left of the text and shows what Reading tucks away (page headers and
;; footers, text found inside pictures). The setting keeps its old name.
(define-setting docling-show-labels
  #:contract boolean? #:default #f #:category "Docling"
  #:doc "Show Structure: name each block (Title, Heading 2, List Item, Caption, ...) in a margin left of the text, and show page headers, footers and text found inside pictures.")
(define-setting docling-show-furniture
  #:contract boolean? #:default #f #:category "Docling"
  #:doc "Show page headers and footers (Docling's furniture layer), dimmed, in the Reading view too. Structure always shows them.")

;; ---- the rendering ------------------------------------------------------------------------

;; text: the rendering as inserted, a placeholder character (U+FFFC) at every snip of one position
;; and the cells' text at a table. snips: (position . maker), in order: item heads, joins, tables
;; and pictures, made when inserted. gutter: the label margin's width, 0 when labels are hidden.
;; shown: the references of the blocks the page was rendered with (so the save half can tell a
;; block that is hidden from one that was merged away). paged?: whether the document has pages,
;; so a "Page n" line stands where they change. dir: the document's folder, for pictures.
;; Nothing else is kept: styles, margins, labels and strikes are read from the snips in the editor.
(struct layout (text snips gutter shown paged? dir) #:transparent)

(define (docling-document-of b) (send b local-ref 'docling-doc #f))
(define (layout-of b) (send b local-ref 'docling-layout #f))

;; The gutter (Structure only) is as wide as the longest name in the document plus its padding; it is
;; added outside the text's measure (the `measure-lead` local), so the text keeps its width and place.
(define gutter-pad 12)
(define gutter-min 48)
(define label-font (make-font #:size 10 #:family 'swiss))
(define measure-dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
(define (name-width s) (let-values ([(w h d a) (send measure-dc get-text-extent s label-font)]) w))
(define (gutter-for names)
  (inexact->exact (ceiling (max gutter-min (+ (* 2 gutter-pad) (for/fold ([w 0]) ([n (in-list names)]) (max w (name-width n))))))))
(define gutter-width gutter-min)               ; the narrowest gutter (kept for callers that ask)
(define list-indent 24)

;; ---- the names Structure shows (the Paragraph menu's office names, §11.2) ---------------------

(define (words-of label)
  (string-join (for/list ([w (in-list (string-split label "_"))])
                 (if (string=? w "") w (string-append (string-upcase (substring w 0 1)) (substring w 1))))
               " "))

;; The name of a block as a person calls it: kind, label and block as the head has them; `d` the
;; document, to tell text inside a picture.
(define (office-name kind label blk d [empty? #f])
  (case kind
    [(divider) #f]
    [(table) "Table"]
    [(picture) "Picture"]
    [(other) (case label
               [("key_value_region" "key_value_area") "Key-Value Region"]
               [("form_area" "field_region") "Form"]
               [else (words-of label)])]
    [else
     (cond
       [(and d blk (block-ref blk) (picture-text? d (block-ref blk))) "Text in Picture"]
       [else
        (case label
          [("title") "Title"]
          [("section_header") (format "Heading ~a" (min 6 (or (and blk (block-level blk)) 1)))]
          [("text" "paragraph")
           (cond [(and blk (member (block-layer blk) '("furniture" "background"))) "Furniture"]
                 [empty? "Text (empty)"]
                 [else "Text"])]
          [("list_item") "List Item"]
          [("checkbox_selected" "checkbox_unselected") "Checkbox"]
          [else (words-of label)])])]))

(define (heading-role b)
  (case (block-label b)
    [("title") 'heading-1]
    [("section_header") (string->symbol (format "heading-~a" (min 6 (add1 (or (block-level b) 1)))))]
    [else #f]))

;; The style key of a block's text: a list of roles, md-style's or this module's own.
(define (block-roles b)
  (append
   (cond [(heading-role b) => list] [else '()])
   (case (block-label b)
     [("code") '(code-block)]
     [("formula") '(code docling-formula)]
     [("caption") '(docling-caption)]
     [("footnote") '(docling-footnote)]
     [("page_header" "page_footer") '(docling-furniture)]
     [else '()])
   (if (member (block-layer b) '("furniture" "background")) '(docling-dim) '())))

(define (run-roles r)
  (append (if (run-bold r) '(strong) '())
          (if (run-italic r) '(emph) '())
          (if (run-underline r) '(docling-underline) '())
          (case (run-script r) [(super) '(docling-super)] [(sub) '(docling-sub)] [else '()])
          (if (run-link r) '(link) '())))

(define placeholder (string (integer->char #xFFFC)))

;; The rendering of `es` (entries, docling/structure.rkt) as text and snips: every paragraph starts
;; with an item-head snip (docling-edit.rkt), and a join snip stands between the runs of a paragraph.
;; `last-page`: the page the entry before them was on; `following`: the entry after them, which a
;; page line is drawn before when it is on another page (the line belongs to it, not to them).
;; Returns (values text snips), the snips' positions relative to the text.
(define (render-entries es #:labels? labels? #:paged? paged? #:dir dir #:last-page [last-page #f] #:following [following #f]
                        #:doc [d #f] #:gutter [gutter (if labels? gutter-width 0)])
  (define out (open-output-string))
  (define pos 0)
  (define snips '())
  (define (emit! s) (write-string s out) (set! pos (+ pos (string-length s))))
  ;; a snip of `(string-length text)` positions, whose placeholder text is `text`
  (define (snip! maker text) (set! snips (cons (cons pos maker) snips)) (emit! text))
  (define (head! info) (snip! (lambda () (new docling-head% [info info])) placeholder))
  (define (end-para!) (emit! "\n"))
  ;; an item's text: a line break inside it is a snip of one position (docling-edit.rkt), not a paragraph's end
  (define (emit-text! text)
    (let loop ([from 0])
      (define m (regexp-match-positions #rx"[\r\n]" text from))
      (cond
        [(not m) (emit! (substring text from))]
        [else
         (emit! (substring text from (caar m)))
         (define ch (string-ref text (caar m)))
         (snip! (lambda () (new docling-break% [ch ch])) placeholder)
         (loop (cdar m))])))
  (define (divider! page)
    (head! (hd 'divider #f #f 0 #f #f))
    (emit! (format "Page ~a" page))
    (end-para!))
  ;; captions with their table (above) or picture (below): the page's order, not the file's
  (for ([en (in-list (if d (float-display es d) es))])
    (define b (entry-block en))
    (define page (block-page b))
    (when (and paged? page last-page (not (= page last-page))) (divider! page))
    (when page (set! last-page page))
    (define label (block-label b))
    ;; text inside a picture (shown in Structure only) sits one step in from its picture
    (define depth (+ (block-depth b) (if (and d (block-ref b) (picture-text? d (block-ref b))) 1 0)))
    (define place (entry-place en))
    (case (block-kind b)
      [(text)
       (head! (hd 'text (struct-copy block b [runs '()]) label depth
                  (and (pair? (block-runs b)) (car (block-runs b))) place))
       (for ([r (in-list (block-runs b))] [k (in-naturals)])
         (when (> k 0) (snip! (lambda () (new docling-join% [run r])) " "))
         (emit-text! (run-text r)))
       (end-para!)]
      [(table)
       (head! (hd 'table b label depth #f place))
       (cond
         [(or (zero? (block-rows b)) (zero? (block-cols b))) (emit! "[empty table]")]
         [else
          ;; the grid stands for its cells' text (docling-table.rkt), so Find and Copy see it
          (define rows (block-rows b)) (define cols (block-cols b)) (define cells (block-cells b))
          (define indent (+ gutter (* list-indent depth)))   ; its paragraph's margin
          (snip! (lambda () (new table-snip% [rows rows] [cols cols] [cells cells] [indent indent]))
                 (table-plain-text rows cols cells))])
       (end-para!)]
      [(picture)
       (head! (hd 'picture b label depth #f place))
       (define source (picture-source (block-image b) dir))
       (define size (block-image-size b))
       (define box (and paged? d (not source) (prov-size d (block-ref b))))
       (cond
         [source (snip! (lambda () (new picture-snip% [source source]
                                        [width (and size (car size))]
                                        [height (and size (cdr size))]))
                        placeholder)]
         ;; a PDF's picture with no image (§11.3): its box's proportions, and a way to its source page
         [box (snip! (lambda () (new picture-snip% [source #f] [width (car box)] [height (cdr box)]
                                     [label (format "Picture on page ~a — Show Source Page" (or (block-page b) "?"))]
                                     [on-click picture-clicked!]))
                     placeholder)]
         [else (emit! "[picture]")])
       (end-para!)]
      [else
       (head! (hd 'other b label depth #f place))
       ;; a key-value region or form: its graph as a key/value list (§11.6), read-only
       (define-values (kvs loose) (if (and d (block-ref b)) (graph-entries (docling-item d (block-ref b))) (values #f '())))
       (cond
         [kvs (snip! (lambda () (new kv-snip% [entries kvs] [loose loose]
                                     [title (if (member label '("form" "form_area")) "Form" "Key-Value Region")]))
                     (kv-plain-text kvs loose))]
         [else (emit! (format "[~a]" label))])
       (end-para!)]))
  (let ([page (and following (block-page (entry-block following)))])
    (when (and paged? page last-page (not (= page last-page))) (divider! page)))
  (values (get-output-string out) (reverse snips)))

;; Builds the rendering of `d` as a layout. `dir`: the document's folder, where Docling's
;; "referenced" pictures are.
;; ---- Check Conversion (§11.5, #517 and #518) --------------------------------------------------------
;;
;; Marks of likely conversion errors (docling/check.rkt), shown in Structure: the block's name in the
;; warning color with a dot before it. Computed when asked (Check Conversion, Next and Previous Mark, a
;; fix), never while typing; kept as (block reference . mark) and shown while they still name the block.

(define-setting docling-checks
  #:contract (lambda (v) (and (list? v) (andmap symbol? v))) #:default check-kinds #:category "Docling"
  #:doc "Which Check Conversion checks run: heading, split, no-title, caption, accents, letter-spacing, formula, picture-text.")

(define (docling-compute-marks! b)
  (define pairs (page-entries b))
  (define marks (check-blocks (map (lambda (x) (entry-block (cdr x))) pairs) (docling-document-of b)
                              #:enabled (setting-ref 'docling-checks)))
  (define keyed (for/list ([m (in-list marks)]) (cons (block-ref (entry-block (cdr (list-ref pairs (mark-index m))))) m)))
  (send b local-set! 'docling-marks keyed)
  keyed)

(define (docling-marks b) (send b local-ref 'docling-marks '()))

;; The mark on paragraph `p`, or #f.
(define (docling-paragraph-mark b p)
  (define i (paragraph-info b p))
  (and i (hd-block i) (let ([x (assoc (block-ref (hd-block i)) (docling-marks b))]) (and x (cdr x)))))

;; The paragraphs that have marks, in page order.
(define (marked-paragraphs b)
  (define refs (for/hash ([x (in-list (docling-marks b))]) (values (car x) #t)))
  (for*/list ([p (in-range (add1 (send b last-paragraph)))]
              [i (in-value (paragraph-info b p))]
              #:when (and i (hd-block i) (hash-ref refs (block-ref (hd-block i)) #f)))
    p))

;; Next Mark (dir 1) or Previous Mark (-1) from the caret (#:first? the first mark), after checking
;; again; the paragraph or #f.
(define (docling-goto-mark! b dir #:first? [first? #f])
  (docling-compute-marks! b)
  (define here (if first? -1 (send b position-paragraph (send b get-start-position))))
  (define ps (marked-paragraphs b))
  (define p (if (> dir 0)
                (or (for/first ([p (in-list ps)] #:when (> p here)) p) (and (pair? ps) (car ps)))
                (or (for/last ([p (in-list ps)] #:when (< p here)) p) (and (pair? ps) (last ps)))))
  (when p
    (send b set-position (add1 (send b paragraph-start-position p)))
    (send b scroll-to-position (send b paragraph-start-position p)))
  p)

;; Applies the fix of the mark on the caret's paragraph; #t when there was one.
(define (docling-fix-mark! b)
  (define p (send b position-paragraph (send b get-start-position)))
  (define m (docling-paragraph-mark b p))
  (when m
    (define fix (mark-fix m))
    (case (car fix)
      [(type) (docling-set-type! b (cadr fix) (caddr fix))]
      [(join)
       ;; a sentence split at a break: joined with the space the break took (Backspace joins without one)
       (send b begin-edit-sequence)
       (define prev-end (send b paragraph-end-position (sub1 p)))
       (unless (regexp-match? #px"\\s$" (send b get-text (max 0 (sub1 prev-end)) prev-end))
         (send b insert " " prev-end))
       (send b set-position (add1 (send b paragraph-start-position p)))
       (docling-merge-back! b)
       (send b end-edit-sequence)]
      [(accents) (docling-map-paragraph! b p fix-accents)]
      [(letter-spacing) (docling-map-paragraph! b p remove-letter-spacing)]
      [(use-orig) (docling-use-original-text! b p)]
      [(delete-picture-text) (docling-delete-picture-text! b (cadr fix))])
    (docling-compute-marks! b))
  (and m #t))

;; Each run of paragraph `p` given the text `f` makes of it, as one undo step; joins and runs stay.
(define (docling-map-paragraph! b p f)
  (define parts (or (paragraph-runs b p) '()))
  (define edits
    (for*/list ([part (in-list parts)]
                [old (in-value (send b get-text (vector-ref part 1) (vector-ref part 2)))]
                [new (in-value (f old))]
                #:unless (string=? old new))
      (list (vector-ref part 1) (vector-ref part 2) new)))
  (unless (null? edits)
    (send b begin-edit-sequence)
    (for ([e (in-list (reverse edits))])
      (send b delete (car e) (cadr e))
      (send b insert (caddr e) (car e)))
    (send b end-edit-sequence)))

;; A formula the converter could not read: its `text` becomes its `orig`, which the reader then corrects.
(define (docling-use-original-text! b p)
  (define i (paragraph-info b p))
  (define it (and i (hd-block i) (docling-item (docling-document-of b) (block-ref (hd-block i)))))
  (define orig (and it (jref it "orig" #f)))
  (when (and (string? orig) (paragraph-runs b p))
    (define ps (send b paragraph-start-position p))
    (define pe (send b paragraph-end-position p))
    (send b begin-edit-sequence)
    (when (> pe (add1 ps)) (send b delete (add1 ps) pe))
    (send b insert (single-paragraph-text orig) (add1 ps))
    (send b end-edit-sequence)))

;; The text a converter found inside the picture `pic` removed from the document (Structure shows it),
;; as one undo step: the blocks go from the page, and the save half deletes their items.
(define (docling-delete-picture-text! b pic)
  (define d (docling-document-of b))
  (define (inside? e)
    (let loop ([r (block-ref (entry-block e))] [k 0])
      (define it (and (string? r) (docling-item d r)))
      (define parent (and it (jref (jref it "parent" #f) "$ref" #f)))
      (cond [(or (not parent) (> k 64)) #f] [(equal? parent pic) (picture-text? d (block-ref (entry-block e)))] [else (loop parent (add1 k))])))
  (define es (map cdr (page-entries b)))
  (define kept (filter (lambda (e) (not (inside? e))) es))
  (unless (= (length kept) (length es)) (replace-entries! b kept)))

;; ---- the look by origin (§11.3) ---------------------------------------------------------------

;; Whether a document came from pages (a PDF or an image), so it shows page breaks and its pictures'
;; boxes: by its origin, or, with no origin (the 10-Q's XBRL reader writes none), by having pages.
(define (paged-origin? d)
  (define v (jdoc-value d))
  (define mt (jref* v "origin" "mimetype"))
  (cond [(string? mt) (or (regexp-match? #rx"^application/pdf" mt) (regexp-match? #rx"^image/" mt))]
        [else (let ([pages (jref v "pages" #f)]) (and (jobj? pages) (pair? (jobj-fields pages))))]))

;; An item's first provenance box as (width . height) in points, or #f.
(define (prov-size d ref)
  (define bb (jref* (docling-item d ref) "prov" 0 "bbox"))
  (define (n k) (let ([x (and (jobj? bb) (jnumber (jref bb k #f)))]) (and (real? x) x)))
  (define-values (l t r bt) (values (n "l") (n "t") (n "r") (n "b")))
  (and l t r bt (> (abs (- r l)) 1) (> (abs (- t bt)) 1) (cons (abs (- r l)) (abs (- t bt)))))

;; A picture placeholder clicked: the caret goes to its paragraph and the source page opens
;; (lang-docling.rkt answers the hook with Show Source Page).
(define (picture-clicked! snip)
  (define admin (send snip get-admin))
  (define ed (and admin (send admin get-editor)))
  (when ed
    (define pos (send ed get-snip-position snip))
    (send ed set-position pos)
    (run-hook 'docling-show-source-page ed)))

;; Go to Page: the caret to the first paragraph that came from page `n`; #f when no paragraph did.
(define (docling-go-to-page! b n)
  (for/first ([p (in-range (add1 (send b last-paragraph)))]
              #:when (let ([i (paragraph-info b p)]) (and i (hd-block i) (eqv? (block-page (hd-block i)) n))))
    (send b set-position (add1 (send b paragraph-start-position p)))
    (send b scroll-to-position (send b paragraph-start-position p))
    p))

(define (docling-paged? b) (let ([l (layout-of b)]) (and l (layout-paged? l))))

(define (build-layout d #:labels? labels? #:furniture? furniture? #:dir [dir #f])
  ;; text a converter found inside pictures (a chart's labels) is shown with the labels only: docling-core
  ;; leaves it out too (`traverse_pictures` is false by default); hidden is not gone (`shown`)
  (define blocks (docling-blocks d #:furniture? furniture? #:picture-text? labels?))
  (define paged? (and (paged-origin? d) (for/or ([b (in-list blocks)]) (and (block-page b) #t))))
  (define gutter (if labels? (blocks-gutter blocks d) 0))
  (define-values (text snips)
    (render-entries (map (lambda (b) (entry b #f)) blocks) #:labels? labels? #:paged? paged? #:dir dir
                    #:doc d #:gutter gutter))
  (layout text snips gutter (map block-ref blocks) paged? dir))

(define (blocks-gutter blocks d)
  (gutter-for (filter values (for/list ([b (in-list blocks)])
                               (office-name (block-kind b) (block-label b) b d
                                            (andmap (lambda (r) (string=? (run-text r) "")) (block-runs b)))))))

;; ---- styles -------------------------------------------------------------------------------

(define md-roles '(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6 strong emph code code-block link))

;; Sub- and superscript start from the shared delta (strike.rkt); the rest is added to it. Sizes, slants
;; and colors are the document style sheet's (doc-style.rkt), shared with Markdown notes.
(define own-sheet-roles '((docling-caption . caption) (docling-footnote . footnote) (docling-furniture . furniture)
                          (docling-divider . page-number)))
(define (own-delta roles)
  (define script (cond [(memq 'docling-super roles) 'super] [(memq 'docling-sub roles) 'sub] [else #f]))
  (define d (if script (script-delta script) (make-object style-delta%)))
  (define sheet (for/list ([r (in-list roles)] #:when (assq r own-sheet-roles)) (document-style (cdr (assq r own-sheet-roles)))))
  (define size
    (for/fold ([m (if script (document-style-size 'script) 1.0)]) ([st (in-list sheet)]) (* m (doc-style-size st))))
  (unless (= size 1.0) (send d set-size-mult size))
  (when (memq 'docling-underline roles) (send d set-underlined-on #t))
  (when (or (memq 'docling-formula roles) (ormap doc-style-italic? sheet)) (send d set-style-on 'italic))
  (define fg (or (and (memq 'docling-dim roles) 'text-2) (for/or ([st (in-list sheet)]) (doc-style-fg st))))
  (when fg (send d set-delta-foreground (color-token fg)))
  d)

(define style-cache (make-hash))
(add-hook! 'document-styles-changed (lambda () (hash-clear! style-cache)))
(define (style-for base-name key)
  (hash-ref! style-cache (list* (current-theme-name) base-name key)
             (lambda ()
               (define base (markdown-style-for base-name (filter (lambda (r) (memq r md-roles)) key)))
               (define own (filter (lambda (r) (not (memq r md-roles))) key))
               (if (null? own)
                   base
                   (send editor-style-list find-or-create-style base (own-delta own))))))

;; ---- comments (Shared foundations item 6) ----------------------------------------------------

;; Docling stores a comment in the notes layer, one text item per comment in a comment_section
;; group that the commented items list (docs/DOCLING-MODE-DESIGN.md §0). They are read from the
;; loaded document with the page and shown in the shared Comments panel, through Track 3's session
;; store: filled at load and after every re-render, which clears `outdated`, and carried across
;; edits by the store itself (an anchor is the commented paragraph's text).
;;
;; They are edited on the page's blocks (dl-comments-edit): adding, editing or deleting one changes the
;; `comments` of the block of the paragraph it is on and puts that paragraph back, as the structure
;; commands do, so it is one undo step, the annotations are made again from the blocks, and the save half
;; (docling/sync.rkt) writes the notes layer from the blocks. The store itself only carries ranges.
;; The capabilities are add, edit and delete: Docling's comment has no replies or resolved state. The
;; document's own read-only reason, if it has one, is what `editable` says.
(define comment-store (make-session-store))
(define docling-annotation-provider
  (make-annotation-provider
   #:list (annotation-provider-list comment-store)
   #:add! (lambda (b a) (add-comment! b a))
   #:update! (lambda (b a) (edit-comment! b a))
   #:delete! (lambda (b a) (delete-comment! b a))
   #:editable (lambda (doc) (or (send doc read-only-reason) #t))
   #:capabilities (lambda (doc) '(add edit delete))))

;; "2026-01-04T05:48:07.000+00:00" -> seconds since the epoch, or #f.
(define (iso->seconds s)
  (define m (and (string? s)
                 (regexp-match #px"^(\\d{4})-(\\d\\d)-(\\d\\d)[T ](\\d\\d):(\\d\\d):(\\d\\d)(?:\\.\\d+)?(Z|[+-]\\d\\d:?\\d\\d)?$" s)))
  (and m
       (with-handlers ([exn:fail? (lambda (e) #f)])
         (define-values (y mo d h mi sec) (apply values (map string->number (take (cdr m) 6))))
         (define zone (list-ref m 7))
         (define offset (if (and zone (not (equal? zone "Z")))
                            (let* ([sign (if (char=? (string-ref zone 0) #\-) -1 1)]
                                   [digits (regexp-replace #rx":" (substring zone 1) "")])
                              (* sign (+ (* 3600 (string->number (substring digits 0 2))) (* 60 (string->number (substring digits 2))))))
                            0))
         (- (find-seconds sec mi h d mo y #f) offset))))

;; Each (comment, commented item) of the page as it is, in reading order: (list id paragraph comment). The
;; id is the comment group's reference and the item's place among those that list it (a comment can
;; name several items); a group with several texts is named by each text's own.
(define (comment-sites b)
  (define d (docling-document-of b))
  (define seen (make-hash))
  (for*/list ([p (in-range (add1 (send b last-paragraph)))]
              [i (in-value (paragraph-info b p))]
              #:when (and i (hd-block i))
              [c (in-list (block-comments (hd-block i)))])
    (define text-ref (comment-ref c))
    (define parent (let ([x (docling-item d text-ref)]) (and x (jref (jref x "parent" #f) "$ref" #f))))
    (define group (and parent (regexp-match? #rx"^#/groups/" parent)
                       (let ([g (docling-item d parent)]) (and g (= 1 (length (jref g "children" '())))))
                       parent))
    (define key (or group text-ref))
    (define n (hash-ref seen key 0))
    (hash-set! seen key (add1 n))
    (list (cons key n) p c)))

;; The annotations of the page as it is: one for each (comment, commented item), anchored on that
;; item's text.
(define (page-annotations b)
  (for/list ([s (in-list (comment-sites b))])
    (define p (cadr s))
    (define c (caddr s))
    (make-annotation #:id (car s)
                     #:anchor (make-anchor b (cons (add1 (send b paragraph-start-position p)) (send b paragraph-end-position p)))
                     #:author (or (comment-author c) "")
                     #:time (iso->seconds (comment-time c))
                     #:text (comment-text c))))

;; ---- changing comments (dl-comments-edit) ------------------------------------------------------

(define (site-of b a)
  (or (for/first ([s (in-list (comment-sites b))] #:when (equal? (car s) (annotation-id a))) s)
      (raise-user-error 'comments "That comment is no longer in the document.")))

;; The page with paragraph `p`'s block given the comments `(f comments)`: the paragraph is put back as
;; one edit, and the selection stays. Only a text paragraph holds comments here.
(define (change-comments! b p f)
  (define pairs (page-entries b))
  (define j (entry-index-of pairs p))
  (unless (and j (docling-editable? b)) (raise-user-error 'comments "This document cannot be changed now."))
  (define es (map cdr pairs))
  (define e (list-ref es j))
  (define blk (entry-block e))
  (unless (eq? (block-kind blk) 'text)
    (raise-user-error 'comments "Comments can be added to text, not to a table or picture, in a Docling document yet."))
  (define s (send b get-start-position))
  (define e* (send b get-end-position))
  (replace-entries! b (list-set es j (struct-copy entry e [block (struct-copy block blk [comments (f (block-comments blk))])])))
  (send b set-position (min s (send b last-position)) (min e* (send b last-position))))

(define next-comment 0)

;; The annotation as the panel makes it (its author, its time, its text and where it anchors): a comment
;; on the paragraph that holds the start of the range, as a reference of its own until it is saved.
(define (add-comment! b a)
  (define loc (anchor-locator (annotation-anchor a)))
  (define p (send b position-paragraph (if (offset-range? loc) (car loc) 0)))
  (define author (let ([n (annotation-author a)]) (and (not (string=? n "")) n)))
  (set! next-comment (add1 next-comment))
  (define ref (format "new:comment:~a" next-comment))
  (define c (comment author (and author (let ([i (author-initials author)]) (and (not (string=? i "")) i)))
                     (and (annotation-time a) (seconds->comment-time (annotation-time a)))
                     (annotation-text a) ref))
  (change-comments! b p (lambda (cs) (append cs (list c))))
  (or (find-annotation b (cons ref 0)) a))

;; The panel's edit: the comment's text, its author and time as they were.
(define (edit-comment! b a)
  (define s (site-of b a))
  (define c (caddr s))
  (unless (equal? (comment-text c) (annotation-text a))
    (change-comments! b (cadr s)
                      (lambda (cs) (for/list ([x (in-list cs)])
                                     (if (equal? (comment-ref x) (comment-ref c)) (struct-copy comment x [text (annotation-text a)]) x))))))

(define (delete-comment! b a)
  (define s (site-of b a))
  (define c (caddr s))
  (change-comments! b (cadr s) (lambda (cs) (filter (lambda (x) (not (equal? (comment-ref x) (comment-ref c)))) cs))))

(define (set-annotations! b as) (session-store-set! comment-store b as))

;; ---- view lifecycle -----------------------------------------------------------------------

;; Changes the editor outside undo's record of the modified state: styling, and the view's own
;; rendering. A read-only document (a newer schema) is unlocked for the moment and locked again
;; (buffer% `call-with-write-access`).
(define (with-write-access b thunk)
  (define was-modified? (send b is-modified?))
  (send b call-with-write-access
        (lambda ()
          (send b begin-edit-sequence #f #f)
          (dynamic-wind void thunk (lambda () (send b end-edit-sequence)))))
  (unless (eq? was-modified? (send b is-modified?)) (send b set-modified was-modified?)))

;; Replaces the editor's text outside undo, the way buffer% loads a file. `text` holds, where
;; each snip goes, as many characters as the snip has positions (U+FFFC for a head or a picture,
;; a space for a join, the cells' text for a table): the text between is inserted as text, each
;; snip in its place.
(define (replace-text! b text snips)
  (call-rendering
   (lambda ()
     (send b set-max-undo-history 0)
     (send b erase)
     (let loop ([from 0] [snips snips])
       (cond
         [(null? snips) (send b insert (substring text from) (send b last-position))]
         [else
          (define at (car (car snips)))
          (define snip ((cdr (car snips))))
          (send b insert (substring text from at) (send b last-position))
          (send b insert snip (send b last-position))
          (loop (+ at (send snip get-count)) (cdr snips))]))
     (send b set-max-undo-history 'forever)
     (send b set-position 0))))

(define (render! b)
  (define d (docling-document-of b))
  (define p (send b get-path))
  (define structure? (setting-ref 'docling-show-labels))
  (define l (build-layout d #:labels? structure?
                          #:furniture? (or structure? (setting-ref 'docling-show-furniture))
                          #:dir (and p (path-only p))))
  (send b local-set! 'docling-layout l)
  (send b local-set! 'measure-lead (layout-gutter l))
  (send b local-set! 'docling-render-version (send b edit-version))
  (send b local-remove! 'docling-saved)
  (with-write-access b (lambda () (replace-text! b (layout-text l) (layout-snips l))))
  (send b local-set! 'docling-paragraphs (send b last-paragraph))
  (set-annotations! b (page-annotations b)))

;; The schema this mode reads: docling-core's CURRENT_VERSION when it was written.
(define known-major 1)
(define known-minor 10)
(define (newer-schema? v)
  (define m (and (string? v) (regexp-match #px"^(\\d+)\\.(\\d+)" v)))
  (and m (let ([major (string->number (cadr m))] [minor (string->number (caddr m))])
           (or (not (= major known-major)) (> minor known-minor)))))

;; Read-only with a reason (Shared foundations item 7): a schema newer than the mode knows. Every
;; other Docling document can be edited.
(define (read-only-why d)
  (define v (docling-version d))
  (and (newer-schema? v)
       (format "This Docling document uses schema ~a, newer than Rackmac reads (~a.~a), so it is open read-only."
               v known-major known-minor)))

;; Shows the file's JSON as the page; #f (and nothing changed) when it is not a Docling document.
(define (show-json! b text)
  (define d (with-handlers ([exn:fail:json-syntax? (lambda (e) #f)]) (string->jdoc text)))
  (cond
    [(and d (docling-document? d))
     (define why (read-only-why d))
     (send b local-remove! 'docling-source)
     (send b local-remove! 'document-style)
     (send b local-set! 'docling-doc d)
     (if why (send b local-set! 'file-note why) (send b local-remove! 'file-note))   ; what open-file! says on opening
     (send b set-read-only! why)
     (render! b)
     #t]
    [else
     (send b local-remove! 'docling-doc)
     (send b local-remove! 'docling-layout)
     #f]))

;; on-enable, when the editor holds the JSON (the Language was switched from another). Opening a
;; file or restoring a backup sets the Language on an empty editor and hands the file's bytes to
;; the codec's load half (`docling-load!`), so the editor never holds megabytes of JSON.
(define (docling-view-enable! b)
  (define text (send b document-text))
  (unless (or (string=? text "") (show-json! b text))
    (message "~a is not a Docling document, so it is shown as text." (send b get-name))))

;; Whether the editor still holds the page (it does not after the file is reloaded: the editor
;; is emptied before the Language is set again).
(define (page-present? b)
  (define l (layout-of b))
  (if (and l (positive? (string-length (layout-text l))))
      (and (paragraph-head b 0) #t)
      (zero? (send b last-position))))

;; The document as the page holds it now: the loaded document with the edits written in.
(define (docling-edited-document b)
  (define es (editor-entries b))
  (define l (layout-of b))
  (blocks->jdoc (docling-document-of b) (entries-blocks es)
                #:shown (and l (layout-shown l)) #:places (entries-places es)))

;; on-disable: the JSON, with the edits, goes back in the editor, unless the page was replaced
;; meanwhile (reloading the file empties the editor before the Language is set again).
(define (docling-view-disable! b)
  (define d (docling-document-of b))
  (when (and d (page-present? b))
    (define json (jdoc->string (docling-edited-document b)))
    (with-write-access b (lambda () (replace-text! b json '()))))
  (send b set-read-only! #f)
  (set-annotations! b '())
  (send b local-remove! 'docling-doc)
  (send b local-remove! 'docling-layout)
  (send b local-remove! 'docling-saved)
  (send b local-remove! 'file-note)
  (send b local-remove! 'docling-source)
  (send b local-remove! 'document-style)
  (for ([p (in-range (add1 (send b last-paragraph)))])
    (send b set-paragraph-margins p 0 0 0)
    (send b set-paragraph-alignment p 'left)))

;; ---- the JSON view (⌥⌘U) ---------------------------------------------------------------------

;; Show JSON: the editor holds the document's JSON, as the page would save it, read-only (a
;; hand-edited reference can break the tree, and the mode has no validator: decision 5). Show Page
;; reads it again. Undo history does not cross the switch.
(define (docling-source-view? [b (current-buffer)]) (send b local-ref 'docling-source #f))

(define source-reason "This is the document's JSON, read-only. Show Page returns to the page.")

(define (docling-show-source! b)
  (when (docling-document-of b)
    (define json (jdoc->string (docling-edited-document b)))
    (set-annotations! b '())
    (send b local-remove! 'docling-doc)
    (send b local-remove! 'docling-layout)
    (send b local-remove! 'docling-saved)
    (send b local-remove! 'file-note)
    (send b local-set! 'docling-source #t)
    (send b local-set! 'document-style "Standard")
    (with-write-access b
      (lambda ()
        (replace-text! b json '())
        (for ([p (in-range (add1 (send b last-paragraph)))])
          (send b set-paragraph-margins p 0 0 0)
          (send b set-paragraph-alignment p 'left))
        (send b restyle-document!)))
    (send b set-read-only! source-reason)))

(define (docling-show-page! b)
  (when (docling-source-view? b)
    (define text (send b document-text))
    (send b set-read-only! #f)
    (cond [(show-json! b text) (docling-highlight! b)]
          [else (send b local-remove! 'docling-source)])))

;; ---- headings: the Outline (Track 3's capability, headings.rkt) -----------------------------------

;; The title and section headers of the page, as the Outline lists them: a title is level 1 and a
;; section header of level n is n + 1 (as the page draws them), the text is the paragraph's.
(define (docling-headings b)
  (for*/list ([p (in-range (add1 (send b last-paragraph)))]
              [i (in-value (paragraph-info b p))]
              #:when (and i (eq? (hd-kind i) 'text) (member (hd-label i) '("title" "section_header")))
              [ps (in-value (send b paragraph-start-position p))]
              [pe (in-value (send b paragraph-end-position p))])
    (doc-heading (if (equal? (hd-label i) "title") 1 (min 6 (add1 (or (block-level (hd-block i)) 1))))
                 (add1 ps) pe
                 (string-trim (send b get-text (add1 ps) pe)))))

;; ---- styling, read from the snips -----------------------------------------------------------

;; The roles a paragraph's text has by its kind and block, before any run's formatting.
(define (paragraph-roles b p i)
  (define blk (hd-block i))
  (case (hd-kind i)
    [(text) (block-roles blk)]
    [(table picture)
     (define after (send (paragraph-head b p) next))
     (if (or (is-a? after table-snip%) (is-a? after picture-snip%))
         (block-roles blk)
         (append '(docling-dim) (block-roles blk)))]       ; "[empty table]", "[picture]"
    [(other)
     (define after (send (paragraph-head b p) next))
     (if (is-a? after kv-snip%) (block-roles blk) (append '(docling-dim) (block-roles blk)))]
    [(divider) '(docling-divider)]
    [else '()]))

;; Styles paragraph `p` from its snips: a text paragraph run by run (the head with the first run,
;; each join with the run it introduces, so a character typed at a run's edge takes that run's
;; look); any other paragraph as one.
(define (restyle-paragraph! b p base-name)
  (define i (paragraph-info b p))
  (when i
    (define ps (send b paragraph-start-position p))
    (define pe (send b paragraph-end-position p))
    (define roles (paragraph-roles b p i))
    (cond
      [(eq? (hd-kind i) 'text)
       (for ([part (in-list (paragraph-runs b p))] [k (in-naturals)])
         (define r (vector-ref part 0))
         (send b change-style (style-for base-name (append roles (if r (run-roles r) '())))
               (if (= k 0) ps (sub1 (vector-ref part 1))) (vector-ref part 2)))]
      [else (send b change-style (style-for base-name roles) ps pe)])))

;; ---- spacing and indents (docs/DOCLING-MODE-DESIGN.md §11.2, decision R6) ----------------------
;;
;; Docling has no field for the space around a paragraph, and text% none for space before one; the
;; view draws it, as Word's built-in styles space their paragraphs, through the item head's height.
;; In body lines (the base style's line height), so it follows zoom with the type.

;; The kind of spacing a paragraph takes, from its head.
(define (space-role i)
  (case (hd-kind i)
    [(divider) 'divider]
    [(table picture other) 'float]
    [else
     (case (hd-label i)
       [("title") 'title]
       [("section_header") (case (or (block-level (hd-block i)) 1) [(1) 'heading-1] [(2) 'heading-2] [else 'heading-3])]
       [("list_item" "checkbox_selected" "checkbox_unselected") 'list]
       [("caption") 'caption]
       [else 'body])]))

;; Lines of space above a paragraph of role `cur` after one of role `prev` (#f: the first paragraph),
;; from the document style sheet. Headings take their own space; a list's items sit together; under a
;; heading, body text sits close.
(define (space-lines prev cur)
  (define after-heading? (memq prev '(title heading-1 heading-2 heading-3)))
  (cond
    [(not prev) 0]
    [(eq? cur 'title) (space-before-lines 'heading-1)]       ; a Title is drawn as a note's heading 1
    [(eq? cur 'heading-1) (space-before-lines 'heading-2)]   ; a Docling Heading n as a note's heading n+1
    [(eq? cur 'heading-2) (space-before-lines 'heading-3)]
    [(eq? cur 'heading-3) (space-before-lines 'heading-4)]
    [(eq? cur 'caption) (space-before-lines 'caption)]
    [(and (eq? cur 'list) (eq? prev 'list)) 0]
    [after-heading? (space-before-lines 'under-heading)]
    [(eq? cur 'list) (space-before-lines 'list)]
    [else (space-before-lines 'body)]))

(define (base-line-height b)
  (define f (send (send (send b get-style-list) find-named-style (send b default-style-name)) get-font))
  (let-values ([(w h d a) (send measure-dc get-text-extent "Xg" f)]) h))

(define (set-paragraph-layout! b p g)
  (define i (paragraph-info b p))
  (when i
    (define left (+ g (* list-indent (hd-depth i))))
    (define head (paragraph-head b p))
    ;; a list item's marker hangs in the indent: wrapped lines start under its text
    (define glyph (head-glyph i))
    (define hang (if (string=? glyph "") 0
                     (let-values ([(w h d a) (send measure-dc get-text-extent glyph (send (send head get-style) get-font))]) w)))
    (send b set-paragraph-margins p left (+ left hang) 0)
    (send b set-paragraph-alignment p (case (hd-kind i) [(divider) 'right] [(picture) 'center] [else 'left]))
    (define prev (and (> p 0) (paragraph-info b (sub1 p))))
    (send head set-space-above! (inexact->exact (round (* (base-line-height b) (space-lines (and prev (space-role prev)) (space-role i))))))))

;; The highlighter: every paragraph's styles, margins and alignment, from the snips. The
;; editor's last paragraph is the empty one after the final line break, which keeps the
;; default margins.
(define (docling-highlight! b)
  (define l (layout-of b))
  (when l
    (with-write-access b
      (lambda ()
        (define base-name (send b default-style-name))
        (send b change-style (send (send b get-style-list) find-named-style base-name) 0 'end)
        (for ([p (in-range (add1 (send b last-paragraph)))])
          (restyle-paragraph! b p base-name)
          (set-paragraph-layout! b p (layout-gutter l)))))
    (run-hook 'document-restyled b 0 (send b last-position))))

;; The Language's `restyle-edit` (buffer.rkt): after an edit, a line break that got in anyway (text
;; inserted by a service that skips the Enter command and the paste converter) becomes a space,
;; since a paragraph is split only by the Enter command; then the paragraph it touched is styled
;; again from its snips.
(define (docling-restyle-edit! b start old-end new-len)
  (when (and (layout-of b) (not (rendering?)))      ; the view's own rendering is styled once, afterwards
    (repair-line-breaks! b start new-len)
    (define first (send b position-paragraph (min start (send b last-position))))
    (define last (send b position-paragraph (min (+ start new-len) (send b last-position))))
    (define g (layout-gutter (layout-of b)))
    (with-write-access b
      (lambda ()
        (for ([p (in-range first (add1 last))])
          (restyle-paragraph! b p (send b default-style-name))
          (when (> last first) (set-paragraph-layout! b p g)))
        (when (and (> last first) (< last (send b last-paragraph))) (set-paragraph-layout! b (add1 last) g))))
    ;; undoing or redoing a structural command brings paragraphs and their heads back: the comments
    ;; are anchored again when the paragraphs are not the number they were
    (unless (eqv? (send b local-ref 'docling-paragraphs #f) (send b last-paragraph))
      (send b local-set! 'docling-paragraphs (send b last-paragraph))
      (when (docling-document-of b) (set-annotations! b (page-annotations b))))
    (run-hook 'document-restyled b (send b paragraph-start-position first) (send b paragraph-end-position last))))

(define (repair-line-breaks! b start new-len)
  (when (and (> new-len 0) (docling-shown-in? b))
    (define inserted (send b get-text start (min (+ start new-len) (send b last-position))))
    ;; a break that ends a paragraph (a head follows it, or the document ends) is a structural undo
    ;; or redo bringing paragraphs back; any other is a stray one
    (define (stray? at)
      (define next (add1 at))
      (and (not (let ([sn (send b find-snip next 'before)]) (and sn (docling-break? sn))))   ; a break snip reads as a line break
           (< next (send b last-position))
           (let ([sn (send b find-snip next 'after-or-none)])
             (not (and sn (docling-head? sn) (= (send b get-snip-position sn) next))))))
    (define breaks (filter (lambda (m) (stray? (+ start (car m)))) (regexp-match-positions* #rx"[\r\n]" inserted)))
    (unless (null? breaks)
      (call-rendering
       (lambda ()
         (send b begin-edit-sequence)
         (for ([m (in-list (reverse breaks))])
           (send b delete (+ start (car m)) (+ start (cdr m)))
           (send b insert " " (+ start (car m))))
         (send b end-edit-sequence))))))

(define (docling-rerender! b)
  (when (docling-document-of b)
    ;; keep the person's edits: render the document as the page holds it now
    (send b local-set! 'docling-doc (docling-edited-document b))
    (render! b)
    (docling-highlight! b)))

;; Space reserved above paragraph `p`'s text, in pixels (its head's, set by `set-paragraph-layout!`).
(define (paragraph-space-above b p)
  (define h (paragraph-head b p))
  (if h (send h get-space-above) 0))

;; The blocks the page would show with Structure `on?`: the same as now unless hidden items appear or go.
(define (shown-with b on?)
  (map block-ref (docling-blocks (docling-edited-document b)
                                 #:furniture? (or on? (setting-ref 'docling-show-furniture))
                                 #:picture-text? on?)))

;; Show Structure on or off for `b` (the setting is the caller's). Only the gutter changes when nothing
;; hidden appears or disappears: margins and painting, so the page, its undo and its line breaks stay.
;; When hidden items (page headers, text inside pictures) come or go the page is rendered again, which
;; makes the edited document the new base and clears undo (§10.6); the person is told when that loses
;; edits they could have undone.
(define (docling-set-structure! b on?)
  (define l (layout-of b))
  (when (and l (docling-document-of b) (not (docling-source-view? b)))
    (cond
      [(equal? (shown-with b on?) (shown-with b (> (layout-gutter l) 0))) (set-gutter! b (if on? (page-gutter b) 0))]
      [else
       (define edited? (not (eqv? (send b edit-version) (send b local-ref 'docling-render-version #f))))
       (docling-rerender! b)
       (when edited?
         (message "~a: ~a, so undo history was cleared."
                  (send b get-name)
                  (if on? "showing the structure brought back hidden text" "hiding page headers and picture text changed the page")))])
    (run-hook 'measure-changed b)
    (send b on-display-size)))

(define (page-gutter b)
  (define d (docling-document-of b))
  (gutter-for (filter values (for*/list ([p (in-range (add1 (send b last-paragraph)))] [i (in-value (paragraph-info b p))] #:when i)
                               (office-name (hd-kind i) (hd-label i) (hd-block i) d (paragraph-empty? b p))))))

;; The gutter set to `g`: the layout, the measure's lead, every paragraph's margins, every table's indent.
(define (set-gutter! b g)
  (define l (layout-of b))
  (send b local-set! 'docling-layout (struct-copy layout l [gutter g]))
  (send b local-set! 'measure-lead g)
  (with-write-access b
    (lambda ()
      (for ([p (in-range (add1 (send b last-paragraph)))])
        (set-paragraph-layout! b p g)
        (define h (paragraph-head b p))
        (define t (and h (send h next)))
        (when (and t (is-a? t table-snip%))
          (define i (send h get-info))
          (send t set-indent! (+ g (* list-indent (hd-depth i))))))))
  (run-hook 'document-restyled b 0 (send b last-position)))

;; ---- formatting (docs/DOCLING-MODE-DESIGN.md §3 rule 2) -------------------------------------------

;; The paragraphs the selection touches, with their runs as the page holds them and the part of
;; the selection that falls in each, as offsets in the paragraph's text: (list p runs a b).
(define (selection-parts b)
  (define s (send b get-start-position))
  (define e (send b get-end-position))
  (for*/list ([p (in-range (send b position-paragraph s) (add1 (send b position-paragraph e)))]
              [parts (in-value (paragraph-runs b p))]
              #:when parts)
    (define ps (+ 1 (send b paragraph-start-position p)))
    (define runs (for/list ([part (in-list parts)])
                   (struct-copy run (or (vector-ref part 0) empty-run)
                                [text (send b get-text (vector-ref part 1) (vector-ref part 2))])))
    (list p runs (max 0 (- s ps)) (max 0 (- e ps)))))

;; Makes paragraph `p` hold `new-runs`, whose texts joined by one space are the text it has: only the
;; snips change, one position at a time, each replaced by what stands there now, so no text
;; moves and the annotations on the paragraph keep their words (a join is a space that carries a
;; run). The head when the first run's look changed; a join where a run begins, ends or changed;
;; a space where two runs became one. Part of the caller's edit sequence.
(define (same-run-info? a b)
  (and a b (same-look? a b) (equal? (run-ref a) (run-ref b))))

(define (rebuild-paragraph! b p new-runs)
  (define ps (send b paragraph-start-position p))
  (define info (send (paragraph-head b p) get-info))
  (define had (for/hash ([part (in-list (cdr (paragraph-runs b p)))]) (values (sub1 (vector-ref part 1)) (vector-ref part 0))))
  (define wanted
    (let loop ([rs new-runs] [start (add1 ps)] [acc (hash)])
      (cond
        [(or (null? rs) (null? (cdr rs))) acc]
        [else (define join (+ start (string-length (run-text (car rs)))))
              (loop (cdr rs) (add1 join) (hash-set acc join (cadr rs)))])))
  (call-rendering
   (lambda ()
     (for ([pos (in-list (sort (remove-duplicates (append (hash-keys had) (hash-keys wanted))) >))])
       (define o (hash-ref had pos #f))
       (define n (hash-ref wanted pos #f))
       (cond
         [(and o n) (unless (same-run-info? o n) (swap! b pos (new docling-join% [run n])))]
         [n (swap! b pos (new docling-join% [run n]))]
         [else (swap! b pos " ")]))
     (unless (same-run-info? (hd-run0 info) (car new-runs))
       (swap! b ps (new docling-head% [info (struct-copy hd info [run0 (car new-runs)])]))))))

;; The one position at `pos` replaced by `what` (a snip or a string of one character).
(define (swap! b pos what)
  (send b delete pos (add1 pos))
  (send b insert what pos))

;; Runs `change` ((runs a b) -> runs) over the paragraphs the selection touches, as one undo step,
;; and restyles what changed. The selection stays where it was. Not a toggle's decision: see
;; `docling-format!`.
(define (change-selection! b change)
  (define parts (selection-parts b))
  (define s (send b get-start-position))
  (define e (send b get-end-position))
  (define edits
    (for*/list ([part (in-list parts)]
                [new (in-value (change (cadr part) (caddr part) (cadddr part)))]
                #:unless (equal? new (cadr part)))
      (cons (car part) new)))
  (unless (null? edits)
    (send b begin-edit-sequence)
    (for ([edit (in-list (reverse edits))]) (rebuild-paragraph! b (car edit) (cdr edit)))
    (send b end-edit-sequence)
    (send b set-position s e)
    (with-write-access b
      (lambda () (for ([edit (in-list edits)]) (restyle-paragraph! b (car edit) (send b default-style-name)))))))

;; Toggles `kind` (bold italic underline strike super sub) on the words the selection touches:
;; on unless every selected word has it already, across all the paragraphs touched.
(define (docling-format! b kind)
  (define selected
    (append* (for/list ([part (in-list (selection-parts b))]) (selected-runs (cadr part) (caddr part) (cadddr part)))))
  (define on? (not (and (pair? selected) (andmap (lambda (r) (run-flag? r kind)) selected))))
  (change-selection! b (lambda (runs a z) (format-runs runs a z (flag-setter kind) (lambda (sel) on?)))))

;; What asks for a link's address: given the address now on the selected words (or #f), the new
;; one, "" for none, or #f to leave things as they are. A parameter so tests answer it.
(define docling-link-prompt
  (make-parameter
   (lambda (current)
     (get-text-from-user "Insert Link" "Address:" #f (or current "")))))

(define (docling-set-link! b)
  (define selected
    (append* (for/list ([part (in-list (selection-parts b))]) (selected-runs (cadr part) (caddr part) (cadddr part)))))
  (when (pair? selected)
    (define answer ((docling-link-prompt) (run-link (car selected))))
    (when answer
      (define url (let ([u (string-trim answer)]) (and (not (string=? u "")) u)))
      (change-selection! b (lambda (runs a z) (set-link runs a z url))))))

;; The Language's `inline-format` (md-format.rkt's Bold, Italic, Strikethrough and Insert Link ask
;; for it): kind is the Markdown vocabulary's, 'strong 'emph 'strike or 'link.
(define (docling-inline-format b kind)
  (case kind
    [(strong) (docling-format! b 'bold)]
    [(emph) (docling-format! b 'italic)]
    [(strike) (docling-format! b 'strike)]
    [(link) (docling-set-link! b)]
    [else (void)]))

;; ---- structure (docs/DOCLING-MODE-DESIGN.md §3 rules 3, 4, 6; dl-structure) --------------------------
;;
;; Enter, Backspace at a paragraph's start, Paragraph Type, Move Up and Down and Move to Furniture
;; or Body each read the page as entries (docling/structure.rkt), change them with one of its pure
;; functions and write back what differs: the paragraphs from the first entry that changed to the
;; last, replaced in one edit sequence (so one ⌘Z undoes the command), their styles and margins
;; made again and the comments re-anchored. The caret is put back by the command.

(define (docling-editable? [b (current-buffer)])
  (and (docling-document-of b) (not (send b read-only-reason)) #t))

;; The head info of the paragraph the caret is in, when the selection is a caret, or #f.
(define (docling-caret-info [b (current-buffer)])
  (and (docling-document-of b) (layout-of b)
       (let ([s (send b get-start-position)])
         (paragraph-info b (send b position-paragraph s)))))

;; Whether the caret is a caret at the very start of a text paragraph's text (not the first one).
(define (docling-at-paragraph-start? [b (current-buffer)])
  (and (docling-editable? b)
       (= (send b get-start-position) (send b get-end-position))
       (let* ([s (send b get-start-position)] [p (send b position-paragraph s)] [i (paragraph-info b p)])
         (and i (eq? (hd-kind i) 'text) (> p 0) (= s (add1 (send b paragraph-start-position p)))))))

(define (insert-rendering! b at text snips)
  (let loop ([from 0] [snips snips])
    (cond
      [(null? snips) (send b insert (substring text from) (+ at from))]
      [else
       (define pos (car (car snips)))
       (define snip ((cdr (car snips))))
       (send b insert (substring text from pos) (+ at from))
       (send b insert snip (+ at pos))
       (loop (+ pos (send snip get-count)) (cdr snips))])))

;; The page made to hold `new` entries: only the paragraphs from the first entry that differs to the
;; last are replaced.
(define (replace-entries! b new)
  (define l (layout-of b))
  (define pairs (list->vector (page-entries b)))
  (define old (for/vector ([x (in-vector pairs)]) (cdr x)))
  (define newv (list->vector new))
  (define n (vector-length old))
  (define m (vector-length newv))
  (define k (let loop ([k 0]) (if (and (< k n) (< k m) (equal? (vector-ref old k) (vector-ref newv k))) (loop (add1 k)) k)))
  (define s (let loop ([t 0]) (if (and (< (+ k t) n) (< (+ k t) m)
                                       (equal? (vector-ref old (- n 1 t)) (vector-ref newv (- m 1 t))))
                                  (loop (add1 t))
                                  t)))
  ;; a caption drawn with its float is replaced with its whole group (docling/floats.rkt), on both sides
  (define d (docling-document-of b))
  (define-values (k* s*)
    (let widen ([k k] [s s])
      (define (spans es) (for/list ([g (in-list (float-groups es d))]) (cons (apply min g) (apply max g))))
      (define (cut kk ss len gs)
        (for/fold ([kk kk] [ss ss]) ([g (in-list gs)])
          (define lo (car g)) (define hi (cdr g))
          (values (if (and (< lo kk) (>= hi kk)) lo kk)
                  (if (and (<= lo (- len ss 1)) (> hi (- len ss 1)) (< (- len ss) len)) (- len hi 1) ss))))
      (define-values (k1 s1) (cut k s n (spans (vector->list old))))
      (define-values (k2 s2) (cut k1 s1 m (spans (vector->list newv))))
      (if (and (= k2 k) (= s2 s)) (values k s) (widen k2 s2))))
  (set! k k*) (set! s s*)
  ;; the replaced entries' paragraphs: contiguous, but in the page's order, not reading order
  (define replaced (for/list ([j (in-range k (- n s))]) (car (vector-ref pairs j))))
  (define (para-start-above p)
    (define above (and (> p 0) (paragraph-info b (sub1 p))))
    (send b paragraph-start-position (if (and above (eq? (hd-kind above) 'divider)) (sub1 p) p)))
  ;; nothing replaced: the new blocks go just above entry k, or above the whole of its float's group,
  ;; whose first paragraph on the page may be a caption drawn above it
  (define (first-para-of j)
    (define g (for/first ([g (in-list (float-groups (vector->list old) d))] #:when (memv j g)) g))
    (apply min (for/list ([x (in-list (or g (list j)))]) (car (vector-ref pairs x)))))
  (define start (cond [(pair? replaced) (para-start-above (apply min replaced))]
                      [(< k n) (para-start-above (first-para-of k))]
                      [else (send b last-position)]))
  ;; up to the next block's own paragraph: a page line before it belongs to it and is drawn again
  (define (next-block-start p)
    (let loop ([q p])
      (define i (and (<= q (send b last-paragraph)) (paragraph-info b q)))
      (cond [(not i) (send b last-position)]
            [(eq? (hd-kind i) 'divider) (loop (add1 q))]
            [else (send b paragraph-start-position q)])))
  (define end (cond [(pair? replaced) (next-block-start (add1 (apply max replaced)))]
                    [(< k n) (send b paragraph-start-position (first-para-of k))]
                    [else start]))
  (define last-page (for/or ([j (in-range (sub1 k) -1 -1)]) (block-page (entry-block (vector-ref newv j)))))
  (define-values (text snips)
    (render-entries (for/list ([j (in-range k (- m s))]) (vector-ref newv j))
                    #:labels? (> (layout-gutter l) 0) #:paged? (layout-paged? l) #:dir (layout-dir l)
                    #:doc (docling-document-of b) #:gutter (layout-gutter l)
                    #:last-page last-page
                    #:following (and (< (- m s) m) (vector-ref newv (- m s)))))
  (call-rendering
   (lambda ()
     (send b begin-edit-sequence)
     (when (> end start) (send b delete start end))
     (insert-rendering! b start text snips)
     (define p0 (send b position-paragraph start))
     (define lines (length (regexp-match* #rx"\n" text)))
     (for ([p (in-range p0 (min (+ p0 lines 1) (add1 (send b last-paragraph))))])
       (restyle-paragraph! b p (send b default-style-name))
       (set-paragraph-layout! b p (layout-gutter l)))
     ;; the paragraph after them has a new neighbour above: its space is worked out again
     (when (<= (+ p0 lines) (send b last-paragraph)) (set-paragraph-layout! b (+ p0 lines) (layout-gutter l)))
     (send b end-edit-sequence)))
  (set-annotations! b (page-annotations b))
  (send b local-set! 'docling-paragraphs (send b last-paragraph))
  (run-hook 'document-restyled b start (send b last-position)))

;; (values entries pairs j): the page's entries, as (cons paragraph entry), and the index of the one
;; the paragraph `p` is, or #f.
(define (entry-index-of pairs p) (for/first ([x (in-list pairs)] [j (in-naturals)] #:when (= (car x) p)) j))

;; Where in a paragraph's runs a position is: (cons run-index offset), at a join the run on the side
;; the position is on.
(define (run-location b p s)
  (for/or ([part (in-list (paragraph-runs b p))] [k (in-naturals)])
    (and (<= (vector-ref part 1) s (vector-ref part 2)) (cons k (- s (vector-ref part 1))))))

;; A line break inside the item's text (Shift-Enter; Enter in a code block): a break snip at the caret, a
;; selection replaced. One undo step.
(define (docling-insert-break! b)
  (when (docling-editable? b)
    (define s0 (send b get-start-position))
    (define e0 (send b get-end-position))
    (define p (send b position-paragraph s0))
    (when (and (paragraph-runs b p) (= p (send b position-paragraph e0)))
      (send b begin-edit-sequence)
      (when (< s0 e0) (send b delete s0 e0))
      (define s (send b get-start-position))
      (call-rendering (lambda () (send b insert (new docling-break% [ch #\newline]) s)))
      (with-write-access b (lambda () (restyle-paragraph! b p (send b default-style-name))))
      (send b end-edit-sequence)
      (send b set-position (add1 s)))))

;; Enter: the paragraph is split at the caret (a selection is deleted first, inside one paragraph); in a code
;; block it is a line break in the same item.
(define (docling-split! b)
  (define code? (let ([i (paragraph-info b (send b position-paragraph (send b get-start-position)))])
                  (and i (equal? (hd-label i) "code"))))
  (when (and code? (docling-editable? b)) (docling-insert-break! b))
  (when (and (not code?) (docling-editable? b))
    (define s0 (send b get-start-position))
    (define e0 (send b get-end-position))
    (define p (send b position-paragraph s0))
    (when (and (paragraph-runs b p) (= p (send b position-paragraph e0)))
      (send b begin-edit-sequence)
      (when (< s0 e0) (send b delete s0 e0))
      (define s (send b get-start-position))
      (define loc (run-location b p s))
      (define pairs (page-entries b))
      (define j (entry-index-of pairs p))
      (when (and loc j (= (send b position-paragraph s) p))
        (replace-entries! b (split-entry (docling-document-of b) (map cdr pairs) j (car loc) (cdr loc)))
        (define q (car (list-ref (page-entries b) (add1 j))))
        (send b set-position (add1 (send b paragraph-start-position q))))
      (send b end-edit-sequence))))

;; Backspace at the start of a paragraph: it joins the one before when their labels allow it;
;; otherwise the caret goes to the end of the paragraph before. #t when it did something.
(define (docling-merge-back! b)
  (cond
    [(docling-at-paragraph-start? b)
     (define p (send b position-paragraph (send b get-start-position)))
     (define pairs (page-entries b))
     (define j (entry-index-of pairs p))
     (define es (map cdr pairs))
     (cond
       [(and j (mergeable? es j))
        (define-values (merged before) (merge-entry es j))
        (replace-entries! b merged)
        (define pp (car (list-ref (page-entries b) (sub1 j))))
        (send b set-position (+ (send b paragraph-start-position pp) 1 before))
        #t]
       [else
        (send b set-position (send b paragraph-end-position (sub1 p)))
        #t])]
    [else #f]))

;; Paragraph Type: the paragraph the caret is in gets `label` (and heading `level`).
(define (docling-set-type! b label level)
  (define s (send b get-start-position))
  (define e (send b get-end-position))
  (define pairs (page-entries b))
  (define j (entry-index-of pairs (send b position-paragraph s)))
  (when (and j (docling-editable? b) (eq? (block-kind (entry-block (cdr (list-ref pairs j)))) 'text))
    (replace-entries! b (relabel-entry (map cdr pairs) j label level))
    (send b set-position s e)))

;; Move Up (dir -1) and Move Down (+1): the paragraph with what is under it swaps with its sibling.
(define (docling-move! b dir)
  (define s (send b get-start-position))
  (define p (send b position-paragraph s))
  (define pairs (page-entries b))
  (define j (entry-index-of pairs p))
  (when (and j (docling-editable? b))
    (define es (map cdr pairs))
    (define-values (moved j2) (move-with-captions (docling-document-of b) es j dir))
    (unless (equal? moved es)
      (define off (- s (send b paragraph-start-position p)))
      (replace-entries! b moved)
      (define q (car (list-ref (page-entries b) j2)))
      (send b set-position (+ (send b paragraph-start-position q) off)))))

;; A table or picture and its captions move together (docling/floats.rkt): the page draws them as one, so
;; moving the float past its own caption would change nothing a person can see. Each part of the group
;; that is not inside the float (a caption the HTML reader put just before its picture, the float with
;; its children) is moved in turn with `move-entry`, so the tree rules stay the structure module's.
(define (move-with-captions base es j dir)
  (define g (for/first ([g (in-list (float-groups es base))] #:when (memv j g)) g))
  (cond
    [(not g) (move-entry base es j dir)]
    [else
     (define float-e (for/first ([k (in-list g)] #:when (memq (block-kind (entry-block (list-ref es k))) '(table picture))) (list-ref es k)))
     (define (inside? k) (and (not (eq? (list-ref es k) float-e)) (descendant-of? base (block-ref (entry-block (list-ref es k))) (block-ref (entry-block float-e)))))
     (define units (for/list ([k (in-list g)] #:unless (inside? k)) (list-ref es k)))
     (define me (list-ref es j))
     (define (index-of es e) (for/first ([x (in-list es)] [k (in-naturals)] #:when (eq? x e)) k))
     (define moved
       (let loop ([es es] [us (if (< dir 0) units (reverse units))])
         (cond
           [(null? us) es]
           [else
            (define k (index-of es (car us)))
            (define-values (es2 _) (move-entry base es k dir))
            (if (eq? es2 es) (if (eq? (car us) (car (if (< dir 0) units (reverse units)))) es (loop es (cdr us))) (loop es2 (cdr us)))])))
     (values moved (index-of moved me))]))

(define (descendant-of? d ref anc)
  (let loop ([ref ref] [n 0])
    (define it (and (string? ref) (docling-item d ref)))
    (define parent (and it (jref (jref it "parent" #f) "$ref" #f)))
    (cond [(or (not parent) (> n 64)) #f] [(equal? parent anc) #t] [else (loop parent (add1 n))])))

;; Move to Furniture / Move to Body: the paragraph's content layer.
(define (docling-set-layer! b layer)
  (define s (send b get-start-position))
  (define e (send b get-end-position))
  (define pairs (page-entries b))
  (define j (entry-index-of pairs (send b position-paragraph s)))
  (when (and j (docling-editable? b) (eq? (block-kind (entry-block (cdr (list-ref pairs j)))) 'text))
    (replace-entries! b (set-layer-entry (map cdr pairs) j layer))
    (send b set-position s e)))

;; A command that is a function of the entries: `(f base entries j)` -> entries, where j is the entry the
;; caret is in. The selection stays where it was. (Renumber List and the list item styles.)
(define (docling-apply! b f)
  (define s (send b get-start-position))
  (define e (send b get-end-position))
  (define pairs (page-entries b))
  (define j (entry-index-of pairs (send b position-paragraph s)))
  (when (and j (docling-editable? b))
    (define es (map cdr pairs))
    (define es2 (f (docling-document-of b) es j))
    (unless (equal? es es2)
      (replace-entries! b es2)
      (send b set-position s e))))

;; ---- the codec (Shared foundations item 2) --------------------------------------------------

;; Load half: the file's bytes, into a document already set to this Language. A file that
;; sniffed as Docling but does not parse is shown as its text, and saved as UTF-8 text.
(define (docling-load! b bs)
  (define text (bytes->string/utf-8 bs #\?))
  (cond
    [(show-json! b text) (docling-highlight! b)]
    [else
     (send b set-read-only! #f)
     (send b set-max-undo-history 0)
     (send b erase)
     (send b insert text)
     (send b set-max-undo-history 'forever)
     (send b set-position 0)
     (message "~a could not be read as a Docling document, so it is shown as text." (send b get-name))]))

;; Save half: the document's JSON with the edits written in (docling/sync.rkt), losslessly
;; (docling/json.rkt); never the rendering. Kept until the next edit, since backups ask often.
(define (docling-save b)
  (define d (docling-document-of b))
  (cond
    [(not d) (string->bytes/utf-8 (send b document-text))]
    [else
     (define v (send b edit-version))
     (define cached (send b local-ref 'docling-saved #f))
     (cond
       [(and cached (eqv? (car cached) v)) (cdr cached)]
       [else
        (define bs (string->bytes/utf-8 (jdoc->string (docling-edited-document b))))
        (send b local-set! 'docling-saved (cons v bs))
        bs])]))

;; ---- painting: the label gutter; struck runs go to the shared painter -----------------------

(define (docling-paragraph-label b p)
  (define i (and (layout-of b) (<= p (send b last-paragraph)) (paragraph-info b p)))
  (and i (hd-label i)))

;; The name Structure shows for paragraph `p` (Title, Heading 2, List Item, ...), or #f.
(define (docling-paragraph-name b p)
  (define i (and (layout-of b) (<= p (send b last-paragraph)) (paragraph-info b p)))
  (and i (office-name (hd-kind i) (hd-label i) (hd-block i) (docling-document-of b) (paragraph-empty? b p))))

;; Whether paragraph `p` has no text after its head.
(define (paragraph-empty? b p) (<= (- (send b paragraph-end-position p) (send b paragraph-start-position p)) 1))

;; (start . end) of every struck run between positions `from` and `to`.
(define (docling-strike-ranges b [from 0] [to (send b last-position)])
  (for*/list ([p (in-range (send b position-paragraph from) (add1 (send b position-paragraph to)))]
              [parts (in-value (paragraph-runs b p))]
              #:when parts
              [part (in-list parts)]
              #:when (and (vector-ref part 0) (run-strike (vector-ref part 0))
                          (< (vector-ref part 1) (vector-ref part 2))))
    (cons (vector-ref part 1) (vector-ref part 2))))

(add-strike-source! (lambda (b from to) (if (docling-document-of b) (docling-strike-ranges b from to) '())))

;; Where paragraph `p`'s name is drawn, in editor coordinates: the top of its first line's text.
(define (docling-label-y b p)
  (+ (send b line-location (send b position-line (send b paragraph-start-position p)) #t)
     (paragraph-space-above b p)))

(define (paint-labels! b dc left top right bottom dx dy)
  (define l (and (send b local-ref 'docling-doc #f) (layout-of b)))
  (when l (paint-page-rules! b l dc top bottom dx dy))
  (when (and l (> (layout-gutter l) 0))
    (define from (send b line-start-position (send b find-line top)))
    (define to (send b line-end-position (send b find-line bottom)))
    (define old-font (send dc get-font))
    (define old-color (send dc get-text-foreground))
    ;; at the top of each paragraph's first line (a table's or picture's top), right-aligned in the gutter
    (send dc set-font label-font)
    (send dc set-text-foreground (color-token 'text-disabled))
    (for ([p (in-range (send b position-paragraph from) (add1 (send b position-paragraph to)))])
      (define name (docling-paragraph-name b p))
      (when name
        (define y (docling-label-y b p))
        (define marked? (docling-paragraph-mark b p))
        (define shown (if marked? (string-append "● " name) name))
        (define-values (w h d a) (send dc get-text-extent shown))
        (send dc set-text-foreground (color-token (if marked? 'warning 'text-disabled)))
        (send dc draw-text shown (+ dx (- (layout-gutter l) gutter-pad w)) (+ dy y 2))))
    (send dc set-font old-font)
    (send dc set-text-foreground old-color)))

;; A page break (§11.3): a thin rule from the text's left edge to just before the page number, which
;; stands at the right in text-2.
(define (paint-page-rules! b l dc top bottom dx dy)
  (define from (send b position-paragraph (send b line-start-position (send b find-line top))))
  (define to (send b position-paragraph (send b line-end-position (send b find-line bottom))))
  (define old-pen (send dc get-pen))
  (send dc set-pen (color-token 'stroke) 1 'solid)
  (for ([p (in-range from (add1 to))])
    (define i (paragraph-info b p))
    (when (and i (eq? (hd-kind i) 'divider))
      (define x (box 0.0)) (define y-top (box 0.0)) (define y-bot (box 0.0))
      (send b position-location (add1 (send b paragraph-start-position p)) x y-top #t)
      (send b position-location (add1 (send b paragraph-start-position p)) #f y-bot #f)
      (define y (/ (+ (unbox y-top) (unbox y-bot)) 2))
      (define x0 (+ (layout-gutter l) 0.0))
      (when (> (- (unbox x) 8) x0)
        (send dc draw-line (+ dx x0) (+ dy y) (+ dx (unbox x) -8) (+ dy y)))))
  (send dc set-pen old-pen))

(add-hook! 'paint-document paint-labels!)
