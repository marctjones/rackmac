#lang racket/base
;; The Docling Language's view (docs/DOCLING-MODE-DESIGN.md): a Docling document, a JSON file,
;; shown as the page it describes, and nothing more than it says. Each block of the reading
;; order (docling/model.rkt) is one paragraph: titles and section headers in the note heading
;; styles (a title as Docling's own Markdown writes "#", a level-1 section header as "##"),
;; list items indented with their stored marker, the runs of a paragraph with Docling's five
;; formatting flags and links, joined by a space as Docling's serializers join them; tables as
;; an aligned grid, pictures from their embedded image, page headers and footers dimmed,
;; comments in the shared Comments panel (annotations.rkt), and a thin "Page n" line where provenance
;; moves to another page. Structure names each block's label in the margin, so what a reader sees
;; and what an AI reading the file gets are visibly the same thing.
;;
;; In the text engine (F5+F5b, PLAN-2026-12-13 "Finishing the engine"): the page is an engine document
;; (text-engine/docling-document.rkt) whose state holds the rendering and its units (docling-edit.rkt,
;; text-engine/docling-page.rkt), drawn by the engine's view: styles as marks, the space above each
;; paragraph and Structure's names as line decorations, tables, pictures and key-value regions as
;; replace kinds (text-engine/docling-kinds.rkt). The tab's text% stays empty and locked.
;;
;; The file is the JSON, kept losslessly (docling/json.rkt); the page holds a rendering of it.
;; So the Language has a codec (DESIGN.md §1, Shared foundations item 2): its load half renders
;; the file's bytes, its save half writes the JSON, and Save and recovery go through it, never
;; through the rendering. The page is edited in place; only a schema newer than the mode reads is
;; read-only, with a reason (buffer% `set-read-only!`).
;; Switching to another Language puts the JSON back in the tab. Positions here are offsets in
;; the rendering, not in the file (docs/DOCLING-MODE-DESIGN.md §2).
(require racket/class racket/gui/base racket/list racket/string racket/path racket/date
         "docling/json.rkt" "docling/model.rkt" "docling/sync.rkt" "docling/structure.rkt" "docling/floats.rkt" "docling/check.rkt" "docling/format.rkt"
         "docling-edit.rkt" "docling-table.rkt" "docling-picture.rkt" "docling-kv.rkt"
         "hook.rkt" "settings.rkt" "editor.rkt" "annotations.rkt" "document.rkt" "headings.rkt" "document-view.rkt"
         "text-lib.rkt"
         "text-engine/docling-page.rkt" "text-engine/docling-kinds.rkt" "text-engine/docling-document.rkt"
         (only-in "text-engine/document.rkt" make-engine-state engine-document-of engine-document%))
(provide docling-sniff-rx docling-view-enable! docling-view-disable!
         docling-load! docling-save docling-rerender! docling-document-of
         docling-paragraph-label docling-paragraph-name docling-set-structure! docling-go-to-page! docling-paged? docling-compute-marks! docling-marks docling-paragraph-mark docling-goto-mark! docling-fix-mark! docling-map-paragraph! docling-use-original-text! docling-delete-picture-text! docling-strike-ranges
         docling-edited-document docling-annotation-provider docling-headings docling-source-view?
         docling-show-source! docling-show-page! docling-format! docling-inline-format docling-link-prompt
         docling-split! docling-insert-break! docling-merge-back! docling-set-type! docling-move! docling-set-layer! docling-apply!
         docling-editable? docling-caret-info docling-at-paragraph-start?
         (struct-out layout))

;; A Docling file says what it is in its first key (docling-core writes `schema_name` first),
;; matched on the file's first bytes (`#:sniff`).
(define docling-sniff-rx #px#"^\\s*\\{\\s*\"schema_name\"\\s*:\\s*\"DoclingDocument\"")

;; Reading (the default) or Structure (docs/DOCLING-MODE-DESIGN.md §11.4, decisions R1 to R3): Structure
;; names each block in the margin left of the text and shows what Reading tucks away (page headers and
;; footers, text found inside pictures). The setting keeps its old name.
(define-setting docling-show-labels
  #:contract boolean? #:default #f #:category "Docling"
  #:doc "Show Structure: name each block (Title, Heading 2, List Item, Caption, ...) in a margin left of the text, and show page headers, footers and text found inside pictures.")
(define-setting docling-show-furniture
  #:contract boolean? #:default #f #:category "Docling"
  #:doc "Show page headers and footers (Docling's furniture layer), dimmed, in the Reading view too. Structure always shows them.")

;; ---- the rendering ------------------------------------------------------------------------

;; text: the rendering (docling-edit.rkt). units: (list from to unit), in order. labels?: Structure's
;; names are shown. shown: the references of the blocks the page was rendered with (so the save half can
;; tell a block that is hidden from one that was merged away). paged?: whether the document has pages,
;; so a "Page n" line stands where they change. dir: the document's folder, for pictures.
(struct layout (text units labels? shown paged? dir) #:transparent)

(define (docling-document-of b) (send b local-ref 'docling-doc #f))
(define (layout-of b) (send b local-ref 'docling-layout #f))

(define (one-line s) (regexp-replace* #rx"\n" s (string row-char)))

;; The rendering of `es` (entries, docling/structure.rkt) as text and units: every paragraph starts with
;; a head, and a join stands between the runs of a paragraph. `last-page`: the page the entry before them
;; was on; `following`: the entry after them, which a page line is drawn before when it is on another
;; page (the line belongs to it, not to them). Returns (values text units), units at positions relative
;; to the text.
(define (render-entries es #:paged? paged? #:dir dir #:last-page [last-page #f] #:following [following #f] #:doc [d #f])
  (define out (open-output-string))
  (define pos 0)
  (define units '())
  (define (emit! s) (write-string s out) (set! pos (+ pos (string-length s))))
  (define (unit! u text) (set! units (cons (list pos (+ pos (string-length text)) u) units)) (emit! text))
  (define (head! info pic-text?) (unit! (dl-head info pic-text?) (string head-char)))
  (define (end-para!) (emit! "\n"))
  ;; an item's text: a line break inside it is a break of one position, not a paragraph's end
  (define (emit-text! text)
    (let loop ([from 0])
      (define m (regexp-match-positions #rx"[\r\n]" text from))
      (cond
        [(not m) (emit! (substring text from))]
        [else
         (emit! (substring text from (caar m)))
         (unit! (dl-break (string-ref text (caar m))) (string break-char))
         (loop (cdar m))])))
  (define (divider! page)
    (head! (hd 'divider #f #f 0 #f #f) #f)
    (emit! (format "Page ~a" page))
    (end-para!))
  ;; captions with their table (above) or picture (below): the page's order, not the file's
  (for ([en (in-list (if d (float-display es d) es))])
    (define b (entry-block en))
    (define page (block-page b))
    (when (and paged? page last-page (not (= page last-page))) (divider! page))
    (when page (set! last-page page))
    (define label (block-label b))
    (define pic-text? (and d (block-ref b) (picture-text? d (block-ref b)) #t))
    ;; text inside a picture (shown in Structure only) sits one step in from its picture
    (define depth (+ (block-depth b) (if pic-text? 1 0)))
    (define place (entry-place en))
    (case (block-kind b)
      [(text)
       (head! (hd 'text (struct-copy block b [runs '()]) label depth
                  (and (pair? (block-runs b)) (car (block-runs b))) place)
              pic-text?)
       (for ([r (in-list (block-runs b))] [k (in-naturals)])
         (when (> k 0) (unit! (dl-join r) " "))
         (emit-text! (run-text r)))
       (end-para!)]
      [(table)
       (head! (hd 'table b label depth #f place) #f)
       (cond
         [(or (zero? (block-rows b)) (zero? (block-cols b))) (emit! "[empty table]")]
         [else
          ;; the grid stands for its cells' text (docling-table.rkt), so Find and Copy see it
          (unit! (dl-float (vector 'dl-table (block-rows b) (block-cols b) (block-cells b)))
                 (one-line (table-plain-text (block-rows b) (block-cols b) (block-cells b))))])
       (end-para!)]
      [(picture)
       (head! (hd 'picture b label depth #f place) #f)
       (define uri (block-image b))
       (define has-source? (and (picture-source uri dir) #t))
       (define size (block-image-size b))
       (define box (and paged? d (not has-source?) (prov-size d (block-ref b))))
       (cond
         [has-source? (unit! (dl-float (vector 'dl-picture uri dir (and size (car size)) (and size (cdr size)) "picture" #f))
                             (string head-char))]
         ;; a PDF's picture with no image (§11.3): its box's proportions, and a way to its source page
         [box (unit! (dl-float (vector 'dl-picture #f #f (car box) (cdr box)
                                       (format "Picture on page ~a — Show Source Page" (or (block-page b) "?")) #t))
                     (string head-char))]
         [else (emit! "[picture]")])
       (end-para!)]
      [else
       (head! (hd 'other b label depth #f place) #f)
       ;; a key-value region or form: its graph as a key/value list (§11.6), read-only
       (define-values (kvs loose) (if (and d (block-ref b)) (graph-entries (docling-item d (block-ref b))) (values #f '())))
       (cond
         [kvs (unit! (dl-float (vector 'dl-kv kvs loose (if (member label '("form" "form_area")) "Form" "Key-Value Region")
                                       (<= (length kvs) collapse-above)))
                     (one-line (kv-plain-text kvs loose)))]
         [else (emit! (format "[~a]" label))])
       (end-para!)]))
  (let ([page (and following (block-page (entry-block following)))])
    (when (and paged? page last-page (not (= page last-page))) (divider! page)))
  (values (get-output-string out) (reverse units)))

(define (shift-units us by) (for/list ([u (in-list us)]) (list (+ by (car u)) (+ by (cadr u)) (caddr u))))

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
  (page-set-opts! b (struct-copy dlopts (page-opts b) [marks (for/hash ([x (in-list keyed)]) (values (car x) #t))]))
  keyed)

(define (docling-marks b) (send b local-ref 'docling-marks '()))

;; The mark on paragraph `p`, or #f.
(define (docling-paragraph-mark b p)
  (define i (paragraph-info b p))
  (and i (hd-block i) (let ([x (assoc (block-ref (hd-block i)) (docling-marks b))]) (and x (cdr x)))))

;; The paragraphs that have marks, in page order.
(define (marked-paragraphs b)
  (define refs (for/hash ([x (in-list (docling-marks b))]) (values (car x) #t)))
  (for*/list ([p (in-range (add1 (last-paragraph b)))]
              [i (in-value (paragraph-info b p))]
              #:when (and i (hd-block i) (hash-ref refs (block-ref (hd-block i)) #f)))
    p))

(define (caret-paragraph b) (let-values ([(s e) (page-selection b)]) (position-paragraph b s)))
(define (go-to-paragraph! b p) (page-set-selection! b (add1 (paragraph-start b p))))

;; Next Mark (dir 1) or Previous Mark (-1) from the caret (#:first? the first mark), after checking
;; again; the paragraph or #f.
(define (docling-goto-mark! b dir #:first? [first? #f])
  (docling-compute-marks! b)
  (define here (if first? -1 (caret-paragraph b)))
  (define ps (marked-paragraphs b))
  (define p (if (> dir 0)
                (or (for/first ([p (in-list ps)] #:when (> p here)) p) (and (pair? ps) (car ps)))
                (or (for/last ([p (in-list ps)] #:when (< p here)) p) (and (pair? ps) (last ps)))))
  (when p (go-to-paragraph! b p))
  p)

;; Applies the fix of the mark on the caret's paragraph; #t when there was one.
(define (docling-fix-mark! b)
  (define p (caret-paragraph b))
  (define m (docling-paragraph-mark b p))
  (when m
    (define fix (mark-fix m))
    (case (car fix)
      [(type) (docling-set-type! b (cadr fix) (caddr fix))]
      [(join)
       ;; a sentence split at a break: joined with the space the break took (Backspace joins without one)
       (page-set-selection! b (add1 (paragraph-start b p)))
       (docling-merge-back! b #:space? #t)]
      [(accents) (docling-map-paragraph! b p fix-accents)]
      [(letter-spacing) (docling-map-paragraph! b p remove-letter-spacing)]
      [(use-orig) (docling-use-original-text! b p)]
      [(delete-picture-text) (docling-delete-picture-text! b (cadr fix))])
    (docling-compute-marks! b))
  (and m #t))

;; Each run of paragraph `p` given the text `f` makes of it, as one undo step; joins, runs and line
;; breaks stay: `f` sees each span between breaks on its own, so a break's position (and its unit) is
;; never written over with the "\n" it reads as.
(define (docling-map-paragraph! b p f)
  (define parts (or (paragraph-runs b p) '()))
  (define breaks (for/list ([d (in-list (page-units-on b p))] #:when (dl-break? (decoration-spec d))) (decoration-from d)))
  (define (spans s e)                       ; [s, e) less its breaks
    (let loop ([from s] [bs (sort (filter (lambda (x) (and (<= s x) (< x e))) breaks) <)] [acc '()])
      (cond
        [(null? bs) (reverse (if (< from e) (cons (cons from e) acc) acc))]
        [else (loop (add1 (car bs)) (cdr bs) (if (< from (car bs)) (cons (cons from (car bs)) acc) acc))])))
  (define edits
    (for*/list ([part (in-list parts)]
                [sp (in-list (spans (vector-ref part 1) (vector-ref part 2)))]
                [old (in-value (page-text b (car sp) (cdr sp)))]
                [new (in-value (f old))]
                #:unless (string=? old new))
      (list (car sp) (cdr sp) new)))
  (unless (null? edits) (page-edit! b edits)))

;; A formula the converter could not read: its `text` becomes its `orig`, which the reader then corrects.
(define (docling-use-original-text! b p)
  (define i (paragraph-info b p))
  (define it (and i (hd-block i) (docling-item (docling-document-of b) (block-ref (hd-block i)))))
  (define orig (and it (jref it "orig" #f)))
  (when (and (string? orig) (paragraph-runs b p))
    (define ps (paragraph-start b p))
    (define pe (paragraph-end b p))
    ;; the runs' joins go with the text: the paragraph is one run, as the text% view made it
    (define pairs (page-entries b))
    (define j (entry-index-of pairs p))
    (define es (map cdr pairs))
    (define e (list-ref es j))
    (define blk (entry-block e))
    (define r0 (or (hd-run0 i) empty-run))
    (replace-entries! b (list-set es j (struct-copy entry e [block (struct-copy block blk [runs (list (struct-copy run r0 [text (single-paragraph-text orig)]))])])))))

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

;; Go to Page: the caret to the first paragraph that came from page `n`; #f when no paragraph did.
(define (docling-go-to-page! b n)
  (for/first ([p (in-range (add1 (last-paragraph b)))]
              #:when (let ([i (paragraph-info b p)]) (and i (hd-block i) (eqv? (block-page (hd-block i)) n))))
    (go-to-paragraph! b p)
    p))

(define (docling-paged? b) (let ([l (layout-of b)]) (and l (layout-paged? l))))

(define (build-layout d #:labels? labels? #:furniture? furniture? #:dir [dir #f])
  ;; text a converter found inside pictures (a chart's labels) is shown with the labels only: docling-core
  ;; leaves it out too (`traverse_pictures` is false by default); hidden is not gone (`shown`)
  (define blocks (docling-blocks d #:furniture? furniture? #:picture-text? labels?))
  (define paged? (and (paged-origin? d) (for/or ([b (in-list blocks)]) (and (block-page b) #t))))
  (define-values (text units)
    (render-entries (map (lambda (b) (entry b #f)) blocks) #:paged? paged? #:dir dir #:doc d))
  (layout text units labels? (map block-ref blocks) paged? dir))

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
  (for*/list ([p (in-range (add1 (last-paragraph b)))]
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
                     #:anchor (make-anchor b (cons (add1 (paragraph-start b p)) (paragraph-end b p)))
                     #:author (or (comment-author c) "")
                     #:time (iso->seconds (comment-time c))
                     #:text (comment-text c))))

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
  (define-values (s e*) (page-selection b))
  (replace-entries! b (list-set es j (struct-copy entry e [block (struct-copy block blk [comments (f (block-comments blk))])])))
  (page-set-selection! b (min s (page-length b)) (min e* (page-length b))))

(define next-comment 0)

;; The annotation as the panel makes it (its author, its time, its text and where it anchors): a comment
;; on the paragraph that holds the start of the range, as a reference of its own until it is saved.
(define (add-comment! b a)
  (define loc (anchor-locator (annotation-anchor a)))
  (define p (position-paragraph b (if (offset-range? loc) (car loc) 0)))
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

;; Undoing or redoing a structure command or a comment's change brings paragraphs, their heads and
;; their comments back: the comments are made again when the paragraphs are not the number they were or
;; the heads hold other comments (compared by identity: typing keeps every head's comments).
(define (page-comment-key b)
  (cons (last-paragraph b)
        (for*/list ([u (in-list (state-units-list (page-state b)))]
                    #:when (dl-head? (caddr u))
                    [blk (in-value (hd-block (dl-head-info (caddr u))))]
                    #:when (and blk (pair? (block-comments blk))))
          (block-comments blk))))
(define (note-comments! b)
  (send b local-set! 'docling-comment-gen (state-units-gen (page-state b)))
  (send b local-set! 'docling-comment-key (page-comment-key b)))
;; Typing moves the units with the text and changes no head (the guard refuses what would): the units'
;; generation stays, and the scan is skipped (a 10-Q has thousands of units).
(add-hook! 'text-changed
           (lambda (b)
             (when (and (docling-document-of b) (page-document b)
                        (not (eqv? (state-units-gen (page-state b)) (send b local-ref 'docling-comment-gen #f))))
               (send b local-set! 'docling-comment-gen (state-units-gen (page-state b)))
               (define k (page-comment-key b))
               (define old (send b local-ref 'docling-comment-key #f))
               (unless (and old (= (car old) (car k)) (= (length (cdr old)) (length (cdr k)))
                            (andmap eq? (cdr old) (cdr k)))
                 (send b local-set! 'docling-comment-key k)
                 (set-annotations! b (page-annotations b))))))

;; ---- the page in the tab ----------------------------------------------------------------------

;; The tab's engine document: a new one, of kind 'docling, attached in the text%'s place, or the one it
;; has. The text% stays empty and locked.
(define (ensure-page-document! b)
  (or (let ([d (engine-document-of b)]) (and (is-a? d docling-document%) d))
      (let ()
        (detach-document! b)
        (send b call-with-write-access (lambda () (send b erase)))
        (send b lock #t)
        (define d (new docling-document% [tab b] [state (make-engine-state "" #:kind 'docling)] [wrap? #t]))
        (attach-document! b d)
        (run-hook 'buffers-changed)
        d)))

;; The tab given back to its text%, holding `text` (the JSON, or a file that did not parse).
(define (give-back-text! b text)
  (when (engine-document-of b) (detach-document! b))
  (send b call-with-write-access
        (lambda ()
          (send b begin-edit-sequence #f)
          (send b erase)
          (send b insert text 0)
          (send b end-edit-sequence)))
  (unless (send b read-only-reason) (send b lock #f))
  (send b clear-undos)
  (send b set-position 0)
  (run-hook 'buffers-changed))

;; The page's edit version (the engine document's: the tab's text% is never edited).
(define (page-version b) (let ([d (page-document b)]) (if d (send d edit-version) (send b edit-version))))

;; The page rendered from the document now: not an edit (the history starts again, unmodified).
(define (render! b)
  (define d (docling-document-of b))
  (define p (send b get-path))
  (define structure? (setting-ref 'docling-show-labels))
  (define l (build-layout d #:labels? structure?
                          #:furniture? (or structure? (setting-ref 'docling-show-furniture))
                          #:dir (and p (path-only p))))
  (define was-modified? (send b is-modified?))
  (define why (send b read-only-reason))
  (ensure-page-document! b)
  (send b local-set! 'docling-layout l)
  (send b local-remove! 'docling-saved)
  (when why (send b set-read-only! #f))
  (page-reset! b (layout-text l) (layout-units l) (dlopts structure? (hash)))
  (when why (send b set-read-only! why))
  (send b local-set! 'docling-render-version (page-version b))
  (when was-modified? (send b set-modified #t))
  (note-comments! b)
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

;; on-enable, when the tab holds the JSON in its text% (the Language was switched from another).
;; Opening a file or restoring a backup sets the Language on an empty tab and hands the file's bytes to
;; the codec's load half (`docling-load!`), so the tab never holds megabytes of JSON.
(define (docling-view-enable! b)
  (unless (page-document b)
    (define e (engine-document-of b))            ; a .json open as plain text in the engine
    (define text (if e (send e document-text) (send b document-text)))
    (unless (or (string=? text "") (show-json! b text))
      (message "~a is not a Docling document, so it is shown as text." (send b get-name)))))

;; The document as the page holds it now: the loaded document with the edits written in.
(define (docling-edited-document b)
  (define es (editor-entries b))
  (define l (layout-of b))
  (blocks->jdoc (docling-document-of b) (entries-blocks es)
                #:shown (and l (layout-shown l)) #:places (entries-places es)))

;; on-disable: the JSON, with the edits, goes back in the tab's text%.
(define (docling-view-disable! b)
  (define d (docling-document-of b))
  (define was-modified? (send b is-modified?))
  (define json (and d (page-document b) (jdoc->string (docling-edited-document b))))
  (send b set-read-only! #f)
  (set-annotations! b '())
  (for ([k (in-list '(docling-doc docling-layout docling-saved file-note docling-source document-style))])
    (send b local-remove! k))
  (when (engine-document-of b) (give-back-text! b (or json (send (engine-document-of b) document-text))))
  (send b set-modified was-modified?))

;; ---- the JSON view (⌥⌘U) ---------------------------------------------------------------------

;; Show JSON: the tab holds the document's JSON, as the page would save it, read-only (a hand-edited
;; reference can break the tree, and the mode has no validator: decision 5), on an engine page of its
;; own (plain text). Show Page reads it again. Undo history does not cross the switch.
(define (docling-source-view? [b (current-buffer)]) (send b local-ref 'docling-source #f))

(define source-reason "This is the document's JSON, read-only. Show Page returns to the page.")

(define (docling-show-source! b)
  (when (docling-document-of b)
    (define json (jdoc->string (docling-edited-document b)))
    (define was-modified? (send b is-modified?))
    (set-annotations! b '())
    (for ([k (in-list '(docling-doc docling-layout docling-saved file-note))]) (send b local-remove! k))
    (send b local-set! 'docling-source #t)
    (send b local-set! 'document-style "Standard")
    (send b set-read-only! #f)
    (detach-document! b)
    (attach-document! b (new engine-document% [tab b] [state (make-engine-state json)] [wrap? #t]))
    (run-hook 'buffers-changed)
    (send b set-read-only! source-reason)
    (send b set-modified was-modified?)))

(define (docling-show-page! b)
  (when (docling-source-view? b)
    (define d (engine-document-of b))
    (define text (if d (send d document-text) (send b document-text)))
    (define was-modified? (send b is-modified?))
    (send b set-read-only! #f)
    (when d (detach-document! b))
    (cond [(show-json! b text) (send b set-modified was-modified?)]
          [else (send b local-remove! 'docling-source) (give-back-text! b text)])))

;; ---- headings: the Outline (Track 3's capability, headings.rkt) -----------------------------------

;; The title and section headers of the page, as the Outline lists them: a title is level 1 and a
;; section header of level n is n + 1 (as the page draws them), the text is the paragraph's.
(define (docling-headings b)
  (if (not (and (docling-document-of b) (page-document b)))
      '()
      (for*/list ([p (in-range (add1 (last-paragraph b)))]
                  [i (in-value (paragraph-info b p))]
                  #:when (and i (eq? (hd-kind i) 'text) (member (hd-label i) '("title" "section_header")))
                  [ps (in-value (paragraph-start b p))]
                  [pe (in-value (paragraph-end b p))])
        (doc-heading (if (equal? (hd-label i) "title") 1 (min 6 (add1 (or (block-level (hd-block i)) 1))))
                     (add1 ps) pe
                     (string-trim (page-text b (add1 ps) pe))))))

;; When the Outline is made again: the units changed (a command, undo, a rerender: their generation
;; moved), or an edit at the caret is in a title or heading (typing changes only the caret's paragraph).
;; Not on a keystroke in body text: a 10-Q has hundreds of paragraphs to scan. An edit by a script
;; elsewhere in a heading's words shows in the Outline at the next one of these.
(add-hook! 'text-changed
           (lambda (b)
             (when (and (docling-document-of b) (page-document b))
               (define g (state-units-gen (page-state b)))
               (when (or (not (eqv? g (send b local-ref 'docling-outline-gen #f)))
                         (let ([i (paragraph-info b (caret-paragraph b))])
                           (and i (eq? (hd-kind i) 'text) (member (hd-label i) '("title" "section_header")))))
                 (send b local-set! 'docling-outline-gen g)
                 (run-hook 'docling-headings-changed b)))))

;; ---- Structure ----------------------------------------------------------------------------------

;; The blocks the page would show with Structure `on?`: the same as now unless hidden items appear or go.
(define (shown-with b on?)
  (map block-ref (docling-blocks (docling-edited-document b)
                                 #:furniture? (or on? (setting-ref 'docling-show-furniture))
                                 #:picture-text? on?)))

;; Show Structure on or off for `b` (the setting is the caller's). Only the names in the margin change when
;; nothing hidden appears or disappears: the page, its undo and its line breaks stay. When hidden items
;; (page headers, text inside pictures) come or go the page is rendered again, which makes the edited
;; document the new base and clears undo (§10.6); the person is told when that loses edits they could
;; have undone.
(define (docling-set-structure! b on?)
  (define l (layout-of b))
  (when (and l (docling-document-of b) (not (docling-source-view? b)))
    (cond
      [(equal? (shown-with b on?) (shown-with b (layout-labels? l)))
       (send b local-set! 'docling-layout (struct-copy layout l [labels? on?]))
       (page-set-opts! b (struct-copy dlopts (page-opts b) [labels? on?]))]
      [else
       (define edited? (not (eqv? (page-version b) (send b local-ref 'docling-render-version #f))))
       (docling-rerender! b)
       (when edited?
         (message "~a: ~a, so undo history was cleared."
                  (send b get-name)
                  (if on? "showing the structure brought back hidden text" "hiding page headers and picture text changed the page")))])))

(define (docling-rerender! b)
  (when (docling-document-of b)
    ;; keep the person's edits: render the document as the page holds it now
    (when (page-document b) (send b local-set! 'docling-doc (docling-edited-document b)))
    (render! b)))

(define (docling-paragraph-label b p)
  (define i (and (layout-of b) (<= 0 p (last-paragraph b)) (paragraph-info b p)))
  (and i (hd-label i)))

;; The name Structure shows for paragraph `p` (Title, Heading 2, List Item, ...), or #f.
(define (docling-paragraph-name b p)
  (define i (and (layout-of b) (<= 0 p (last-paragraph b)) (paragraph-info b p)))
  (and i (office-name (hd-kind i) (hd-label i) (hd-block i)
                      (let ([blk (hd-block i)] [d (docling-document-of b)]) (and blk d (block-ref blk) (picture-text? d (block-ref blk)) #t))
                      (<= (- (paragraph-end b p) (paragraph-start b p)) 1))))

;; (start . end) of every struck run between positions `from` and `to`.
(define (docling-strike-ranges b [from 0] [to (page-length b)])
  (for*/list ([p (in-range (position-paragraph b from) (add1 (position-paragraph b to)))]
              [parts (in-value (paragraph-runs b p))]
              #:when parts
              [part (in-list parts)]
              #:when (and (vector-ref part 0) (run-strike (vector-ref part 0))
                          (< (vector-ref part 1) (vector-ref part 2))))
    (cons (vector-ref part 1) (vector-ref part 2))))

;; ---- formatting (docs/DOCLING-MODE-DESIGN.md §3 rule 2) -------------------------------------------

;; The paragraphs the selection touches, with their runs as the page holds them and the part of
;; the selection that falls in each, as offsets in the paragraph's text: (list p runs a b).
(define (selection-parts b)
  (define-values (s e) (page-selection b))
  (for*/list ([p (in-range (position-paragraph b s) (add1 (position-paragraph b e)))]
              [parts (in-value (paragraph-runs b p))]
              #:when parts)
    (define ps (+ 1 (paragraph-start b p)))
    (define runs (for/list ([part (in-list parts)])
                   (struct-copy run (or (vector-ref part 0) empty-run)
                                [text (page-text b (vector-ref part 1) (vector-ref part 2))])))
    (list p runs (max 0 (- s ps)) (max 0 (- e ps)))))

(define (same-run-info? a b)
  (and a b (same-look? a b) (equal? (run-ref a) (run-ref b))))

;; The edits and units that make paragraph `p` hold `new-runs`, whose texts joined by one space are the
;; text it has: only the units change, one position at a time, each replaced by what stands there now,
;; so no text moves and the annotations on the paragraph keep their words (a join is a space that carries
;; a run). The head when the first run's look changed; a join where a run begins, ends or changed; a space
;; where two runs became one. (values edits units).
(define (paragraph-rebuild b p new-runs)
  (define ps (paragraph-start b p))
  (define info (paragraph-info b p))
  (define head (for/first ([d (in-list (page-units-on b p))] #:when (dl-head? (decoration-spec d))) (decoration-spec d)))
  (define had (for/hash ([part (in-list (cdr (paragraph-runs b p)))]) (values (sub1 (vector-ref part 1)) (vector-ref part 0))))
  (define wanted
    (let loop ([rs new-runs] [start (add1 ps)] [acc (hash)])
      (cond
        [(or (null? rs) (null? (cdr rs))) acc]
        [else (define join (+ start (string-length (run-text (car rs)))))
              (loop (cdr rs) (add1 join) (hash-set acc join (cadr rs)))])))
  (define swaps
    (append
     (if (same-run-info? (hd-run0 info) (car new-runs))
         '()
         (list (list ps (string head-char) (dl-head (struct-copy hd info [run0 (car new-runs)]) (dl-head-pic-text? head)))))
     (for*/list ([pos (in-list (sort (remove-duplicates (append (hash-keys had) (hash-keys wanted))) <))]
                 [o (in-value (hash-ref had pos #f))]
                 [n (in-value (hash-ref wanted pos #f))]
                 #:unless (and o n (same-run-info? o n)))
       (list pos " " (and n (dl-join n))))))
  (values (for/list ([x (in-list swaps)]) (list (car x) (add1 (car x)) (cadr x)))
          (for/list ([x (in-list swaps)] #:when (caddr x)) (list (car x) (add1 (car x)) (caddr x)))))

;; Runs `change` ((runs a b) -> runs) over the paragraphs the selection touches, as one undo step.
;; The selection stays where it was. Not a toggle's decision: see `docling-format!`.
(define (change-selection! b change)
  (define parts (selection-parts b))
  (define-values (s e) (page-selection b))
  (define-values (edits units)
    (for*/fold ([edits '()] [units '()]) ([part (in-list parts)]
                                          [new (in-value (change (cadr part) (caddr part) (cadddr part)))]
                                          #:unless (equal? new (cadr part)))
      (define-values (es us) (paragraph-rebuild b (car part) new))
      (values (append edits es) (append units us))))
  (unless (null? edits)
    (page-edit! b (sort edits < #:key car) #:units units #:selection (cons s e))))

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
;; last, replaced in one edit (so one ⌘Z undoes the command) and the comments re-anchored. The caret is
;; put back by the command.

(define (docling-editable? [b (current-buffer)])
  (and (docling-document-of b) (page-document b) (not (send b read-only-reason)) #t))

;; The head info of the paragraph the caret is in, or #f.
(define (docling-caret-info [b (current-buffer)])
  (and (docling-document-of b) (layout-of b) (page-document b)
       (paragraph-info b (caret-paragraph b))))

;; Whether the caret is a caret at the very start of a text paragraph's text (not the first one).
(define (docling-at-paragraph-start? [b (current-buffer)])
  (and (docling-editable? b)
       (let-values ([(s e) (page-selection b)])
         (and (= s e)
              (let* ([p (position-paragraph b s)] [i (paragraph-info b p)])
                (and i (eq? (hd-kind i) 'text) (> p 0) (= s (add1 (paragraph-start b p)))))))))

;; The page made to hold `new` entries: only the paragraphs from the first entry that differs to the
;; last are replaced, as one edit.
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
    (paragraph-start b (if (and above (eq? (hd-kind above) 'divider)) (sub1 p) p)))
  ;; nothing replaced: the new blocks go just above entry k, or above the whole of its float's group,
  ;; whose first paragraph on the page may be a caption drawn above it
  (define (first-para-of j)
    (define g (for/first ([g (in-list (float-groups (vector->list old) d))] #:when (memv j g)) g))
    (apply min (for/list ([x (in-list (or g (list j)))]) (car (vector-ref pairs x)))))
  (define (next-block-start p)
    (let loop ([q p])
      (define i (and (<= q (last-paragraph b)) (paragraph-info b q)))
      (cond [(not i) (page-length b)]
            [(eq? (hd-kind i) 'divider) (loop (add1 q))]
            [else (paragraph-start b q)])))
  (define start (cond [(pair? replaced) (para-start-above (apply min replaced))]
                      [(< k n) (para-start-above (first-para-of k))]
                      [else (page-length b)]))
  ;; up to the next block's own paragraph: a page line before it belongs to it and is drawn again
  (define end (cond [(pair? replaced) (next-block-start (add1 (apply max replaced)))]
                    [(< k n) (paragraph-start b (first-para-of k))]
                    [else start]))
  (define last-page (for/or ([j (in-range (sub1 k) -1 -1)]) (block-page (entry-block (vector-ref newv j)))))
  (define-values (text units)
    (render-entries (for/list ([j (in-range k (- m s))]) (vector-ref newv j))
                    #:paged? (layout-paged? l) #:dir (layout-dir l)
                    #:doc (docling-document-of b)
                    #:last-page last-page
                    #:following (and (< (- m s) m) (vector-ref newv (- m s)))))
  (page-edit! b (list (list start end text)) #:units (shift-units units start))
  (set-annotations! b (page-annotations b))
  (note-comments! b))

;; The index in pairs of the entry that paragraph `p` is, or #f.
(define (entry-index-of pairs p) (for/first ([x (in-list pairs)] [j (in-naturals)] #:when (= (car x) p)) j))

;; Where in a paragraph's runs a position is: (cons run-index offset), at a join the run on the side
;; the position is on.
(define (run-location b p s)
  (for/or ([part (in-list (paragraph-runs b p))] [k (in-naturals)])
    (and (<= (vector-ref part 1) s (vector-ref part 2)) (cons k (- s (vector-ref part 1))))))

;; A line break inside the item's text (Shift-Enter; Enter in a code block): a break at the caret, a
;; selection replaced. One undo step.
(define (docling-insert-break! b)
  (when (docling-editable? b)
    (define-values (s0 e0) (page-selection b))
    (define p (position-paragraph b s0))
    (when (and (paragraph-runs b p) (= p (position-paragraph b e0)) (> s0 (paragraph-start b p)))
      (page-edit! b (list (list s0 e0 (string break-char))) #:units (list (list s0 (add1 s0) (dl-break #\newline)))
                  #:selection (cons (add1 s0) (add1 s0))))))

;; A paragraph's runs (paragraph-runs: (vector run start end), a join between each two) with [s, e)
;; taken out; a join inside it joins its two runs, the first one's look kept.
(define (runs-without parts s e)
  (define kept+ends                     ; newest first: (cons run end-of-run), the join at end-of-run
    (for/fold ([acc '()]) ([v (in-list parts)])
      (define r (or (vector-ref v 0) empty-run))
      (define st (vector-ref v 1))
      (define t (run-text r))
      (define a (max 0 (min (- s st) (string-length t))))
      (define z (max 0 (min (- e st) (string-length t))))
      (define kept (struct-copy run r [text (string-append (substring t 0 a) (substring t z))]))
      (if (and (pair? acc) (<= s (cdar acc)) (< (cdar acc) e))      ; the join before it is deleted
          (cons (cons (struct-copy run (caar acc) [text (string-append (run-text (caar acc)) (run-text kept))])
                      (vector-ref v 2))
                (cdr acc))
          (cons (cons kept (vector-ref v 2)) acc))))
  (reverse (map car kept+ends)))
;; Enter: the paragraph is split at the caret (a selection is deleted first, inside one paragraph); in a code
;; block it is a line break in the same item.
(define (docling-split! b)
  (define code? (let ([i (docling-caret-info b)]) (and i (equal? (hd-label i) "code"))))
  (cond
    [(and code? (docling-editable? b)) (docling-insert-break! b)]
    [(docling-editable? b)
     (define-values (s0 e0) (page-selection b))
     (define p (position-paragraph b s0))
     (when (and (paragraph-runs b p) (= p (position-paragraph b e0)) (> s0 (paragraph-start b p)))
       (define loc (run-location b p s0))
       (define pairs (page-entries b))
       (define j (entry-index-of pairs p))
       (when (and loc j)
         ;; a selection goes from the runs first, in the same edit, so Enter is one undo step
         (define es (let ([es (map cdr pairs)])
                      (if (< s0 e0)
                          (let ([e (list-ref es j)])
                            (list-set es j (struct-copy entry e [block (struct-copy block (entry-block e)
                                                                                    [runs (runs-without (paragraph-runs b p) s0 e0)])])))
                          es)))
         (replace-entries! b (split-entry (docling-document-of b) es j (car loc) (cdr loc)))
         (define q (car (list-ref (page-entries b) (add1 j))))
         (go-to-paragraph! b q)))]))

;; Backspace at the start of a paragraph: it joins the one before when their labels allow it;
;; otherwise the caret goes to the end of the paragraph before. #t when it did something.
;; space?: the paragraph before ends with a space first, unless it ends with white space already
;; (Fix This for a sentence split at a break), in the same undo step.
(define (docling-merge-back! b #:space? [space? #f])
  (cond
    [(docling-at-paragraph-start? b)
     (define p (caret-paragraph b))
     (define pairs (page-entries b))
     (define j (entry-index-of pairs p))
     (define es (let ([es (map cdr pairs)]) (if (and space? j (> j 0)) (with-trailing-space es (sub1 j)) es)))
     (cond
       [(and j (mergeable? es j))
        (define-values (merged before) (merge-entry es j))
        (replace-entries! b merged)
        (define pp (car (list-ref (page-entries b) (sub1 j))))
        (page-set-selection! b (+ (paragraph-start b pp) 1 before))
        #t]
       [else
        (page-set-selection! b (paragraph-end b (sub1 p)))
        #t])]
    [else #f]))
;; es with entry i's last run ending in a space (unless it ends in white space or has no runs).
(define (with-trailing-space es i)
  (define e (list-ref es i))
  (define rs (block-runs (entry-block e)))
  (if (or (null? rs) (regexp-match? #px"\\s$" (run-text (last rs))))
      es
      (let* ([r (last rs)]
             [rs* (append (drop-right rs 1) (list (struct-copy run r [text (string-append (run-text r) " ")])))])
        (list-set es i (struct-copy entry e [block (struct-copy block (entry-block e) [runs rs*])])))))
;; Backspace that would delete a head (the engine's view deletes the character before the caret): the
;; join instead, once the refused edit is done with, on the tab the edit was for (the one whose page
;; state `s` is, not the tab in front), and only when its caret is just after that head, as Backspace
;; leaves it. Any other edit over a head (a script's delete) is only refused.
(set-docling-head-delete-handler!
 (lambda (s head-pos)
   (define b (for/first ([b (in-list (all-buffers))] #:when (eq? (page-state b) s)) b))
   (when b
     (define-values (cs ce) (page-selection b))
     (when (= cs ce (add1 head-pos))
       (queue-callback (lambda () (docling-merge-back! b)) #f)))))

;; Paragraph Type: the paragraph the caret is in gets `label` (and heading `level`).
(define (docling-set-type! b label level)
  (define-values (s e) (page-selection b))
  (define pairs (page-entries b))
  (define j (entry-index-of pairs (position-paragraph b s)))
  (when (and j (docling-editable? b) (eq? (block-kind (entry-block (cdr (list-ref pairs j)))) 'text))
    (replace-entries! b (relabel-entry (map cdr pairs) j label level))
    (page-set-selection! b s e)))

;; Move Up (dir -1) and Move Down (+1): the paragraph with what is under it swaps with its sibling.
(define (docling-move! b dir)
  (define-values (s e) (page-selection b))
  (define p (position-paragraph b s))
  (define pairs (page-entries b))
  (define j (entry-index-of pairs p))
  (when (and j (docling-editable? b))
    (define es (map cdr pairs))
    (define-values (moved j2) (move-with-captions (docling-document-of b) es j dir))
    (unless (equal? moved es)
      (define off (- s (paragraph-start b p)))
      (replace-entries! b moved)
      (define q (car (list-ref (page-entries b) j2)))
      (page-set-selection! b (+ (paragraph-start b q) off)))))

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
  (define-values (s e) (page-selection b))
  (define pairs (page-entries b))
  (define j (entry-index-of pairs (position-paragraph b s)))
  (when (and j (docling-editable? b) (eq? (block-kind (entry-block (cdr (list-ref pairs j)))) 'text))
    (replace-entries! b (set-layer-entry (map cdr pairs) j layer))
    (page-set-selection! b s e)))

;; A command that is a function of the entries: `(f base entries j)` -> entries, where j is the entry the
;; caret is in. The selection stays where it was. (Renumber List and the list item styles.)
(define (docling-apply! b f)
  (define-values (s e) (page-selection b))
  (define pairs (page-entries b))
  (define j (entry-index-of pairs (position-paragraph b s)))
  (when (and j (docling-editable? b))
    (define es (map cdr pairs))
    (define es2 (f (docling-document-of b) es j))
    (unless (equal? es es2)
      (replace-entries! b es2)
      (page-set-selection! b s e))))

;; ---- the codec (Shared foundations item 2) --------------------------------------------------

;; Load half: the file's bytes, into a tab already set to this Language. A file that sniffed as Docling
;; but does not parse is shown as its text, and saved as UTF-8 text.
(define (docling-load! b bs)
  (define text (bytes->string/utf-8 bs #\?))
  (cond
    [(show-json! b text) (void)]
    [else
     (send b set-read-only! #f)
     (give-back-text! b text)
     (message "~a could not be read as a Docling document, so it is shown as text." (send b get-name))]))

;; Save half: the document's JSON with the edits written in (docling/sync.rkt), losslessly
;; (docling/json.rkt); never the rendering. Kept until the next edit, since backups ask often.
(define (docling-save b)
  (define d (docling-document-of b))
  (cond
    [(not d) (string->bytes/utf-8 (let ([e (engine-document-of b)]) (if e (send e document-text) (send b document-text))))]
    [else
     (define v (page-version b))
     (define cached (send b local-ref 'docling-saved #f))
     (cond
       [(and cached (eqv? (car cached) v)) (cdr cached)]
       [else
        (define bs (string->bytes/utf-8 (jdoc->string (docling-edited-document b))))
        (send b local-set! 'docling-saved (cons v bs))
        bs])]))
