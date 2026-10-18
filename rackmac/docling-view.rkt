#lang racket/base
;; The Docling Language's view (docs/DOCLING-MODE-DESIGN.md): a Docling document, a JSON file,
;; shown as the page it describes, and nothing more than it says. Each block of the reading
;; order (docling/model.rkt) is one paragraph: titles and section headers in the note heading
;; styles (a title as Docling's own Markdown writes "#", a level-1 section header as "##"),
;; list items indented with their stored marker, the runs of a paragraph with Docling's five
;; formatting flags and links, joined by a space as Docling's serializers join them; tables as
;; an aligned grid, pictures from their embedded image, page headers and footers dimmed,
;; comments under the paragraph they annotate, and a thin "Page n" line where provenance
;; moves to another page. A gutter on the left names each block's label, so what a reader sees
;; and what an AI reading the file gets are visibly the same thing.
;;
;; The file is the JSON, kept losslessly (docling/json.rkt); the editor holds a rendering of it.
;; So the Language has a codec (DESIGN.md §1, Shared foundations item 2): its load half renders
;; the file's bytes, its save half writes the JSON, and Save and recovery go through it, never
;; through the rendering. This version is read-only, with a reason (buffer% `set-read-only!`).
;; Switching to another Language puts the JSON back in the editor. Positions here are offsets in
;; the rendering, not in the file (docs/DOCLING-MODE-DESIGN.md §2).
;;
;; Sequencing (buffer.rkt `set-mode!`): on-enable swaps the text, the base restyle runs, then the
;; highlighter styles; a locked text% ignores style changes, so rendering and styling run with
;; write access. lang-docling.rkt registers the Language and its commands.
(require racket/class racket/gui/base racket/list racket/string racket/path
         "docling/json.rkt" "docling/model.rkt" "docling/sync.rkt" "docling/format.rkt" "docling-edit.rkt" "docling-table.rkt" "docling-picture.rkt" "md-style.rkt" "hook.rkt" "settings.rkt" "theme.rkt" "editor.rkt" "strike.rkt"
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide docling-sniff-rx docling-view-enable! docling-view-disable! docling-highlight!
         docling-load! docling-save docling-rerender! docling-document-of
         docling-paragraph-label docling-strike-ranges gutter-width docling-restyle-edit!
         docling-edited-document docling-format! docling-inline-format docling-link-prompt
         (struct-out layout))

;; A Docling file says what it is in its first key (docling-core writes `schema_name` first),
;; matched on the file's first bytes (`#:sniff`).
(define docling-sniff-rx #px#"^\\s*\\{\\s*\"schema_name\"\\s*:\\s*\"DoclingDocument\"")

(define-setting docling-show-labels
  #:contract boolean? #:default #t #:category "Docling"
  #:doc "Show each block's Docling label (title, section header, list item, caption, ...) in the left margin.")
(define-setting docling-show-furniture
  #:contract boolean? #:default #t #:category "Docling"
  #:doc "Show page headers and footers (Docling's furniture layer), dimmed.")

;; ---- the rendering ------------------------------------------------------------------------

;; text: the rendering as inserted, a placeholder character (U+FFFC) at every snip of one position
;; and the cells' text at a table. snips: (position . maker), in order: item heads, joins, tables
;; and pictures, made when inserted. gutter: the label margin's width, 0 when labels are hidden.
;; Nothing else is kept: styles, margins, labels and strikes are read from the snips in the editor.
(struct layout (text snips gutter) #:transparent)

(define (docling-document-of b) (send b local-ref 'docling-doc #f))
(define (layout-of b) (send b local-ref 'docling-layout #f))

(define gutter-width 92)
(define list-indent 24)
(define comment-indent 18)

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
     [("caption") '(emph docling-small)]
     [("footnote") '(docling-small)]
     [("page_header" "page_footer") '(docling-small)]
     [else '()])
   (if (member (block-layer b) '("furniture" "background")) '(docling-dim) '())))

(define (run-roles r)
  (append (if (run-bold r) '(strong) '())
          (if (run-italic r) '(emph) '())
          (if (run-underline r) '(docling-underline) '())
          (case (run-script r) [(super) '(docling-super)] [(sub) '(docling-sub)] [else '()])
          (if (run-link r) '(link) '())))

(define (comment-line c)
  (define who (string-join (filter values (list (comment-author c) (and (comment-time c) (substring-before (comment-time c) "T")))) ", "))
  (string-append (if (string=? who "") "Comment: " (string-append "Comment (" who "): ")) (comment-text c)))
(define (substring-before s sep)
  (define m (regexp-match-positions (regexp-quote sep) s))
  (if m (substring s 0 (caar m)) s))

(define placeholder (string (integer->char #xFFFC)))

;; Builds the rendering of `d` as a layout. `dir`: the document's folder, where Docling's
;; "referenced" pictures are. Every paragraph starts with an item-head snip (docling-edit.rkt),
;; and a join snip stands between the runs of a paragraph.
(define (build-layout d #:labels? labels? #:furniture? furniture? #:dir [dir #f])
  (define blocks (docling-blocks d #:furniture? furniture?))
  (define out (open-output-string))
  (define pos 0)
  (define snips '())
  (define (emit! s) (write-string s out) (set! pos (+ pos (string-length s))))
  ;; a snip of `(string-length text)` positions, whose placeholder text is `text`
  (define (snip! maker text) (set! snips (cons (cons pos maker) snips)) (emit! text))
  (define (head! info) (snip! (lambda () (new docling-head% [info info])) placeholder))
  (define (end-para!) (emit! "\n"))
  (define last-page #f)
  (define paged? (for/or ([b (in-list blocks)]) (block-page b)))
  (for ([b (in-list blocks)])
    (define page (block-page b))
    (when (and paged? page last-page (not (= page last-page)))
      (head! (hd 'divider #f #f 0 #f))
      (emit! (format "Page ~a" page))
      (end-para!))
    (when page (set! last-page page))
    (define label (block-label b))
    (define depth (block-depth b))
    (case (block-kind b)
      [(text)
       (head! (hd 'text (struct-copy block b [runs '()]) label depth
                  (and (pair? (block-runs b)) (car (block-runs b)))))
       (for ([r (in-list (block-runs b))] [k (in-naturals)])
         (when (> k 0) (snip! (lambda () (new docling-join% [run r])) " "))
         (emit! (run-text r)))
       (end-para!)]
      [(table)
       (head! (hd 'table b label depth #f))
       (cond
         [(or (zero? (block-rows b)) (zero? (block-cols b))) (emit! "[empty table]")]
         [else
          ;; the grid stands for its cells' text (docling-table.rkt), so Find and Copy see it
          (define rows (block-rows b)) (define cols (block-cols b)) (define cells (block-cells b))
          (define indent (+ (if labels? gutter-width 0) (* list-indent depth)))   ; its paragraph's margin
          (snip! (lambda () (new table-snip% [rows rows] [cols cols] [cells cells] [indent indent]))
                 (table-plain-text rows cols cells))])
       (end-para!)]
      [(picture)
       (head! (hd 'picture b label depth #f))
       (define source (picture-source (block-image b) dir))
       (define size (block-image-size b))
       (cond
         [source (snip! (lambda () (new picture-snip% [source source]
                                        [width (and size (car size))]
                                        [height (and size (cdr size))]))
                        placeholder)]
         [else (emit! "[picture]")])
       (end-para!)]
      [else
       (head! (hd 'other b label depth #f))
       (emit! (format "[~a]" label))
       (end-para!)])
    (for ([c (in-list (block-comments b))])
      (head! (hd 'comment #f "comment" depth #f))
      (emit! (comment-line c))
      (end-para!)))
  (layout (get-output-string out) (reverse snips) (if labels? gutter-width 0)))

;; ---- styles -------------------------------------------------------------------------------

(define md-roles '(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6 strong emph code code-block link))

;; Sub- and superscript start from the shared delta (strike.rkt); the rest is added to it.
(define (own-delta roles)
  (define script (cond [(memq 'docling-super roles) 'super] [(memq 'docling-sub roles) 'sub] [else #f]))
  (define d (if script (script-delta script) (make-object style-delta%)))
  (define size
    (for/fold ([m (if script 0.75 1.0)]) ([r (in-list roles)])
      (* m (case r [(docling-small docling-comment) 0.88] [(docling-divider) 0.8] [else 1.0]))))
  (unless (= size 1.0) (send d set-size-mult size))
  (when (memq 'docling-underline roles) (send d set-underlined-on #t))
  (when (memq 'docling-formula roles) (send d set-style-on 'italic))
  (cond
    [(memq 'docling-comment roles) (send d set-delta-foreground (color-token 'accent))]
    [(or (memq 'docling-dim roles) (memq 'docling-divider roles)) (send d set-delta-foreground (color-token 'text-2))]
    [else (void)])
  d)

(define style-cache (make-hash))
(define (style-for base-name key)
  (hash-ref! style-cache (list* (current-theme-name) base-name key)
             (lambda ()
               (define base (markdown-style-for base-name (filter (lambda (r) (memq r md-roles)) key)))
               (define own (filter (lambda (r) (not (memq r md-roles))) key))
               (if (null? own)
                   base
                   (send editor-style-list find-or-create-style base (own-delta own))))))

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
  (define l (build-layout d #:labels? (setting-ref 'docling-show-labels)
                          #:furniture? (setting-ref 'docling-show-furniture)
                          #:dir (and p (path-only p))))
  (send b local-set! 'docling-layout l)
  (send b local-remove! 'docling-saved)
  (with-write-access b (lambda () (replace-text! b (layout-text l) (layout-snips l)))))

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
  (blocks->jdoc (docling-document-of b) (editor-blocks b)))

;; on-disable: the JSON, with the edits, goes back in the editor, unless the page was replaced
;; meanwhile (reloading the file empties the editor before the Language is set again).
(define (docling-view-disable! b)
  (define d (docling-document-of b))
  (when (and d (page-present? b))
    (define json (jdoc->string (docling-edited-document b)))
    (with-write-access b (lambda () (replace-text! b json '()))))
  (send b set-read-only! #f)
  (send b local-remove! 'docling-doc)
  (send b local-remove! 'docling-layout)
  (send b local-remove! 'docling-saved)
  (send b local-remove! 'file-note)
  (for ([p (in-range (add1 (send b last-paragraph)))])
    (send b set-paragraph-margins p 0 0 0)
    (send b set-paragraph-alignment p 'left)))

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
    [(other) (append '(docling-dim) (block-roles blk))]
    [(divider) '(docling-divider)]
    [(comment) '(docling-comment)]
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

(define (set-paragraph-layout! b p g)
  (define i (paragraph-info b p))
  (when i
    (define left (+ g (* list-indent (hd-depth i)) (if (eq? (hd-kind i) 'comment) comment-indent 0)))
    (send b set-paragraph-margins p left left 0)
    (send b set-paragraph-alignment p (if (eq? (hd-kind i) 'divider) 'center 'left))))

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
;; since a paragraph is one item until items can be split; then the paragraph it touched is styled
;; again from its snips.
(define (docling-restyle-edit! b start old-end new-len)
  (when (and (layout-of b) (not (rendering?)))      ; the view's own rendering is styled once, afterwards
    (repair-line-breaks! b start new-len)
    (define p (send b position-paragraph (min start (send b last-position))))
    (with-write-access b (lambda () (restyle-paragraph! b p (send b default-style-name))))
    (run-hook 'document-restyled b (send b paragraph-start-position p) (send b paragraph-end-position p))))

(define (repair-line-breaks! b start new-len)
  (when (and (> new-len 0) (docling-shown-in? b))
    (define inserted (send b get-text start (min (+ start new-len) (send b last-position))))
    (define breaks (regexp-match-positions* #rx"[\r\n]" inserted))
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

;; Puts `new-runs` in paragraph `p` in place of the runs it has: the head and the joins are rebuilt, the
;; paragraph's text is the same, so no position moves. Part of the caller's edit sequence.
(define (rebuild-paragraph! b p new-runs)
  (define ps (send b paragraph-start-position p))
  (define pe (send b paragraph-end-position p))
  (define info (send (paragraph-head b p) get-info))
  (call-rendering
   (lambda ()
     (send b delete ps pe)
     (send b insert (new docling-head% [info (struct-copy hd info [run0 (car new-runs)])]) ps)
     (define (end) (send b paragraph-end-position p))
     (for ([r (in-list new-runs)] [k (in-naturals)])
       (when (> k 0) (send b insert (new docling-join% [run r]) (end)))
       (send b insert (run-text r) (end))))))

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

(define label-font (make-font #:size 10 #:family 'swiss))

(define (paint-labels! b dc left top right bottom dx dy)
  (define l (and (send b local-ref 'docling-doc #f) (layout-of b)))
  (when (and l (> (layout-gutter l) 0))
    (define from (send b line-start-position (send b find-line top)))
    (define to (send b line-end-position (send b find-line bottom)))
    (define y (box 0.0))
    (define old-font (send dc get-font))
    (define old-color (send dc get-text-foreground))
    ;; at each paragraph's first line, right-aligned in the gutter
    (send dc set-font label-font)
    (send dc set-text-foreground (color-token 'text-disabled))
    (for ([p (in-range (send b position-paragraph from) (add1 (send b position-paragraph to)))])
      (define label (docling-paragraph-label b p))
      (when label
        (send b position-location (send b paragraph-start-position p) #f y #t)
        (define-values (w h d a) (send dc get-text-extent label))
        (send dc draw-text label (+ dx (- (layout-gutter l) 12 w)) (+ dy (unbox y) 2))))
    (send dc set-font old-font)
    (send dc set-text-foreground old-color)))

(add-hook! 'paint-document paint-labels!)
