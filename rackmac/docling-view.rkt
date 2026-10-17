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
         "docling/json.rkt" "docling/model.rkt" "docling-table.rkt" "docling-picture.rkt" "md-style.rkt" "hook.rkt" "settings.rkt" "theme.rkt" "editor.rkt" "strike.rkt"
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide docling-sniff-rx docling-view-enable! docling-view-disable! docling-highlight!
         docling-load! docling-save docling-rerender! docling-document-of
         docling-paragraph-label docling-strike-ranges gutter-width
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

;; text: the rendering, exactly as inserted (it tells whether the editor still holds it).
;; spans: (start end key) styles. paras: per paragraph #(label depth kind). strikes: (start . end).
;; snips: (position . maker), a picture's image or a table's grid, made when inserted. gutter:
;; the label margin's width, 0 when labels are hidden.
(struct layout (text spans paras strikes snips gutter) #:transparent)

(define (docling-document-of b) (send b local-ref 'docling-doc #f))
(define (layout-of b) (send b local-ref 'docling-layout #f))

(define gutter-width 92)
(define list-indent 24)
(define comment-indent 18)

;; A list item's marker as the reader sees it: as stored; an unnumbered item with no marker
;; (Docling's Word reader leaves bullets empty) shows a bullet, which is not in the file.
(define (marker-text b)
  (define m (block-marker b))
  (cond [(and m (not (string=? m ""))) m]
        [(block-enumerated b) "#."]
        [else "•"]))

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

;; Builds the rendering of `d` as a layout. `dir`: the document's folder, where Docling's
;; "referenced" pictures are.
(define (build-layout d #:labels? labels? #:furniture? furniture? #:dir [dir #f])
  (define blocks (docling-blocks d #:furniture? furniture?))
  (define out (open-output-string))
  (define pos 0)
  (define spans '())
  (define paras '())
  (define strikes '())
  (define snips '())
  (define (emit! s [key '()])
    (unless (string=? s "")
      (write-string s out)
      (unless (null? key) (set! spans (cons (list pos (+ pos (string-length s)) key) spans)))
      (set! pos (+ pos (string-length s)))))
  (define (end-para! label depth kind)
    (emit! "\n")
    (set! paras (cons (vector label depth kind) paras)))
  (define last-page #f)
  (define paged? (for/or ([b (in-list blocks)]) (block-page b)))
  (for ([b (in-list blocks)])
    (define page (block-page b))
    (when (and paged? page last-page (not (= page last-page)))
      (emit! (format "Page ~a" page) '(docling-divider))
      (end-para! #f 0 'divider))
    (when page (set! last-page page))
    (define label (block-label b))
    (define depth (block-depth b))
    (define roles (block-roles b))
    (case (block-kind b)
      [(text)
       (when (equal? label "list_item")
         (emit! (string-append (marker-text b) " ") roles))
       (when (member label '("checkbox_selected" "checkbox_unselected"))
         (emit! (if (equal? label "checkbox_selected") "☑ " "☐ ") roles))
       (for ([r (in-list (filter (lambda (r) (not (string=? (run-text r) ""))) (block-runs b)))]
             [k (in-naturals)])
         (when (> k 0) (emit! " " roles))
         (define start pos)
         (emit! (run-text r) (append roles (run-roles r)))
         (when (run-strike r) (set! strikes (cons (cons start pos) strikes))))
       (end-para! label depth 'text)]
      [(table)
       (cond
         [(or (zero? (block-rows b)) (zero? (block-cols b))) (emit! "[empty table]" (append '(docling-dim) roles))]
         [else
          ;; the grid stands for its cells' text (docling-table.rkt), so Find and Copy see it
          (define rows (block-rows b)) (define cols (block-cols b)) (define cells (block-cells b))
          (define indent (+ (if labels? gutter-width 0) (* list-indent depth)))   ; its paragraph's margin
          (set! snips (cons (cons pos (lambda () (new table-snip% [rows rows] [cols cols] [cells cells] [indent indent]))) snips))
          (emit! (table-plain-text rows cols cells) roles)])
       (end-para! label depth 'table)]
      [(picture)
       (define source (picture-source (block-image b) dir))
       (define size (block-image-size b))
       (cond
         [source (set! snips (cons (cons pos (lambda () (new picture-snip% [source source]
                                                             [width (and size (car size))]
                                                             [height (and size (cdr size))])))
                                   snips))
             (set! pos (add1 pos))                        ; the image snip's one position
             (write-string (string (integer->char #xFFFC)) out)]
         [else (emit! "[picture]" (append '(docling-dim) roles))])
       (end-para! label depth 'picture)]
      [else
       (emit! (format "[~a]" label) (append '(docling-dim) roles))
       (end-para! label depth 'other)])
    (for ([c (in-list (block-comments b))])
      (emit! (comment-line c) '(docling-comment))
      (end-para! "comment" depth 'comment)))
  (layout (get-output-string out) (reverse spans) (list->vector (reverse paras))
          (reverse strikes) (reverse snips) (if labels? gutter-width 0)))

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

;; Changes the editor of a read-only document (rendering, styling) without touching undo's
;; record of the modified state, then puts the lock back (buffer% `call-with-write-access`).
(define (with-write-access b thunk)
  (define was-modified? (send b is-modified?))
  (send b call-with-write-access
        (lambda ()
          (send b begin-edit-sequence #f #f)
          (dynamic-wind void thunk (lambda () (send b end-edit-sequence)))))
  (unless (eq? was-modified? (send b is-modified?)) (send b set-modified was-modified?)))

;; Replaces the editor's text outside undo, the way buffer% loads a file. `text` holds, where
;; each snip goes, as many characters as the snip has positions (U+FFFC for a picture, the cells'
;; text for a table): the text between is inserted as text, each snip in its place.
(define (replace-text! b text snips)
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
  (send b set-position 0))

(define (render! b)
  (define d (docling-document-of b))
  (define p (send b get-path))
  (define l (build-layout d #:labels? (setting-ref 'docling-show-labels)
                          #:furniture? (setting-ref 'docling-show-furniture)
                          #:dir (and p (path-only p))))
  (send b local-set! 'docling-layout l)
  (with-write-access b (lambda () (replace-text! b (layout-text l) (layout-snips l)))))

;; The schema this mode reads: docling-core's CURRENT_VERSION when it was written.
(define known-major 1)
(define known-minor 10)
(define (newer-schema? v)
  (define m (and (string? v) (regexp-match #px"^(\\d+)\\.(\\d+)" v)))
  (and m (let ([major (string->number (cadr m))] [minor (string->number (caddr m))])
           (or (not (= major known-major)) (> minor known-minor)))))

;; Read-only with a reason (Shared foundations item 7): every Docling document in this version,
;; and why, more pointedly for a schema newer than the mode knows.
(define (read-only-why d)
  (define v (docling-version d))
  (if (newer-schema? v)
      (format "This Docling document uses schema ~a, newer than Rackmac reads (~a.~a), so it is open read-only."
              v known-major known-minor)
      "Docling documents open read-only in this version of Rackmac."))

;; Shows the file's JSON as the page; #f (and nothing changed) when it is not a Docling document.
(define (show-json! b text)
  (define d (with-handlers ([exn:fail:json-syntax? (lambda (e) #f)]) (string->jdoc text)))
  (cond
    [(and d (docling-document? d))
     (send b local-set! 'docling-doc d)
     (send b local-set! 'file-note (read-only-why d))          ; what open-file! says on opening
     (send b set-read-only! (read-only-why d))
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

;; on-disable: the JSON goes back in the editor, unless the rendering was replaced meanwhile
;; (reloading the file empties the editor before the Language is set again).
(define (docling-view-disable! b)
  (define d (docling-document-of b))
  (define l (layout-of b))
  (when (and d l (string=? (send b document-text #:keep-positions? #t) (layout-text l)))
    (with-write-access b (lambda () (replace-text! b (jdoc->string d) '()))))
  (send b set-read-only! #f)
  (send b local-remove! 'docling-doc)
  (send b local-remove! 'docling-layout)
  (send b local-remove! 'file-note)
  (for ([p (in-range (add1 (send b last-paragraph)))])
    (send b set-paragraph-margins p 0 0 0)
    (send b set-paragraph-alignment p 'left)))

;; The highlighter: styles, margins and alignment from the layout.
(define (docling-highlight! b)
  (define l (layout-of b))
  (when l
    (with-write-access b
      (lambda ()
        (define base-name (send b default-style-name))
        (send b change-style (send (send b get-style-list) find-named-style base-name) 0 'end)
        (for ([s (in-list (layout-spans l))])
          (send b change-style (style-for base-name (caddr s)) (car s) (cadr s)))
        (define g (layout-gutter l))
        ;; one entry per block paragraph; every block ends with a newline, so the editor's last
        ;; paragraph is the empty one after it, which keeps the default margins
        (for ([v (in-vector (layout-paras l))] [p (in-naturals)])
          (define depth (vector-ref v 1))
          (define kind (vector-ref v 2))
          (define left (+ g (* list-indent depth) (if (eq? kind 'comment) comment-indent 0)))
          (send b set-paragraph-margins p left left 0)
          (send b set-paragraph-alignment p (if (eq? kind 'divider) 'center 'left)))))
    (run-hook 'document-restyled b 0 (send b last-position))))

(define (docling-rerender! b)
  (when (docling-document-of b)
    (render! b)
    (docling-highlight! b)))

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

;; Save half: the document's JSON, losslessly (docling/json.rkt); never the rendering.
(define (docling-save b)
  (define d (docling-document-of b))
  (string->bytes/utf-8 (if d (jdoc->string d) (send b document-text))))

;; ---- painting: the label gutter; struck runs go to the shared painter -----------------------

(define (docling-paragraph-label b p)
  (define l (layout-of b))
  (and l (< p (vector-length (layout-paras l))) (vector-ref (vector-ref (layout-paras l) p) 0)))
(define (docling-strike-ranges b) (let ([l (layout-of b)]) (if l (layout-strikes l) '())))

(add-strike-source! (lambda (b from to) (if (docling-document-of b) (docling-strike-ranges b) '())))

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
