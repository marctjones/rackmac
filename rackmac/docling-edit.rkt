#lang racket/base
;; What makes a Docling page editable (docs/DOCLING-MODE-DESIGN.md §3, §4): the document's owner
;; is the text% plus the snips that start each paragraph, and nothing else holds its state.
;;
;;  - An **item-head snip** (`docling-head%`) is the first thing in every paragraph of the page.
;;    It is one position, no text of its own, and carries the block as it was read (its label,
;;    level, marker, layer, depth, and the first run's formatting). It draws the list marker or
;;    checkbox, so those are decoration and not text. Because it is a snip in the text%, changing a
;;    label later is an ordinary edit that ⌘Z undoes.
;;  - A **join snip** (`docling-join%`) stands where Docling's serializers put the space between
;;    the runs of an inline group. It counts as the space " " (it is a source snip, so Find and
;;    Copy read the words with their space) and carries the run that follows it.
;;
;;  - A **break snip** (`docling-break%`) stands for a line break inside an item's text ("\n", which
;;    code blocks, poems and Word's soft returns have): one position that reads as that character, drawn
;;    as ↵, so a paragraph stays one line of the text% and one item.
;;
;; So a paragraph is [head] run-0-text ([join] run-text)* and a run is the text between two of
;; these (a break is part of a run's text). `editor-blocks` reads the text% back into `block`s (docling/model.rkt) for the save half
;; (docling/sync.rkt), and styling reads the same snips, so nothing is kept beside them.
;;
;; Guards (`docling-edit-allowed?`, installed as the Language's `edit-guard`, see buffer.rkt):
;; typing and deleting stay inside the text of a text paragraph; heads, joins, line breaks and
;; every other kind of paragraph (tables, pictures, page lines, comments) cannot be touched until
;; the operations that change them exist.
(require racket/class racket/gui/base racket/list racket/string
         "doc-text.rkt" "docling/model.rkt" "docling/structure.rkt" "docling/floats.rkt" "paste-dispatch.rkt"
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide (struct-out hd) docling-head% docling-join% docling-break% docling-head? docling-join? docling-break?
         paragraph-head paragraph-info paragraph-runs head-glyph marker-text
         editor-blocks editor-entries page-entries docling-edit-allowed? call-rendering rendering?
         docling-shown-in? empty-run single-paragraph-text)

;; kind: 'text, 'table, 'picture, 'other, or 'divider (a page line, which the page shows but the file
;; holds as provenance). block: the block as read, its runs set aside (#f for a divider). label: the gutter's name for it. depth: list nesting. run0:
;; the first run as read (formatting, link, item), or #f when the block had no runs. place: where the
;; tree puts a block the structure commands made or changed (docling/sync.rkt `place`), or #f.
(struct hd (kind block label depth run0 place) #:transparent)

(define empty-run (run "" #f #f #f #f 'baseline #f #f))

;; Writes to the page that are the view's own (rendering, restyling): not the person's edits.
(define rendering? (make-parameter #f))
(define (call-rendering thunk) (parameterize ([rendering? #t]) (thunk)))

;; ---- markers -------------------------------------------------------------------------------

;; A list item's marker as the reader sees it: as stored; an unnumbered item with no marker
;; (Docling's Word reader leaves bullets empty) shows a bullet, which is not in the file.
(define (marker-text b)
  (define m (block-marker b))
  (cond [(and m (not (string=? m ""))) m]
        [(block-enumerated b) "#."]
        [else "•"]))

;; What the head draws before the text.
(define (head-glyph i)
  (define b (hd-block i))
  (cond
    [(not (and b (eq? (hd-kind i) 'text))) ""]
    [(equal? (hd-label i) "list_item") (string-append (marker-text b) " ")]
    [(equal? (hd-label i) "checkbox_selected") "☑ "]
    [(equal? (hd-label i) "checkbox_unselected") "☐ "]
    [else ""]))

;; ---- snips ---------------------------------------------------------------------------------

(define head-snip-class
  (let ([c (make-object snip-class%)])
    (send c set-classname "rackmac:docling-head")
    (send c set-version 1)
    c))
(define join-snip-class
  (let ([c (make-object snip-class%)])
    (send c set-classname "rackmac:docling-join")
    (send c set-version 1)
    c))

(define (style-font snip) (send (send snip get-style) get-font))

(define docling-head%
  (class* snip% (head-snip<%>)
    (init-field info)
    (super-new)
    (send this set-snipclass head-snip-class)
    (send this set-count 1)
    (define/public (get-info) info)
    (define glyph (head-glyph info))
    ;; Space above the paragraph's text (docs/DOCLING-MODE-DESIGN.md §11.2), in pixels, set by the view:
    ;; the head is taller by that much with the same descent, so text% puts the space above the line's
    ;; text. The caret, drawn from the top of the snip it is in, covers the text, not the space.
    (define space-above 0)
    (define/public (get-space-above) space-above)
    (define/public (set-space-above! px)
      (unless (= px space-above)
        (set! space-above px)
        (define admin (send this get-admin))
        (when admin (send admin resized this #t))))
    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
      (define-values (tw th td ta) (send dc get-text-extent (if (string=? glyph "") " " glyph) (style-font this)))
      (when w (set-box! w (if (string=? glyph "") 0 tw)))
      (when h (set-box! h (+ th space-above)))
      (when descent (set-box! descent td))
      (when space (set-box! space 0))
      (when lspace (set-box! lspace 0))
      (when rspace (set-box! rspace 0)))
    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (unless (string=? glyph "")
        (define old-font (send dc get-font))
        (define old-fg (send dc get-text-foreground))
        (send dc set-font (style-font this))
        (send dc set-text-foreground (send (send this get-style) get-foreground))
        (send dc draw-text glyph x (+ y space-above))
        (send dc set-font old-font)
        (send dc set-text-foreground old-fg)))
    (define/override (copy)
      (define c (new docling-head% [info info]))
      (send c set-style (send this get-style))
      (send c set-space-above! space-above)
      c)))

(define docling-join%
  (class* snip% (source-snip<%>)
    (init-field run)                                   ; the run that follows this join
    (super-new)
    (send this set-snipclass join-snip-class)
    (send this set-count 1)
    (define/public (get-run) run)
    (define/override (get-text offset num [flattened? #f])
      (substring " " (min 1 (max 0 offset)) (min 1 (max 0 (+ offset (max 0 num))))))
    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
      (define-values (tw th td ta) (send dc get-text-extent " " (style-font this)))
      (when w (set-box! w tw))
      (when h (set-box! h th))
      (when descent (set-box! descent td))
      (when space (set-box! space 0))
      (when lspace (set-box! lspace 0))
      (when rspace (set-box! rspace 0)))
    (define/override (draw dc x y left top right bottom dx dy draw-caret) (void))
    (define/override (copy)
      (define c (new docling-join% [run run]))
      (send c set-style (send this get-style))
      c)))

(define break-snip-class
  (let ([c (make-object snip-class%)])
    (send c set-classname "rackmac:docling-break")
    (send c set-version 1)
    c))

;; One line-break character of an item's text, as the character it reads as. A source snip: Find and Copy
;; read the character, the caret steps over it whole, and it can be deleted like a character.
(define docling-break%
  (class* snip% (source-snip<%>)
    (init-field [ch #\newline])
    (super-new)
    (send this set-snipclass break-snip-class)
    (send this set-count 1)
    (define/public (get-char) ch)
    (define glyph (if (char=? ch #\return) "␍" "↵"))
    (define/override (get-text offset num [flattened? #f])
      (substring (string ch) (min 1 (max 0 offset)) (min 1 (max 0 (+ offset (max 0 num))))))
    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
      (define-values (tw th td ta) (send dc get-text-extent glyph (style-font this)))
      (when w (set-box! w tw))
      (when h (set-box! h th))
      (when descent (set-box! descent td))
      (when space (set-box! space 0))
      (when lspace (set-box! lspace 0))
      (when rspace (set-box! rspace 0)))
    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (define old-font (send dc get-font))
      (define old-fg (send dc get-text-foreground))
      (send dc set-font (style-font this))
      (send dc set-text-foreground (color-token 'text-disabled))
      (send dc draw-text glyph x y)
      (send dc set-font old-font)
      (send dc set-text-foreground old-fg))
    (define/override (copy)
      (define c (new docling-break% [ch ch]))
      (send c set-style (send this get-style))
      c)))

(define (docling-head? x) (is-a? x docling-head%))
(define (docling-join? x) (is-a? x docling-join%))
(define (docling-break? x) (is-a? x docling-break%))

;; ---- reading the page ----------------------------------------------------------------------

;; The head that starts paragraph `p`, or #f (the empty paragraph after the last line).
(define (paragraph-head b p)
  (define ps (send b paragraph-start-position p))
  (and (< ps (send b last-position))
       (let ([s (send b find-snip ps 'after-or-none)])
         (and s (docling-head? s) s))))

;; What the head of paragraph `p` says about it, or #f.
(define (paragraph-info b p)
  (define h (paragraph-head b p))
  (and h (send h get-info)))

;; The runs of a text paragraph, in order: for each, `(vector run start end)` where run is the
;; run as read (#f for a first run that had none) and [start, end) its text in the editor.
;; #f for a paragraph that is not a text block.
(define (paragraph-runs b p)
  (define head (paragraph-head b p))
  (define ps (send b paragraph-start-position p))
  (define pe (send b paragraph-end-position p))
  (and head (eq? (hd-kind (send head get-info)) 'text)
       (let loop ([s (send head next)] [pos (add1 ps)] [start (add1 ps)]
                  [info (hd-run0 (send head get-info))] [acc '()])
         (cond
           [(or (not s) (>= pos pe)) (reverse (cons (vector info start pe) acc))]
           [(docling-join? s) (loop (send s next) (add1 pos) (add1 pos) (send s get-run)
                                    (cons (vector info start pos) acc))]
           [else (loop (send s next) (+ pos (send s get-count)) start info acc)]))))

;; Whether the page `b` holds is shown as a page (rather than a file that would not parse).
(define (docling-shown-in? b) (and (send b local-ref 'docling-doc #f) #t))

;; The page as entries (docling/structure.rkt), in reading order: for each paragraph that is a block,
;; `(cons p entry)`. A text block has the runs as edited; any other is as read. The entry's place is
;; its head's. The page draws captions with their table or picture (docling/floats.rkt); this puts
;; them back where the document has them, so the save half sees reading order.
(define (page-entries b)
  (define pairs (page-order-entries b))
  (define d (send b local-ref 'docling-doc #f))
  (cond
    [(not d) pairs]
    [else
     (define by-entry (for/hasheq ([x (in-list pairs)]) (values (cdr x) x)))
     (for/list ([e (in-list (float-reading (map cdr pairs) d (base-index d)))]) (hash-ref by-entry e))]))

;; Every block's place in the reading order of the document as loaded, all layers and picture text
;; included (once per document).
(define base-index-cache (make-weak-hasheq))
(define (base-index d)
  (hash-ref! base-index-cache d
             (lambda () (for/hash ([x (in-list (docling-blocks d #:furniture? #t #:invisible? #t #:picture-text? #t))] [k (in-naturals)])
                          (values (block-ref x) k)))))

(define (page-order-entries b)
  (for*/list ([p (in-range (add1 (send b last-paragraph)))]
              [head (in-value (paragraph-head b p))]
              #:when head
              [i (in-value (send head get-info))]
              #:when (hd-block i))
    (cons p
          (entry
           (case (hd-kind i)
             [(text)
              (define parts (paragraph-runs b p))
              (define runs
                (for/list ([part (in-list parts)])
                  (define text (send b get-text (vector-ref part 1) (vector-ref part 2)))
                  (struct-copy run (or (vector-ref part 0) empty-run) [text text])))
              ;; a block that had no runs and still has none
              (struct-copy block (hd-block i)
                           [runs (if (and (not (hd-run0 i)) (null? (cdr runs)) (string=? (run-text (car runs)) ""))
                                     '()
                                     runs)])]
             [else (hd-block i)])
           (hd-place i)))))

(define (editor-entries b) (map cdr (page-entries b)))

;; The blocks the page holds now, as the save half reads them (docling/sync.rkt).
(define (editor-blocks b) (entries-blocks (editor-entries b)))

;; ---- guards --------------------------------------------------------------------------------

(define (text-paragraph? b p)
  (define h (paragraph-head b p))
  (and h (eq? (hd-kind (send h get-info)) 'text)))

;; Nothing but plain text between `s` and `e`: no join, no other snip.
(define (only-text? b s e)
  (or (>= s e)
      (let ([start (box 0)])
        (let loop ([sn (send b find-snip s 'after-or-none start)] [pos (unbox start)])
          (cond
            [(or (not sn) (>= pos e)) #t]
            [(or (is-a? sn string-snip%) (docling-break? sn)) (loop (send sn next) (+ pos (send sn get-count)))]
            [else #f])))))

;; The buffer's `edit-guard` (buffer.rkt): may `kind` ('insert or 'delete) happen at `s` for `l`
;; positions? Only inside the text of a text paragraph, after its head and before its line
;; break, and a deletion only of text. Line breaks themselves are kept out by the Enter command
;; and the paste converter below, which this cannot see.
(define (docling-edit-allowed? b kind s l)
  (cond
    [(rendering?) #t]
    [(not (docling-shown-in? b)) #t]
    [else
     (define p (send b position-paragraph s))
     (define ps (send b paragraph-start-position p))
     (case kind
       [(insert) (and (> s ps) (text-paragraph? b p))]
       [(delete) (and (> s ps) (<= (+ s l) (send b paragraph-end-position p))
                      (text-paragraph? b p) (only-text? b s (+ s l)))]
       [else #t])]))

;; A page is single paragraphs until Enter splits items: pasted text loses its line breaks.
(define (single-paragraph-text s)
  (regexp-replace* #px"[\r\n]+" (string-trim s #px"[\r\n]+") " "))
(define (paste-without-breaks b pos)
  (and (docling-shown-in? b)
       (let ([s (send the-clipboard get-clipboard-string 0)])
         (and (string? s) (single-paragraph-text s)))))
(add-paste-converter! paste-without-breaks #:priority 200)
