#lang racket/base
;; What the Docling tests use to read and drive a page (F5+F5b): the page is the tab's engine document
;; (rackmac/docling-document.rkt), so the caret, typing, undo and the page's text go to it;
;; the tab holds none (a file that did not parse is shown as plain text: its text goes through the seam).
;;   (pg b)                 the page's engine document (set-position, insert, delete, undo, redo, ...)
;;   (page-string b [s e])  the words from s to e, as Copy gives them: a head is no text, a break is its
;;                          character
;;   (page-chars b)         the page one character per position: a head is U+FFFC, a break its
;;                          character
;;   (page-caret b)         the caret's position
;;   (style-at b pos)       how the character at pos is drawn, as an object that answers:
;;                          get-weight, get-style, get-size, get-underlined, get-foreground
(require racket/class racket/draw "../rackmac/ext/docling/docling-edit.rkt"
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of) "../rackmac-text/main.rkt"
         (only-in "../rackmac/ext/docling/docling-document.rkt" page-clean-text)
         (only-in "../rackmac/text-engine/layout.rkt" state-text-styles text-style-runs->vector)
         (only-in "../rackmac/text-engine/view-kinds.rkt" text-style-size text-style-bold? text-style-italic? text-style-color)
         (only-in "../rackmac/text-engine/mark-style.rkt" mark-style? mark-style-underline)
         (only-in "../rackmac/text-engine/document.rkt" engine-view-font engine-document-of)
         (only-in "../rackmac/ui/tokens.rkt" token)
         (only-in "../rackmac/buffer-api.rkt" buffer-substring buffer-length buffer-selection-start))
(provide (all-from-out "../rackmac/ext/docling/docling-edit.rkt") pg page-string page-chars page-caret style-at)

;; the page's document, else the tab's engine document (Show JSON, or a file that did not parse)
(define (pg b) (or (page-document b) (engine-document-of b)))
(define (page-string b [s 0] [e 'eof])
  (if (page-document b) (page-words b s e) (buffer-substring s (if (eq? e 'eof) (buffer-length b) e) b)))   ; Show JSON: its text
(define (page-words b s e)
  (define n (page-length b))
  (define e* (if (eq? e 'eof) n (min e n)))
  (page-clean-text (page-state b) (max 0 (min s e*)) e*))
(define (page-chars b) (page-text b 0 (page-length b)))
(define (page-caret b) (if (page-document b) (send (pg b) get-start-position) (buffer-selection-start b)))

(define look%
  (class object%
    (init-field size bold? italic? underline? color)
    (super-new)
    (define/public (get-weight) (if bold? 'bold 'normal))
    (define/public (get-style) (if italic? 'italic 'normal))
    (define/public (get-size) size)
    (define/public (get-underlined) underline?)
    (define/public (get-foreground) (token (or color 'text)))))

(define (style-at b pos)
  (define s (page-state b))
  (define ts (for/first ([r (in-vector (text-style-runs->vector (state-text-styles s)))]
                         #:when (and (<= (vector-ref r 0) pos) (< pos (vector-ref r 1))))
               (vector-ref r 2)))
  (define under? (for*/or ([p (in-list (state-decorations s))]
                           [d (in-list (decoration-set->list (cdr p)))])
                   (and (eq? (decoration-kind d) 'mark) (mark-style? (decoration-spec d))
                        (eq? (mark-style-underline (decoration-spec d)) 'straight)
                        (<= (decoration-from d) pos) (< pos (decoration-to d)))))
  (new look% [size (* (send (engine-view-font) get-size) (if ts (text-style-size ts) 1.0))]
       [bold? (and ts (text-style-bold? ts))] [italic? (and ts (text-style-italic? ts))]
       [underline? under?] [color (and ts (text-style-color ts))]))

;; ---- the page as the engine's view lays it out ----------------------------------------------------
;;   (page-view b [w])      a headless view of the page (never shown), w px wide; one per (tab, width)
;;   (x-of-pos b pos [w])   the x where the character at pos starts, in that view
;;   (replace-seg-at b pos [w])  the replace box (a table, a picture, a head) drawn for pos: a seg
(require (only-in "../rackmac/text-engine/view.rkt" text-view%)
         (only-in "../rackmac/text-engine/layout.rkt" row-containing row-x-of row-segs seg-kind seg-from seg-to seg-x seg-w seg-font lay-wrap))
(provide page-view x-of-pos replace-seg-at seg-x seg-w seg-from seg-to replace-seg-spec page-wrap-width)
;; the width the page's text wraps at in that view
(define (page-wrap-width b [w 900]) (lay-wrap (send (page-view b w) current-layout)))
;; a replace box is laid out as a 'fold seg whose font field holds its spec (layout.rkt)
(define (replace-seg-spec s) (seg-font s))
(define hidden-frame #f)
(define views (make-weak-hasheq))
(define (page-view b [w 900])
  (unless hidden-frame (set! hidden-frame (new (dynamic-require 'racket/gui/base 'frame%) [label "page-view"])))
  (define per (hash-ref! views b make-hash))
  (hash-ref! per w (lambda ()
                     (new text-view% [parent hidden-frame] [doc (send (pg b) get-shared-doc)] [font (engine-view-font)]
                          [decorated? #t] [fixed-size (cons w 2000)]))))
(define (x-of-pos b pos [w 900])
  (define v (page-view b w))
  (define L (send v current-layout))
  (+ (send v get-x-inset) (row-x-of L (row-containing L pos) pos)))
(define (replace-seg-at b pos [w 900])
  (define L (send (page-view b w) current-layout))
  (for/first ([s (in-list (row-segs (row-containing L pos)))]
              #:when (and (eq? (seg-kind s) 'fold) (<= (seg-from s) pos) (< pos (seg-to s))))
    s))

;; ---- rows: where the view puts the page's lines ----------------------------------------------------
;;   (page-rows b [w])          every row, top to bottom: (vector row y), y its top in px
;;   (row-at b pos [w])         the (vector row y) of the row pos is on
;;   (text-top b pos [w])       the top of the text band of pos's row (below the space above it)
;;   (text-bottom b pos [w])    its bottom
;;   (row-starts b [w])         each row's first position: the page's line breaks
(require (only-in "../rackmac/text-engine/layout.rkt" rows-from row-start row-next row-h row-text-h row-above row-lines))
(provide page-rows row-at text-top text-bottom row-starts row-start row-h row-text-h row-above row-lines)
(define (page-rows b [w 900])
  (define L (send (page-view b w) current-layout))
  (let loop ([rs (rows-from L 0 1000000)] [y 0] [acc '()])
    (if (null? rs) (reverse acc) (loop (cdr rs) (+ y (row-h (car rs))) (cons (vector (car rs) y) acc)))))
(define (row-at b pos [w 900])
  (for/last ([v (in-list (page-rows b w))] #:when (<= (row-start (vector-ref v 0)) pos)) v))
(define (text-top b pos [w 900]) (let ([v (row-at b pos w)]) (+ (vector-ref v 1) (row-above (vector-ref v 0)))))
(define (text-bottom b pos [w 900]) (let ([v (row-at b pos w)]) (+ (text-top b pos w) (row-text-h (vector-ref v 0)))))
(define (row-starts b [w 900]) (for/list ([v (in-list (page-rows b w))]) (row-start (vector-ref v 0))))

;; A helper, not a test: `raco test` and tools/sweep.rkt run this empty submodule instead of the module, so
;; the helper is not instantiated on its own (without tests/isolated-home.rkt, under RACKMAC_TEST).
(module test racket/base)
