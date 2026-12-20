#lang racket/base
;; How a Word document's lines look (docs/RICH-DOCUMENTS-DESIGN.md §4.2, rd-view-read), as plain
;; data the Cocoa view only translates into NSParagraphStyle and text attributes, so every rule
;; here is tested without a window. Units are points (Word stores twips and half-points).
;;
;; A paragraph: alignment, indents, spacing before and after, line height (a multiple, an exact
;; height or a minimum), tab stops, and its numbering label, drawn in the first line's indent and
;; never stored as text. A run: font, size, bold and italic, colour, underline, strikethrough,
;; super- or subscript, caps and small caps, highlight. Revisions are coloured by author, as Word
;; does: an insertion underlined, a deletion struck through, a move doubled in green. Commented
;; text gets a highlight. These are the file's own colours, for white paper; docx-theme.rkt adapts them
;; when the appearance is dark.
(require racket/list racket/string
         (only-in "docx-lib.rkt" para-view-props para-view-label para-view-spans para-view-mark
                  span-start span-end span-props span-status span-author span-kind span-object span-link
                  label-text label-suffix label-unsupported?
                  projection-comments anchored-comment-start anchored-comment-end
                  island-view-what what-label))
(provide paragraph-spec run-spec author-colors comment-ranges island-label
         default-font-size author-palette move-color comment-color)

(define default-font-size 10.0)          ; ECMA-376: w:sz absent means 10 pt
(define (twips->pt t) (/ (exact->inexact t) 20.0))

;; ---- paragraphs ------------------------------------------------------------------------------

;; A hash: 'align ('left 'center 'right 'justified), 'head-indent, 'first-line-indent (both from
;; the left margin), 'tail-indent (from the right), 'before, 'after, 'line ((cons 'multiple x),
;; (cons 'exact pt), (cons 'at-least pt) or #f), 'tabs ((list pt align leader) ...), and 'label:
;; #f or (list text suffix x), the label drawn at x, the first line's indent. With a label, the
;; first line's text starts at the left indent when the paragraph hangs, else after the label (the
;; view measures it).
(define (paragraph-spec pv)
  (define p (para-view-props pv))
  (define left (twips->pt (hash-ref p 'ind-left 0)))
  (define first (cond [(hash-ref p 'ind-hanging #f) => (lambda (h) (- left (twips->pt h)))]
                      [(hash-ref p 'ind-first-line #f) => (lambda (f) (+ left (twips->pt f)))]
                      [else left]))
  (define lbl (para-view-label pv))
  (define label (and lbl (not (string=? (label-text lbl) ""))
                     (list (if (label-unsupported? lbl) "?" (label-text lbl)) (label-suffix lbl) first)))
  (hasheq 'align (case (hash-ref p 'jc #f)
                   [("center") 'center]
                   [("right" "end") 'right]
                   [("both" "distribute" "lowKashida" "mediumKashida" "highKashida" "thaiDistribute") 'justified]
                   [else 'left])
          'head-indent left
          'first-line-indent (if (and label (< first left)) left first)
          'tail-indent (twips->pt (hash-ref p 'ind-right 0))
          'before (twips->pt (hash-ref p 'spacing-before 0))
          'after (twips->pt (hash-ref p 'spacing-after 0))
          'line (let ([l (hash-ref p 'line #f)])
                  (and l (case (hash-ref p 'line-rule "auto")
                           [("exact") (cons 'exact (twips->pt l))]
                           [("atLeast") (cons 'at-least (twips->pt l))]
                           [else (cons 'multiple (/ l 240.0))])))
          'tabs (for/list ([t (in-list (hash-ref p 'tabs '()))] #:when (cadr t) #:unless (equal? (car t) "clear"))
                  (list (twips->pt (cadr t))
                        (case (car t) [("center") 'center] [("right" "end") 'right] [("decimal") 'decimal] [else 'left])
                        (caddr t)))
          'label label))

;; ---- runs ------------------------------------------------------------------------------------

;; Word's revision colours, one per author in order of appearance.
(define author-palette '("C00000" "0055D4" "00845A" "8E44AD" "D35400" "16A085" "B03060" "5D6D7E"))
(define move-color "00845A")
(define comment-color "FFF2A8")

;; author -> colour, each author in the order their first revision appears in the spans.
(define (author-colors spans)
  (for/fold ([h (hash)]) ([s (in-list spans)])
    (define a (span-author s))
    (if (and a (not (eq? (span-status s) 'normal)) (not (hash-has-key? h a)))
        (hash-set h a (list-ref author-palette (modulo (hash-count h) (length author-palette))))
        h)))

;; A hash for one span: 'font, 'size, 'bold, 'italic, 'color ("RRGGBB"), 'underline (#f 'single
;; 'double), 'underline-color, 'strike (#f 'single 'double), 'strike-color, 'baseline (#f 'super
;; 'sub), 'caps, 'small-caps, 'background, 'object (a placeholder's label, drawn with the run),
;; 'link. colors: author -> colour.
(define (run-spec s colors)
  (define p (span-props s))
  (define status (span-status s))
  (define rev-color (case status
                      [(ins del) (hash-ref colors (span-author s) (car author-palette))]
                      [(moveFrom moveTo) move-color]
                      [else #f]))
  (define u (hash-ref p 'underline #f))
  (define own-underline (and u (not (member u '("none" "0"))) (if (member u '("double" "thick")) 'double 'single)))
  (define own-strike (cond [(hash-ref p 'dstrike #f) 'double] [(hash-ref p 'strike #f) 'single] [else #f]))
  (define color (let ([c (hash-ref p 'color #f)]) (and c (not (equal? c "auto")) c)))
  (hasheq 'font (let ([f (hash-ref p 'font #f)]) (and (string? f) f))
          'size (let ([z (hash-ref p 'size #f)]) (if z (/ z 2.0) default-font-size))
          'bold (and (hash-ref p 'bold #f) #t)
          'italic (and (hash-ref p 'italic #f) #t)
          'color (or rev-color color "000000")
          'underline (case status [(ins) 'single] [(moveTo) 'double] [else own-underline])
          'underline-color (and (memq status '(ins moveTo)) rev-color)
          'strike (case status [(del) 'single] [(moveFrom) 'double] [else own-strike])
          'strike-color (and (memq status '(del moveFrom)) rev-color)
          'baseline (case (hash-ref p 'vert-align #f) [("superscript") 'super] [("subscript") 'sub] [else #f])
          'caps (and (hash-ref p 'caps #f) #t)
          'small-caps (and (hash-ref p 'small-caps #f) #t)
          'background (highlight-color (hash-ref p 'highlight #f) (hash-ref p 'shading #f))
          'object (let ([o (span-object s)]) (and o (what-label (car o))))
          'link (span-link s)))

;; w:highlight names Word's sixteen colours; shading is already a hex fill.
(define highlights
  (hash "yellow" "FFFF00" "green" "00FF00" "cyan" "00FFFF" "magenta" "FF00FF" "blue" "0000FF" "red" "FF0000"
        "darkBlue" "000080" "darkCyan" "008080" "darkGreen" "008000" "darkMagenta" "800080" "darkRed" "800000"
        "darkYellow" "808000" "darkGray" "808080" "lightGray" "C0C0C0" "black" "000000" "white" "FFFFFF"))
(define (highlight-color h shading) (or (and h (hash-ref highlights h #f)) shading))

;; ---- comments and islands --------------------------------------------------------------------

;; The commented ranges, as positions, through doc's locator->position (an object with that method).
(define (comment-ranges proj locator->position)
  (for*/list ([c (in-list (projection-comments proj))]
              [s (in-value (and (anchored-comment-start c) (locator->position (anchored-comment-start c))))]
              [e (in-value (and (anchored-comment-end c) (locator->position (anchored-comment-end c))))]
              #:when (and s e (< s e)))
    (cons s e)))

;; What an island shows when it has no text of its own: "[Chart]".
(define (island-label iv) (format "[~a]" (what-label (car (island-view-what iv)))))
