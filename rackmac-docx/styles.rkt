#lang racket/base
;; Effective formatting (docs/RICH-DOCUMENTS-DESIGN.md §3.1): what a paragraph and each of its runs
;; look like once the document's defaults, its styles, its numbering and direct formatting are
;; combined -- the input the read view's projection draws (rd-view-read). Only the legal subset's
;; properties are resolved; everything else stays in the model as it was read.
;;
;; Paragraphs: w:docDefaults' w:pPrDefault, then the paragraph style (w:pStyle, or the default
;; paragraph style) with the styles it is based on, root first, then the numbering level's w:pPr
;; (its indents), then the paragraph's own w:pPr; each later layer overrides.
;;
;; Runs: w:rPrDefault, then the paragraph style's chain, then the character style's chain
;; (w:rStyle), then the run's own w:rPr. Toggle properties (bold, italic, caps, small caps,
;; strikethrough, double strikethrough, hidden) follow the specification's rule (ECMA-376
;; §17.7.3): in styles they toggle, in direct formatting they are absolute. Each style's own
;; w:basedOn chain resolves by inheritance first (a based-on style's value, overridden by the
;; style's own), and the paragraph style's and the character style's values then toggle the
;; default: so a bold character style inside a bold heading is not bold. Whether Word toggles
;; within a basedOn chain too is to be checked against Word (§7.2); this follows the reading most
;; implementations take. Table styles' conditional formatting is not applied.
(require racket/list racket/string "xml.rkt" "model.rkt" "numbering.rkt")
(provide (struct-out style) (struct-out styles) (struct-out formatting)
         parse-styles style-display-name paragraph-props run-props ppr->props rpr->props
         docx-formatting paragraph-format run-format toggle-props)

(struct style (id type name based-on default? ppr rpr) #:transparent)
(struct styles (table default-ppr default-rpr default-para) #:transparent)
(struct formatting (styles numbering) #:transparent)    ; numbering: the numbering part's root or #f

(define toggle-props '(bold italic caps small-caps strike dstrike vanish))

(define (val e name) (let ([k (and e (x-kid e name))]) (and k (x-attr k 'w:val))))
(define (int s) (and s (string->number s 10)))
(define (on? e) (and e (not (member (x-attr e 'w:val) '("0" "false" "off")))))

;; ---- properties of one w:pPr / w:rPr ---------------------------------------------------------

(define (ppr->props e)
  (define h (make-hasheq))
  (when e
    (for ([k (in-list (x-elements e))])
      (case (x-name k)
        [(w:pStyle) (hash-set! h 'style (x-attr k 'w:val))]
        [(w:jc) (hash-set! h 'jc (x-attr k 'w:val))]
        [(w:ind)
         (for ([pr (in-list '((left w:left w:start) (right w:right w:end) (first-line w:firstLine) (hanging w:hanging)))])
           (define v (for/or ([a (in-list (cdr pr))]) (int (x-attr k a))))
           (when v (hash-set! h (string->symbol (format "ind-~a" (car pr))) v)))]
        [(w:spacing)
         (for ([pr (in-list '((spacing-before . w:before) (spacing-after . w:after) (line . w:line)))])
           (define v (int (x-attr k (cdr pr))))
           (when v (hash-set! h (car pr) v)))
         (when (x-attr k 'w:lineRule) (hash-set! h 'line-rule (x-attr k 'w:lineRule)))]
        [(w:keepNext) (hash-set! h 'keep-next (on? k))]
        [(w:keepLines) (hash-set! h 'keep-lines (on? k))]
        [(w:pageBreakBefore) (hash-set! h 'page-break-before (on? k))]
        [(w:widowControl) (hash-set! h 'widow-control (on? k))]
        [(w:outlineLvl) (hash-set! h 'outline-level (int (x-attr k 'w:val)))]
        [(w:numPr)
         (define id (val k 'w:numId))
         (define lv (int (val k 'w:ilvl)))
         (when id (hash-set! h 'num-id id))
         (when lv (hash-set! h 'ilvl lv))])))
  h)

(define (rpr->props e)
  (define h (make-hasheq))
  (when e
    (for ([k (in-list (x-elements e))])
      (case (x-name k)
        [(w:rStyle) (hash-set! h 'style (x-attr k 'w:val))]
        [(w:b) (hash-set! h 'bold (on? k))]
        [(w:i) (hash-set! h 'italic (on? k))]
        [(w:caps) (hash-set! h 'caps (on? k))]
        [(w:smallCaps) (hash-set! h 'small-caps (on? k))]
        [(w:strike) (hash-set! h 'strike (on? k))]
        [(w:dstrike) (hash-set! h 'dstrike (on? k))]
        [(w:vanish) (hash-set! h 'vanish (on? k))]
        [(w:u) (hash-set! h 'underline (or (x-attr k 'w:val) "single"))]
        [(w:vertAlign) (hash-set! h 'vert-align (x-attr k 'w:val))]
        [(w:highlight) (hash-set! h 'highlight (x-attr k 'w:val))]
        [(w:color) (hash-set! h 'color (x-attr k 'w:val))]
        [(w:sz) (hash-set! h 'size (int (x-attr k 'w:val)))]
        [(w:rFonts)
         (define name (or (x-attr k 'w:ascii) (x-attr k 'w:hAnsi)))
         (define theme (or (x-attr k 'w:asciiTheme) (x-attr k 'w:hAnsiTheme)))
         (cond [name (hash-set! h 'font name)] [theme (hash-set! h 'font (cons 'theme theme))])])))
  h)

;; ---- styles.xml ------------------------------------------------------------------------------

(define (parse-styles root)
  (define defaults (and root (x-kid root 'w:docDefaults)))
  (define (default-of outer inner) (let ([o (and defaults (x-kid defaults outer))]) (and o (x-kid o inner))))
  (define table
    (for/hash ([e (in-list (if root (x-kids-named root 'w:style) '()))])
      (values (x-attr e 'w:styleId)
              (style (x-attr e 'w:styleId) (x-attr e 'w:type) (val e 'w:name) (val e 'w:basedOn)
                     (on? (let ([d (x-attr e 'w:default)]) (and d (x 'd `((w:val . ,d)) '()))))
                     (x-kid e 'w:pPr) (x-kid e 'w:rPr)))))
  (styles table
          (default-of 'w:pPrDefault 'w:pPr)
          (default-of 'w:rPrDefault 'w:rPr)
          (for/first ([s (in-hash-values table)] #:when (and (equal? (style-type s) "paragraph") (style-default? s))) (style-id s))))

(define (style-display-name sts id)
  (let ([s (and id (hash-ref (styles-table sts) id #f))]) (and s (or (style-name s) (style-id s)))))

;; The style and the styles it is based on, root first (cycles cut).
(define (chain sts id)
  (let loop ([id id] [acc '()] [seen '()])
    (define s (and id (not (member id seen)) (hash-ref (styles-table sts) id #f)))
    (if s (loop (style-based-on s) (cons s acc) (cons id seen)) acc)))

(define (override! dst src) (for ([(k v) (in-hash src)]) (hash-set! dst k v)))

;; A style chain's resolved properties: inheritance, each style overriding the one it is based on.
(define (chain-props sts id get parse)
  (define h (make-hasheq))
  (for ([s (in-list (chain sts id))]) (override! h (parse (get s))))
  h)

;; ---- effective properties --------------------------------------------------------------------

;; -> hasheq; numbering-ppr: (num-id ilvl) -> w:pPr element or #f.
(define (paragraph-props sts ppr #:numbering-ppr [numbering-ppr (lambda (id lv) #f)])
  (define direct (ppr->props ppr))
  (define sid (hash-ref direct 'style (lambda () (styles-default-para sts))))
  (define styled (chain-props sts sid style-ppr ppr->props))
  (define h (ppr->props (styles-default-ppr sts)))
  (override! h styled)
  (define num-id (hash-ref direct 'num-id (lambda () (hash-ref styled 'num-id #f))))
  (define ilvl (hash-ref direct 'ilvl (lambda () (hash-ref styled 'ilvl 0))))
  (when (and num-id (not (equal? num-id "0")))
    (override! h (ppr->props (numbering-ppr num-id ilvl))))
  (override! h direct)
  (when sid (hash-set! h 'style sid))
  h)

;; -> hasheq for a run with properties element `rpr` in a paragraph with properties `ppr`.
(define (run-props sts ppr rpr)
  (define direct (rpr->props rpr))
  (define pdirect (ppr->props ppr))
  (define psid (hash-ref pdirect 'style (lambda () (styles-default-para sts))))
  (define para-style (chain-props sts psid style-rpr rpr->props))
  (define csid (hash-ref direct 'style #f))
  (define char-style (chain-props sts csid style-rpr rpr->props))
  (define h (rpr->props (styles-default-rpr sts)))
  (for ([layer (in-list (list para-style char-style))])
    (for ([(k v) (in-hash layer)])
      (cond
        [(memq k toggle-props) (when v (hash-set! h k (not (hash-ref h k #f))))]
        [(eq? k 'style) (void)]
        [else (hash-set! h k v)])))
  (override! h direct)
  (for ([k (in-list toggle-props)]) (unless (hash-has-key? h k) (hash-set! h k #f)))
  (when csid (hash-set! h 'style csid))
  h)

;; ---- for a document ------------------------------------------------------------------------

(define (docx-formatting d)
  (formatting (parse-styles (part-root d "styles")) (part-root d "numbering")))

(define (paragraph-format f p)
  (paragraph-props (formatting-styles f) (para-ppr p)
                   #:numbering-ppr (lambda (id lv) (level-ppr (formatting-numbering f) id lv))))

(define (run-format f p r) (run-props (formatting-styles f) (para-ppr p) (run-rpr r)))
