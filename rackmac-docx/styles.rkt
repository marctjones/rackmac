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
;; implementations take. What a table style says of only some of the cells, such as the first row, is applied where the caller names
;; those parts of the table (table-looks.rkt works out which a cell is in).
;;
;; Theme fonts and colours (w:asciiTheme="minorHAnsi", w:themeColor="accent1") resolve through the
;; theme part and settings.xml's colour mapping; tints and shades are not applied. Tab stops merge
;; across the layers, each layer adding stops or clearing inherited ones (w:val="clear").
(require racket/list racket/string "xml.rkt" "model.rkt" "numbering.rkt")
(provide (struct-out style) (struct-out styles) (struct-out formatting)
         parse-styles style-display-name style-chain table-style-parts paragraph-props run-props ppr->props rpr->props
         shading docx-formatting paragraph-format run-format toggle-props (struct-out theme) parse-theme)

;; element: the w:style itself, for what only a table style has.
(struct style (id type name based-on default? ppr rpr element) #:transparent)
(struct styles (table default-ppr default-rpr default-para) #:transparent)
;; numbering: the numbering part's root or #f; theme: a theme or #f.
(struct formatting (styles numbering theme) #:transparent)
;; fonts: hash 'major / 'minor -> typeface; colors: hash scheme name ("accent1", "dark1"...) -> hex;
;; mapping: hash w:themeColor name ("text1", "background1", "accent1"...) -> scheme name.
(struct theme (fonts colors mapping) #:transparent)

(define toggle-props '(bold italic bold-cs italic-cs caps small-caps strike dstrike vanish))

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
         ;; automatic space, which goes before the number beside it. One that says only the number has no automatic space, whatever its style says
         (for ([pr (in-list '((spacing-before-auto w:before w:beforeAutospacing) (spacing-after-auto w:after w:afterAutospacing)))])
           (define auto (x-attr k (third pr)))
           (when (or auto (x-attr k (second pr))) (hash-set! h (first pr) (and auto (not (member auto '("0" "false" "off")))))))
         (when (x-attr k 'w:lineRule) (hash-set! h 'line-rule (x-attr k 'w:lineRule)))]
        [(w:contextualSpacing) (hash-set! h 'contextual-spacing (on? k))]
        [(w:keepNext) (hash-set! h 'keep-next (on? k))]
        [(w:keepLines) (hash-set! h 'keep-lines (on? k))]
        [(w:pageBreakBefore) (hash-set! h 'page-break-before (on? k))]
        [(w:widowControl) (hash-set! h 'widow-control (on? k))]
        [(w:outlineLvl) (hash-set! h 'outline-level (int (x-attr k 'w:val)))]
        [(w:tabs)
         (hash-set! h 'tabs (for/list ([t (in-list (x-kids-named k 'w:tab))])
                              (list (x-attr t 'w:val) (int (x-attr t 'w:pos)) (x-attr t 'w:leader))))]
        [(w:pBdr)
         (hash-set! h 'borders (for/hasheq ([b (in-list (x-elements k))] #:unless (member (x-attr b 'w:val) '("nil" "none")))
                                 (values (string->symbol (substring (symbol->string (x-name b)) 2))
                                         (list (x-attr b 'w:val) (int (x-attr b 'w:sz)) (x-attr b 'w:color)))))]
        [(w:shd) (let ([f (shading k)]) (when f (hash-set! h 'shading f)))]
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
        [(w:bCs) (hash-set! h 'bold-cs (on? k))]
        [(w:iCs) (hash-set! h 'italic-cs (on? k))]
        [(w:szCs) (hash-set! h 'size-cs (int (x-attr k 'w:val)))]
        [(w:rtl w:cs) (hash-set! h (if (eq? (x-name k) 'w:rtl) 'rtl 'cs) (on? k))]
        [(w:caps) (hash-set! h 'caps (on? k))]
        [(w:smallCaps) (hash-set! h 'small-caps (on? k))]
        [(w:strike) (hash-set! h 'strike (on? k))]
        [(w:dstrike) (hash-set! h 'dstrike (on? k))]
        [(w:vanish) (hash-set! h 'vanish (on? k))]
        [(w:u) (hash-set! h 'underline (or (x-attr k 'w:val) "single"))]
        [(w:vertAlign) (hash-set! h 'vert-align (x-attr k 'w:val))]
        [(w:highlight) (hash-set! h 'highlight (x-attr k 'w:val))]
        [(w:color)
         (hash-set! h 'color (x-attr k 'w:val))
         (when (x-attr k 'w:themeColor) (hash-set! h 'theme-color (x-attr k 'w:themeColor)))]
        [(w:shd) (let ([f (shading k)]) (when f (hash-set! h 'shading f)))]
        [(w:sz) (hash-set! h 'size (int (x-attr k 'w:val)))]
        [(w:lang) (when (x-attr k 'w:val) (hash-set! h 'language (x-attr k 'w:val)))]
        [(w:noProof) (hash-set! h 'no-proof (on? k))]
        [(w:rFonts)
         (define name (or (x-attr k 'w:ascii) (x-attr k 'w:hAnsi)))
         (define theme (or (x-attr k 'w:asciiTheme) (x-attr k 'w:hAnsiTheme)))
         (when (x-attr k 'w:cs) (hash-set! h 'font-cs (x-attr k 'w:cs)))
         (cond [name (hash-set! h 'font name)] [theme (hash-set! h 'font (cons 'theme theme))])])))
  h)

;; The colour a w:shd paints: its fill, or for a solid pattern its colour; #f for none or auto.
(define (shading k)
  (define fill (if (equal? (x-attr k 'w:val) "solid") (x-attr k 'w:color) (x-attr k 'w:fill)))
  (and fill (not (member fill '("auto" ""))) fill))

;; Tab stops: a later layer's stop replaces one at the same position; "clear" removes it.
(define (merge-tabs old new)
  (define kept (for/fold ([acc old]) ([t (in-list new)])
                 (define others (filter (lambda (o) (not (equal? (cadr o) (cadr t)))) acc))
                 (if (equal? (car t) "clear") others (cons t others))))
  (sort kept < #:key (lambda (t) (or (cadr t) 0))))

;; ---- styles.xml ------------------------------------------------------------------------------

(define (parse-styles root)
  (define defaults (and root (x-kid root 'w:docDefaults)))
  (define (default-of outer inner) (let ([o (and defaults (x-kid defaults outer))]) (and o (x-kid o inner))))
  (define table
    (for/hash ([e (in-list (if root (x-kids-named root 'w:style) '()))])
      (values (x-attr e 'w:styleId)
              (style (x-attr e 'w:styleId) (x-attr e 'w:type) (val e 'w:name) (val e 'w:basedOn)
                     (on? (let ([d (x-attr e 'w:default)]) (and d (x 'd `((w:val . ,d)) '()))))
                     (x-kid e 'w:pPr) (x-kid e 'w:rPr) e))))
  (styles table
          (default-of 'w:pPrDefault 'w:pPr)
          (default-of 'w:rPrDefault 'w:rPr)
          (for/first ([s (in-hash-values table)] #:when (and (equal? (style-type s) "paragraph") (style-default? s))) (style-id s))))

(define (style-display-name sts id)
  (let ([s (and id (hash-ref (styles-table sts) id #f))]) (and s (or (style-name s) (style-id s)))))

;; The style and the styles it is based on, root first (cycles cut).
(define (style-chain sts id)
  (let loop ([id id] [acc '()] [seen '()])
    (define s (and id (not (member id seen)) (hash-ref (styles-table sts) id #f)))
    (if s (loop (style-based-on s) (cons s acc) (cons id seen)) acc)))

(define (override! dst src)
  (for ([(k v) (in-hash src)])
    (if (eq? k 'tabs)
        (hash-set! dst 'tabs (merge-tabs (hash-ref dst 'tabs '()) v))
        (hash-set! dst k v))))

;; A style chain's resolved properties: inheritance, each style overriding the one it is based on.
(define (chain-props sts id get parse)
  (define h (make-hasheq))
  (for ([s (in-list (style-chain sts id))]) (override! h (parse (get s))))
  h)

;; What a table style and those it is based on say, in the order in which it counts: elements that have a w:pPr, a w:rPr and what else there is, first the styles
;; themselves and then what they say of these parts of a table, such as "firstRow".
(define (table-style-parts sts id parts)
  (define its (map style-element (style-chain sts id)))
  (append its (for*/list ([part (in-list parts)] [e (in-list its)] [k (in-list (x-kids-named e 'w:tblStylePr))] #:when (equal? (x-attr k 'w:type) part)) k)))
;; table-style: #f, the id of a style, or that and the parts of the table that the place is in, as one list.
(define (override-by-table! h sts table-style name parse)
  (when table-style
    (define-values (id parts) (if (pair? table-style) (values (car table-style) (cdr table-style)) (values table-style '())))
    (for ([e (in-list (table-style-parts sts id parts))]) (override! h (parse (x-kid e name))))))

;; ---- effective properties --------------------------------------------------------------------

;; -> hasheq; numbering-ppr: (num-id ilvl) -> w:pPr element or #f. table-style: of the table the paragraph is in, which goes between
;; the defaults and the paragraph's style, as above.
(define (paragraph-props sts ppr #:numbering-ppr [numbering-ppr (lambda (id lv) #f)] #:table-style [table-style #f])
  (define direct (ppr->props ppr))
  (define sid (hash-ref direct 'style (lambda () (styles-default-para sts))))
  (define styled (chain-props sts sid style-ppr ppr->props))
  (define h (ppr->props (styles-default-ppr sts)))
  (override-by-table! h sts table-style 'w:pPr ppr->props)
  (override! h styled)
  (define num-id (hash-ref direct 'num-id (lambda () (hash-ref styled 'num-id #f))))
  (define ilvl (hash-ref direct 'ilvl (lambda () (hash-ref styled 'ilvl 0))))
  (when (and num-id (not (equal? num-id "0")))
    (override! h (ppr->props (numbering-ppr num-id ilvl))))
  (override! h direct)
  (when sid (hash-set! h 'style sid))
  h)

;; -> hasheq for a run with properties element `rpr` in a paragraph with properties `ppr`.
(define (run-props sts ppr rpr #:table-style [table-style #f])
  (define direct (rpr->props rpr))
  (define pdirect (ppr->props ppr))
  (define psid (hash-ref pdirect 'style (lambda () (styles-default-para sts))))
  (define para-style (chain-props sts psid style-rpr rpr->props))
  (define csid (hash-ref direct 'style #f))
  (define char-style (chain-props sts csid style-rpr rpr->props))
  (define h (rpr->props (styles-default-rpr sts)))
  (override-by-table! h sts table-style 'w:rPr rpr->props)
  (for ([layer (in-list (list para-style char-style))])
    (for ([(k v) (in-hash layer)])
      (cond
        [(memq k toggle-props) (when v (hash-set! h k (not (hash-ref h k #f))))]
        [(eq? k 'style) (void)]
        [else (hash-set! h k v)])))
  (override! h direct)
  (for ([k (in-list toggle-props)]) (unless (hash-has-key? h k) (hash-set! h k #f)))
  (when csid (hash-set! h 'style csid))
  (with-complex-script h))
;; Letters that run from the right, and others that Word calls complex, have a boldness, slant, size and font of their own.
(define (with-complex-script h)
  (when (or (hash-ref h 'rtl #f) (hash-ref h 'cs #f))
    (hash-set! h 'bold (hash-ref h 'bold-cs))
    (hash-set! h 'italic (hash-ref h 'italic-cs))
    (hash-set! h 'size (hash-ref h 'size-cs #f))
    (when (hash-ref h 'font-cs #f) (hash-set! h 'font (hash-ref h 'font-cs))))
  h)

;; ---- the theme -----------------------------------------------------------------------------

(define (local e) (let* ([s (symbol->string (x-name e))] [m (regexp-match #rx"[^:]*$" s)]) (car m)))
(define (kids-local e name) (filter (lambda (k) (equal? (local k) name)) (x-elements e)))
(define (find-local e path)
  (for/fold ([e e]) ([name (in-list path)]) (and e (let ([ks (kids-local e name)]) (and (pair? ks) (car ks))))))

(define (parse-theme root settings-root)
  (define scheme (find-local root '("themeElements" "clrScheme")))
  (define colors
    (for/hash ([c (in-list (if scheme (x-elements scheme) '()))])
      (define v (for/first ([k (in-list (x-elements c))]) k))
      (values (local c) (and v (or (x-attr v 'val) (x-attr v 'lastClr))))))
  (define fonts
    (for/hasheq ([which '(major minor)])
      (define latin (find-local root (list "themeElements" "fontScheme" (format "~aFont" which) "latin")))
      (values which (and latin (x-attr latin 'typeface)))))
  (define m (and settings-root (x-kid settings-root 'w:clrSchemeMapping)))
  (define defaults '(("background1" . "light1") ("text1" . "dark1") ("background2" . "light2") ("text2" . "dark2")))
  (define mapping
    (for/hash ([pr (in-list '(("background1" . w:bg1) ("text1" . w:t1) ("background2" . w:bg2) ("text2" . w:t2)))])
      (values (car pr) (or (and m (x-attr m (cdr pr))) (cdr (assoc (car pr) defaults))))))
  (theme fonts colors mapping))

(define (theme-font th name)
  (and th (let ([m (regexp-match #rx"^(major|minor)" name)])
            (and m (hash-ref (theme-fonts th) (string->symbol (cadr m)) #f)))))
;; w:themeColor and the settings' mapping say "dark1", "light2", "hyperlink"; the theme part's
;; elements are a:dk1, a:lt2, a:hlink.
(define scheme-element '(("dark1" . "dk1") ("light1" . "lt1") ("dark2" . "dk2") ("light2" . "lt2")
                         ("hyperlink" . "hlink") ("followedHyperlink" . "folHlink")))
(define (theme-color th name)
  (define mapped (if th (hash-ref (theme-mapping th) name name) name))
  (define element (cond [(assoc mapped scheme-element) => cdr] [else mapped]))
  (and th (hash-ref (theme-colors th) element #f)))

;; ---- for a document ------------------------------------------------------------------------

(define (docx-formatting d)
  (define th (part-root d "theme"))
  (formatting (parse-styles (part-root d "styles")) (part-root d "numbering")
              (and th (parse-theme th (part-root d "settings")))))

(define (paragraph-format f p #:table-style [table-style #f])
  (paragraph-props (formatting-styles f) (para-ppr p) #:table-style table-style
                   #:numbering-ppr (lambda (id lv) (level-ppr (formatting-numbering f) id lv))))

(define (run-format f p r #:table-style [table-style #f])
  (define h (run-props (formatting-styles f) (para-ppr p) (run-rpr r) #:table-style table-style))
  (define th (formatting-theme f))
  (define fnt (hash-ref h 'font #f))
  (when (and (pair? fnt) (eq? (car fnt) 'theme))
    (define name (theme-font th (cdr fnt)))
    (when name (hash-set! h 'font name) (hash-set! h 'font-theme (cdr fnt))))
  (define tc (hash-ref h 'theme-color #f))
  (when tc (let ([c (theme-color th tc)]) (when c (hash-set! h 'color c))))
  h)
