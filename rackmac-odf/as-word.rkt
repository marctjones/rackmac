#lang racket/base
;; An OpenDocument text, .odt, as a .docx document that is only ever in memory, so that Rackmac's one editor of documents shows and changes both
;; (docs/OPEN-DOCUMENT.md, section 5). from-word.rkt puts what was changed back into the file.
;;
;; The .docx document says of all that is in it which element of content.xml it was, by its number there, in names that no .docx document has:
;;   odf:n         an attribute of paragraphs, tables, rows, cells, links, fields, notes, pictures, comments and marks
;;   odf:item      on what stands in a list's item: the number of the item. An attribute; and an element of w:pPr, of the paragraph that has the item's label
;;   odf:within    the same element of w:pPr, of a paragraph in an item that has no label
;;   odf:style     an element of w:pPr and of w:rPr: the paragraph's style, and those of the spans round a run, the outermost first
;;   odf:edge      of a section: "start" or "end", on a mark between blocks
;;   odf:box       on what is in a text box, which stands after the paragraph that the box is in: the number of the box
;;   odf:list      of a w:num: the number of the outermost list; and odf:start: the number that its first item was given
;; Editing leaves these alone, as it does all that it does not know. A paragraph that is made of another takes them along, so a paragraph is the element itself only
;; when its w14:paraId says the same number. What has no place in a .docx document, such as a reference mark, is a w:proofErr with the number, which shows nothing.
;; The file itself is in the .docx document too.
(require racket/contract/base racket/list racket/string "../rackmac-docx/made-of.rkt" "../rackmac-docx/office-file.rkt" (only-in "../rackmac-docx/package.rkt" pkg? package->bytes) "../rackmac-docx/xml.rkt" (only-in "../rackmac-svg/main.rkt" drawing-ending)
         "lists.rkt" "package.rkt" "styles.rkt")
(provide
 (contract-out
  [odt->word (-> bytes? bytes?)]                                   ; or exn:fail:user
  ;; for from-word.rkt
  [odt->package (-> bytes? pkg?)]                                  ; the same document, not zipped
  [struct masters ([first (or/c #f x?)] [next (or/c #f x?)] [only? boolean?])]
  [masters-of (-> x? styles? masters?)]                            ; root of content.xml
  [struct file-story ([kind (or/c 'header 'footer)] [type (or/c 'default 'first 'even)] [element x?] [master x?] [borrowed? boolean?])]
  [stories-of (-> masters? (listof file-story?))]
  [story-part-name (-> file-story? exact-positive-integer? string?)]
  [story-names (listof (cons/c symbol? (cons/c symbol? symbol?)))]    ; an element's name -> its kind and its type
  [story-root (-> x? (or/c #f x?) x?)]                             ; and the outermost element of styles.xml
  [story-locked? (-> x? boolean?)]
  [layout-of (-> (or/c #f x?) (or/c #f x?) (or/c #f x?))]
  [story-height (-> (or/c #f x?) (or/c #f x?) boolean? real?)]
  [page-of (-> (or/c #f x?) (or/c #f x?) x?)]
  [tab-stops (-> styles? (or/c #f string?) list?)]
  [tab-order (-> list? list?)]
  [numbered (-> x? (values (vectorof x?) hash?))]                  ; the elements by their numbers, and the numbers by element
  [paragraph-id (-> exact-nonnegative-integer? string?)]
  [span-properties (-> styles? (or/c #f string?) (listof string?) list?)]   ; what w:rPr says for a paragraph's style and those of the spans
  [own-paragraph-properties (-> styles? (or/c #f string?) list?)]           ; what w:pPr says for a paragraph's style, but for the common style that it comes from
  [common-style (-> styles? (or/c #f string?) (or/c #f string?))]           ; the first style in its chain that has a name for people
  [page-before? (-> styles? (or/c #f string?) boolean?)]
  [letters->properties (-> styles? x? hash? list?)]
  [paragraph->properties (-> x? list?)]))

(define odf-space "urn:rackmac:odf")
(define w-space "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define most-picture-bytes (* 256 1024 1024))        ; of all pictures of a file together
(define largest-picture (* 64 1024 1024))
(define max-columns 200)
(define most-characters 20000000)
(define most-paragraphs 1000000)

;; ---- numbers ----------------------------------------------------------------------------------------

(define (numbered root)
  (define numbers (make-hasheq))
  (define all
    (let loop ([e root] [all '()])
      (hash-set! numbers e (hash-count numbers))
      (for/fold ([all (cons e all)]) ([k (in-list (x-kids e))] #:when (x? k)) (loop k all))))
  (values (list->vector (reverse all)) numbers))
(define (digits n) (number->string n))
(define (paragraph-id n) (let ([s (string-upcase (number->string (add1 n) 16))]) (string-append (make-string (- 8 (string-length s)) #\0) s)))

;; ---- styles -----------------------------------------------------------------------------------------

(define (twips p) (digits (inexact->exact (round (* 20 p)))))
(define (item name value) (x name (list (cons 'w:val value)) '()))
(define (on-off name v) (and v (item name (if (eq? v 'on) "1" "0"))))

(define (automatic? st e) (not (common? st e)))
(define (common? st e)
  (define all (element (styles-root st) 'office:styles))
  (and all (memq e (x-kids all)) #t))
(define (common-style st name) (for/first ([e (in-list (style-chain st "paragraph" name))] #:when (common? st e)) (x-attr e 'style:name)))
;; The styles of a chain that are the paragraph's own, the farthest first.
(define (own-styles st name) (reverse (takef (style-chain st "paragraph" name) (lambda (e) (automatic? st e)))))
(define (page-before? st name)
  (define chain (style-chain st "paragraph" name))
  (or (equal? (said (style-look st "paragraph" name) 'style:paragraph-properties 'fo:break-before) "page")
      (let ([m (and (pair? chain) (x-attr (first chain) 'style:master-page-name))]) (and m (not (string=? m ""))))))

;; What one style says of letters, as elements of w:rPr. look: what it comes to with those before it, for a size that is a part of another.
(define (letters->properties st e look)
  (define p (element e 'style:text-properties))
  (define (its name) (and p (x-attr p name)))
  (define (drawn name) (let ([v (its name)]) (and v (if (string=? v "none") 'off 'on))))
  (define (one-of v all) (and v (if (member v all) 'on 'off)))
  (define font (and (or (its 'style:font-name) (its 'fo:font-family)) (font-of st look)))
  (define size (and (its 'fo:font-size) (points (said look 'style:text-properties 'fo:font-size))))
  (define position (its 'style:text-position))
  (define fill (its 'fo:background-color))
  (define strike (let ([a (drawn 'style:text-line-through-style)] [b (drawn 'style:text-line-through-type)]) (if (or (eq? a 'on) (eq? b 'on)) 'on (or a b))))
  (filter values
          (list (and font (x 'w:rFonts (list (cons 'w:ascii font) (cons 'w:hAnsi font) (cons 'w:cs font)) '()))
                (on-off 'w:b (one-of (its 'fo:font-weight) '("bold" "600" "700" "800" "900")))
                (on-off 'w:i (one-of (its 'fo:font-style) '("italic" "oblique")))
                (on-off 'w:caps (one-of (its 'fo:text-transform) '("uppercase")))
                (on-off 'w:smallCaps (one-of (its 'fo:font-variant) '("small-caps")))
                (on-off 'w:strike strike)
                (on-off 'w:vanish (one-of (its 'text:display) '("none")))
                (cond [(equal? (its 'style:use-window-font-color) "true") (item 'w:color "auto")]
                      [(color-of (its 'fo:color)) => (lambda (c) (item 'w:color (string-upcase (substring c 1))))]
                      [else #f])
                (and size (positive? size) (item 'w:sz (digits (max 1 (inexact->exact (round (* 2 size)))))))
                (let ([v (drawn 'style:text-underline-style)]) (and v (item 'w:u (if (eq? v 'on) "single" "none"))))
                (and fill (x 'w:shd (list '(w:val . "clear") '(w:color . "auto") (cons 'w:fill (cond [(color-of fill) => (lambda (c) (string-upcase (substring c 1)))] [else "auto"]))) '()))
                (and position
                     (item 'w:vertAlign (cond [(regexp-match? #px"^\\s*(super|0*[1-9][0-9.]*%)" position) "superscript"] [(regexp-match? #px"^\\s*(sub|-)" position) "subscript"] [else "baseline"])))
                (let ([tag (language-tag p look)]) (and tag (item 'w:lang tag))))))
;; The language that a style's own style:text-properties names, as "de-CH"; "zxx" for text whose spelling is not to be checked; or #f for none. look: what the style comes to, for one that
;; says a country alone.
(define (language-tag p look)
  (define (its name) (let ([v (and p (x-attr p name))]) (and v (not (member v '("" "none"))) v)))
  (define said (and p (x-attr p 'fo:language)))
  (cond
    [(its 'style:rfc-language-tag) => values]
    [(member said '("none" "zxx")) "zxx"]
    [(or (its 'fo:language) (and (its 'fo:country) (not said) (not (equal? (said* look) "zxx")) (said* look)))
     => (lambda (language) (string-join (filter values (list language (its 'fo:script) (its 'fo:country))) "-"))]
    [else #f]))
(define (said* look) (let ([v (said look 'style:text-properties 'fo:language)]) (and v (not (member v '("" "none"))) v)))
(define letters-order '(w:rFonts w:b w:i w:caps w:smallCaps w:strike w:vanish w:color w:sz w:u w:shd w:vertAlign w:lang))
(define (put-over all new) (for/fold ([all all]) ([e (in-list new)]) (hash-set all (x-name e) e)))

(define (span-properties st style spans)
  (define-values (all _look)
    (for*/fold ([all (hasheq)] [look (style-look st "paragraph" (common-style st style))]) ([group (in-list (cons (own-styles st style) (map (lambda (s) (reverse (style-chain st "text" s))) spans)))]
                                                                                             [e (in-list group)])
      (define now (look-with look e))
      (values (put-over all (letters->properties st e now)) now)))
  (for*/list ([name (in-list letters-order)] [e (in-value (hash-ref all name #f))] #:when e) e))

;; A line at one side, as border-of gives it, as the element that a w:pBdr or a w:tcBorders has for it; #f for none.
(define (line-element side b)
  (and b
       (x (string->symbol (format "w:~a" side))
          (list (cons 'w:val (if (eq? (second b) 'double) "double" "single")) (cons 'w:sz (digits (max 2 (inexact->exact (round (* 8 (first b)))))))
                '(w:space . "0") (cons 'w:color (string-upcase (substring (third b) 1))))
          '())))
;; The line of a cell. Here the width of a double one is that of both with the gap between them, and Word's is of one of the three.
(define (cell-line-element side b)
  (define kind (and b (case (second b) [(double) 'double] [(dotted) 'dotted] [(dashed fine-dashed dash-dot dash-dot-dot) 'dashed] [else #f])))
  (define its (line-element side (if (eq? kind 'double) (cons (/ (first b) 3) (rest b)) b)))
  (if kind (struct-copy x its [attrs (cons (cons 'w:val (symbol->string kind)) (filter (lambda (a) (not (eq? (car a) 'w:val))) (x-attrs its)))]) its))
;; The lines round a cell and the margins in it, as elements of w:tcPr. A side without a line says nothing, as the cell beside it can have one there.
(define (cell-lines look)
  (define (its name) (said look 'style:table-cell-properties name))
  (define (at name side) (or (its (string->symbol (format "~a-~a" name side))) (its name)))
  (define sides '(top left bottom right))
  (define lines (filter values (for/list ([side (in-list sides)]) (cell-line-element side (border-of (at 'fo:border side))))))
  (define margins (for/list ([side (in-list sides)]) (x (string->symbol (format "w:~a" side)) (list (cons 'w:w (twips (max 0 (or (points (at 'fo:padding side)) 0)))) '(w:type . "dxa")) '())))
  (define place (case (string->symbol (or (its 'style:vertical-align) "")) [(middle) "center"] [(bottom) "bottom"] [else #f]))
  (append (if (null? lines) '() (list (x 'w:tcBorders '() lines))) (list (x 'w:tcMar '() margins)) (if place (list (item 'w:vAlign place)) '())))

;; What one style says of a paragraph, as elements of w:pPr.
(define (paragraph->properties e)
  (define p (element e 'style:paragraph-properties))
  (define (its name) (and p (x-attr p name)))
  (define (length name) (or (points (its name)) (points (its 'fo:margin))))
  (define (sides name) (for/list ([side (in-list '(top left bottom right))]) (cons side (border-of (or (its (string->symbol (format "~a-~a" name side))) (its name))))))
  (define (attributes . pairs) (filter cdr pairs))
  (define ind
    (attributes (cons 'w:left (let ([v (length 'fo:margin-left)]) (and v (twips v)))) (cons 'w:right (let ([v (length 'fo:margin-right)]) (and v (twips v))))
                (cons 'w:hanging (let ([v (points (its 'fo:text-indent))]) (and v (twips (- v)))))))
  (define line (its 'fo:line-height))
  (define-values (line-value rule)
    (cond [(and line (part-of-one line)) => (lambda (part) (values (digits (inexact->exact (round (* 240 part)))) "auto"))]
          [(and line (points line)) => (lambda (v) (if (positive? v) (values (twips v) "exact") (values #f #f)))]
          [(points (its 'style:line-height-at-least)) => (lambda (v) (if (positive? v) (values (twips v) "atLeast") (values #f #f)))]
          [else (values #f #f)]))
  (define spacing
    (attributes (cons 'w:before (let ([v (length 'fo:margin-top)]) (and v (twips v)))) (cons 'w:after (let ([v (length 'fo:margin-bottom)]) (and v (twips v))))
                (cons 'w:line line-value) (cons 'w:lineRule rule)))
  (define border? (and p (for/or ([a (in-list (x-attrs p))]) (regexp-match? #rx"^fo:border" (symbol->string (car a))))))
  (define fill (its 'fo:background-color))
  (filter values
          (list (and border?
                     (x 'w:pBdr '()
                        (for/list ([s (in-list (sides 'fo:border))])
                          (or (line-element (car s) (cdr s)) (x (string->symbol (format "w:~a" (car s))) '((w:val . "nil")) '())))))
                (and fill (x 'w:shd (list '(w:val . "clear") '(w:color . "auto") (cons 'w:fill (cond [(color-of fill) => (lambda (c) (string-upcase (substring c 1)))] [else "auto"]))) '()))
                (and (pair? spacing) (x 'w:spacing spacing '()))
                (and (pair? ind) (x 'w:ind ind '()))
                (on-off 'w:contextualSpacing (let ([v (its 'style:contextual-spacing)]) (and v (if (string=? v "true") 'on 'off))))
                (let ([v (its 'fo:text-align)]) (and v (item 'w:jc (case v [("center") "center"] [("end" "right") "right"] [("justify") "both"] [else "left"])))))))
(define paragraph-order '(w:pBdr w:shd w:tabs w:spacing w:ind w:contextualSpacing w:jc))

;; The places of tabs that a style comes to: (list twips type leader) each, in order. The nearest style that says any says all of them.
(define (tab-stops st style)
  (define root (styles-root st))
  (define defaults (and root (findf (lambda (e) (and (eq? (x-name e) 'style:default-style) (equal? (x-attr e 'style:family) "paragraph"))) (let ([c (element root 'office:styles)]) (if c (x-elements c) '())))))
  (define its (for/or ([e (in-list (append (style-chain st "paragraph" style) (if defaults (list defaults) '())))]) (element e 'style:paragraph-properties 'style:tab-stops)))
  (tab-order
   (for*/list ([e (in-list (if its (x-elements its) '()))] [at (in-value (points (x-attr e 'style:position)))] #:when at)
     (list (inexact->exact (round (* 20 at)))
           (case (x-attr e 'style:type) [("center") "center"] [("right") "right"] [("char") "decimal"] [else "left"])
           (case (x-attr e 'style:leader-style "none") [("none") #f] [("dotted") "dot"] [else (if (equal? (x-attr e 'style:leader-text) "-") "hyphen" "underscore")])))))
(define (tab-order stops) (sort (remove-duplicates stops = #:key car) < #:key car))
;; What Word says of them: those that are new, and where the ones of the style before it end. Its styles add up, and those of a file replace each other.
(define (tabs-over stops before)
  (define added (filter (lambda (s) (not (member s before))) stops))
  (define cleared (filter (lambda (s) (not (assv (car s) stops))) before))
  (if (and (null? added) (null? cleared))
      '()
      (list (x 'w:tabs '()
               (append (for/list ([s (in-list cleared)]) (x 'w:tab (list '(w:val . "clear") (cons 'w:pos (digits (car s)))) '()))
                       (for/list ([s (in-list added)]) (x 'w:tab (append (list (cons 'w:val (cadr s)) (cons 'w:pos (digits (car s)))) (if (caddr s) (list (cons 'w:leader (caddr s))) '())) '())))))))
;; Later ones go over those of before, attribute by attribute.
(define (paragraph-over all new)
  (for/fold ([all all]) ([e (in-list new)])
    (define before (hash-ref all (x-name e) #f))
    (hash-set all (x-name e)
              (if (and before (memq (x-name e) '(w:spacing w:ind)))
                  (x (x-name e) (append (filter (lambda (a) (not (assq (car a) (x-attrs e)))) (x-attrs before)) (x-attrs e)) '())
                  e))))
(define (own-paragraph-properties st style)
  (define all (for/fold ([all (hasheq)]) ([e (in-list (own-styles st style))]) (paragraph-over all (append (paragraph->properties e) (tabs-over (tab-stops st style) (tab-stops st (common-style st style)))))))
  (for*/list ([name (in-list paragraph-order)] [e (in-value (hash-ref all name #f))] #:when e) e))

(define (styles-xml st numbered-level?)
  (define root (styles-root st))
  (define all (let ([e (element root 'office:styles)]) (if e (x-elements e) '())))
  (define default (style-look st "paragraph" #f))
  (define (named family) (filter (lambda (e) (and (eq? (x-name e) 'style:style) (equal? (x-attr e 'style:family) family) (x-attr e 'style:name))) all))
  (define its (named "paragraph"))
  (define defaults (findf (lambda (e) (and (eq? (x-name e) 'style:default-style) (equal? (x-attr e 'style:family) "paragraph"))) all))
  (define size (and defaults (letters->properties st defaults default)))
  (define (style-of e)
    (define name (x-attr e 'style:name))
    (define level (count-of (x-attr e 'style:default-outline-level) 0 10))
    (define shown (x-attr e 'style:display-name name))
    (x 'w:style (append (list '(w:type . "paragraph")) (if (string=? name "Standard") '((w:default . "1")) '()) (list (cons 'w:styleId name)))
       (append (list (item 'w:name shown))
               (let ([parent (x-attr e 'style:parent-style-name)]) (if (and parent (not (string=? parent ""))) (list (item 'w:basedOn parent)) '()))
               (let ([next (x-attr e 'style:next-style-name)]) (if next (list (item 'w:next next)) '()))
               (list (x 'w:pPr '() (append (paragraph->properties e) (tabs-over (tab-stops st name) (tab-stops st (x-attr e 'style:parent-style-name))) (if (and (positive? level) (numbered-level? (sub1 level))) (list (x 'w:numPr '() (list (item 'w:ilvl (digits (min 8 (sub1 level)))) (item 'w:numId "1")))) '())
                                      (if (positive? level) (list (item 'w:outlineLvl (digits (sub1 (min 6 level))))) '())))
                     (x 'w:rPr '() (letters->properties st e (style-look st "paragraph" name)))))))
  (x 'w:styles (list (cons 'xmlns:w w-space))
     (append
      (list (x 'w:docDefaults '()
               (list (x 'w:rPrDefault '() (list (x 'w:rPr '() (let ([sized (or size '())]) (if (findf (lambda (e) (eq? (x-name e) 'w:sz)) sized) sized (append sized (list (item 'w:sz "24"))))))))
                     (x 'w:pPrDefault '() (list (x 'w:pPr '() (if defaults (paragraph->properties defaults) '())))))))
      (if (findf (lambda (e) (equal? (x-attr e 'style:name) "Standard")) its) '() (list (x 'w:style '((w:type . "paragraph") (w:default . "1") (w:styleId . "Standard")) (list (item 'w:name "Standard")))))
      (map style-of its))))

;; ---- lists ------------------------------------------------------------------------------------------

(define word-levels 9)
(define (level->word e i)
  (define kind (and e (x-name e)))
  (define (plain s) (list->string (filter (lambda (c) (not (memv (char-general-category c) '(co cn cc)))) (string->list s))))
  (define (around s) (string-append (plain (x-attr e 'style:num-prefix "")) s (plain (x-attr e 'style:num-suffix ""))))
  (define format (case (and e (x-attr e 'style:num-format)) [("" #f) #f] [("i") "lowerRoman"] [("I") "upperRoman"] [("a") "lowerLetter"] [("A") "upperLetter"] [else "decimal"]))
  (define bullet? (memq kind '(text:list-level-style-bullet text:list-level-style-image)))
  (define-values (in first-line) (let ([p (level-indents e)]) (values (car p) (cdr p))))
  (x 'w:lvl (list (cons 'w:ilvl (digits i)))
     (list (item 'w:start (digits (count-of (and e (x-attr e 'text:start-value)) 1 30000)))
           (item 'w:numFmt (cond [bullet? "bullet"] [format format] [else "none"]))
           (item 'w:lvlText
                 (cond
                   [(not e) ""]
                   [(eq? kind 'text:list-level-style-image) "\u2022"]
                   [bullet? (let* ([s (x-attr e 'text:bullet-char "")] [c (if (string=? s "") "" (string (string-ref s 0)))])
                              (cond [(string=? c "") ""] [else (around (if (string=? (plain c) "") "\u2022" c))]))]
                   [(not format) ""]
                   [else #f]))
           (item 'w:lvlJc "left")
           (x 'w:pPr '() (list (x 'w:ind (list (cons 'w:left (twips in)) (cons 'w:hanging (twips (- first-line)))) '()))))))
;; The levels of a list style, or of the headings: a w:abstractNum.
(define (levels->word levels id name)
  (define (format? i) (let ([e (vector-ref levels i)]) (and e (not (member (x-attr e 'style:num-format) '("" #f))))))
  (define (text-of i)
    (define e (vector-ref levels i))
    (define shape (x-attr e 'loext:num-list-format))
    (define (at j) (if (format? j) (string-append "%" (digits (add1 j))) ""))
    (if (and shape (regexp-match? #rx"%[0-9]+%" shape))
        (regexp-replace* #px"%([0-9]{1,2})%" shape (lambda (_all n) (let ([j (sub1 (string->number n))]) (if (<= 0 j i) (at j) ""))))
        (let ([shown (count-of (x-attr e 'text:display-levels) 1 max-levels)])
          (string-append (x-attr e 'style:num-prefix "")
                         (string-join (filter (lambda (s) (not (string=? s ""))) (for/list ([j (in-range (max 0 (- (add1 i) shown)) (add1 i))]) (at j))) ".")
                         (x-attr e 'style:num-suffix "")))))
  (x 'w:abstractNum (list (cons 'w:abstractNumId (digits id)) (cons 'odf:style name))
     (for/list ([i (in-range word-levels)])
       (define l (level->word (vector-ref levels i) i))
       (struct-copy x l [kids (for/list ([k (in-list (x-kids l))]) (if (and (eq? (x-name k) 'w:lvlText) (not (string? (cdr (first (x-attrs k)))))) (item 'w:lvlText (text-of i)) k))]))))

;; ---- the document -----------------------------------------------------------------------------------

;; Of what is being read. in-cell?: in a table's cell. deleted, or #f, and inserted: what tracked changes it is in, (list author time). item: the number of the list's item, or
;; #f. locked?: only shown, so that nothing in it has a number of its own.
(struct here (in-cell? item locked?))
;; What a paragraph is besides its words, as it stands in a list. number: a w:numPr, or #f. in: (cons indent first-line) of its level, in points, or #f.
(struct in-list-item (number in))

(define (odt->word bytes) (package->bytes (odt->package bytes)))
;; Whether the space after a paragraph and the one before the next are both left between them.
(define (adds-spaces? f)
  (define root (with-handlers ([exn:fail? (lambda (_) #f)]) (office-tree f "settings.xml")))
  (define sets (and root (element root 'office:settings)))
  (define said
    (for*/first ([set (in-list (if sets (filter x? (x-kids sets)) '()))] [item (in-list (filter x? (x-kids set)))] #:when (equal? (x-attr item 'config:name) "AddParaTableSpacing"))
      (string-trim (x-text item))))
  (not (equal? said "false")))

(define (odt->package bytes)
  (define f (open-odf bytes 'text))
  (define root (office-tree f "content.xml" content-most))
  (define body (element root 'office:body 'office:text))
  (unless body (refuse-file "it has no text."))
  (define-values (st master-st) (read-styles f (element root 'office:automatic-styles) (element root 'office:font-face-decls)))
  (define its (converted f root body st #f))
  (define its-masters (masters-of root st))
  (define stories (stories-of its-masters))
  (define tracking? (let ([t (element body 'text:tracked-changes)]) (and t (not (equal? (x-attr t 'text:track-changes) "false")))))
  (define signed? (member "META-INF/documentsignatures.xml" (office-part-names f)))
  (define spaces (list (cons 'xmlns:w w-space) (cons 'xmlns:r office) (cons 'xmlns:odf odf-space)
                       '(xmlns:w14 . "http://schemas.microsoft.com/office/word/2010/wordml") '(xmlns:w15 . "http://schemas.microsoft.com/office/word/2012/wordml")
                       '(xmlns:a . "http://schemas.openxmlformats.org/drawingml/2006/main") '(xmlns:pic . "http://schemas.openxmlformats.org/drawingml/2006/picture")
                       '(xmlns:wp . "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing")))
  ;; one after the other, since their pictures are counted together
  (define-values (story-parts story-media)
    (for/fold ([parts '()] [media (converted-media its)] #:result (values (reverse parts) media)) ([e (in-list stories)] [i (in-naturals 1)])
      (define tree (story-root (file-story-element e) (styles-root st)))
      (define made (converted f tree (element tree 'office:body 'office:text) master-st (story-locked? (file-story-element e)) media))
      (define kids (converted-blocks made))
      (define header? (eq? (file-story-kind e) 'header))
      (values (cons (list (story-part-name e i) (x (if header? 'w:hdr 'w:ftr) spaces (if (null? kids) (list (x 'w:p '() '())) kids)) (converted-relations made) e) parts)
              (converted-media made))))
  (define-values (first? even?) (values (or (and (masters-next its-masters) #t) (ormap (lambda (e) (eq? (file-story-type e) 'first)) stories)) (ormap (lambda (e) (eq? (file-story-type e) 'even)) stories)))
  (define abstracts (converted-abstracts its))
  (define nums (converted-nums its))
  (define notes (converted-notes its))
  (define comments (converted-comments its))
  (define parts         ; (list name type root)
    (filter values
            (list* (list "styles" (styles-xml st (converted-numbered-level? its)))
                   (and (pair? nums) (list "numbering" (x 'w:numbering spaces (append (reverse abstracts) (reverse nums)))))
                   (and (pair? comments) (list "comments" (x 'w:comments spaces (reverse (map first comments)))))
                   (and (pair? comments) (list "commentsExtended" (x 'w15:commentsEx spaces (reverse (map second comments)))))
                   (and (hash-ref notes 'footnote #f) (list "footnotes" (x 'w:footnotes spaces (reverse (hash-ref notes 'footnote)))))
                   (and (hash-ref notes 'endnote #f) (list "endnotes" (x 'w:endnotes spaces (reverse (hash-ref notes 'endnote)))))
                   (list "settings" (x 'w:settings spaces (append (if tracking? (list (x 'w:trackRevisions '() '())) '())
                                                                  (if signed? (list (x 'w:documentProtection '((w:edit . "signed") (w:enforcement . "1")) '())) '())
                                                                  (if even? (list (x 'w:evenAndOddHeaders '() '())) '())
                                                                  (list (x 'w:compat '() (append (if (adds-spaces? f) (list (x 'w:doNotUseHTMLParagraphAutoSpacing '() '())) '())
                                                                                                 ;; where a table starts is said of its edge, not of the words in it
                                                                                                 (list (x 'w:compatSetting '((w:name . "compatibilityMode") (w:val . "15")) '()))))))))
                   story-parts)))
  (define relations       ; (list id type target external?), the last first
    (for/fold ([all (converted-relations its)]) ([p (in-list parts)])
      (cons (list (string-append "rId" (digits (add1 (length all)))) (regexp-replace #rx"[0-9]+$" (first p) "") (string-append (first p) ".xml") #f) all)))
  (define (id-of name) (first (findf (lambda (r) (equal? (third r) (string-append name ".xml"))) relations)))
  (define references
    (for/list ([p (in-list story-parts)])
      (define e (fourth p))
      (x (if (eq? (file-story-kind e) 'header) 'w:headerReference 'w:footerReference) (list (cons 'w:type (symbol->string (file-story-type e))) (cons 'r:id (id-of (first p)))) '())))
  (define page (page-of (masters-first its-masters) (styles-root st)))
  (define section (struct-copy x page [kids (append references (x-kids page) (if first? (list (x 'w:titlePg '() '())) '()))]))
  (define document (x 'w:document spaces (list (x 'w:body '() (append (converted-blocks its) (list section))))))
  (word-package document parts relations story-media 'odt bytes))

;; What is made of the text, or of one header or footer: blocks, and what they refer to, the last first in each list. relations: (list id type target external?).
(struct converted-text (blocks abstracts nums notes comments relations media numbered-level?))
(define-values (converted-blocks converted-abstracts converted-nums converted-notes converted-comments converted-relations converted-media converted-numbered-level?)
  (values converted-text-blocks converted-text-abstracts converted-text-nums converted-text-notes converted-text-comments converted-text-relations converted-text-media converted-text-numbered-level?))

;; body: the element in root that has the paragraphs. only-shown?: whether nothing of it is to have a number, since it cannot be put back.
(define (converted f root body st only-shown? [media-before '()])
  (define-values (_elements numbers) (numbered root))
  (define (n-of e) (digits (hash-ref numbers e)))
  (define (n e) (cons 'odf:n (n-of e)))
  (define locked (here #f #f #t))

  ;; ---- parts that the document refers to

  (define relations '())               ; (list id type target external?), the last first
  (define relation-ids (make-hash))    ; (cons type target) -> id
  (define (relation! type target outside?)
    (hash-ref! relation-ids (cons type target)
               (lambda ()
                 (define id (string-append "rId" (digits (add1 (length relations)))))
                 (set! relations (cons (list id type target outside?) relations))
                 id)))
  (define media media-before)          ; (cons name bytes)
  (define pictures (make-hash))        ; part -> the name of its copy, or #f
  (define picture-bytes 0)
  (define (picture-at href)
    (define name (regexp-replace #rx"^[.]/" (or href "") ""))
    (hash-ref! pictures name
               (lambda ()
                 (define bs (and (< picture-bytes most-picture-bytes) (with-handlers ([exn:fail:user? (lambda (_) #f)]) (office-part f name largest-picture))))      ; #f too for one that is too large
                 (define kind (cond [(not bs) #f] [(regexp-match? #rx#"^\211PNG" bs) "png"] [(regexp-match? #rx#"^\377\330" bs) "jpeg"] [(regexp-match? #rx#"^GIF8" bs) "gif"]
                                    [(regexp-match? #rx#"^BM" bs) "bmp"] [else (drawing-ending bs)]))
                 (cond [kind (set! picture-bytes (+ picture-bytes (bytes-length bs)))
                             (define copy (format "media/image~a.~a" (add1 (length media)) kind))
                             (set! media (cons (cons copy bs) media))
                             copy]
                       [else #f]))))
  (define notes (make-hasheq))         ; 'footnote or 'endnote -> its elements, the last first
  (define comments '())                ; (list w:comment w15:commentEx), the last first
  (define comment-ids (make-hash))     ; name -> its id
  (define comment-paragraphs (make-hash))      ; name -> the id of its last paragraph

  ;; ---- lists

  (define abstracts '())               ; the last first
  (define nums '())
  (define abstract-ids (make-hash))
  (define (abstract-of name levels)
    (hash-ref! abstract-ids name (lambda ()
                                   (define id (hash-count abstract-ids))
                                   (set! abstracts (cons (levels->word levels id name) abstracts))
                                   id)))
  ;; A new list of this style. start: (cons level number) of its first item where the file gives it one.
  (define (new-num! abstract levels list-number [start #f])
    (define id (digits (add1 (length nums))))
    (define (first-of i) (count-of (let ([e (vector-ref levels i)]) (and e (x-attr e 'text:start-value))) 1 30000))
    (set! nums (cons (x 'w:num (append (list (cons 'w:numId id) (cons 'odf:list list-number)) (if start (list (cons 'odf:start (digits (cdr start)))) '()))
                        (cons (item 'w:abstractNumId (digits abstract))
                              (for/list ([i (in-range (if start (car start) 0) (if start (add1 (car start)) word-levels))])
                                (x 'w:lvlOverride (list (cons 'w:ilvl (digits i))) (list (item 'w:startOverride (digits (if start (cdr start) (first-of i)))))))))
                     nums))
    id)
  (define list-levels (make-hash))
  (define (levels-named name) (hash-ref! list-levels name (lambda () (levels-of (style-named st 'text:list-style name)))))
  (define outline (levels-of (element (styles-root st) 'office:styles 'text:outline-style)))
  (define (numbered-level? i) (let ([e (and (< i max-levels) (vector-ref outline i))]) (and e (not (member (x-attr e 'style:num-format) '("" #f))))))
  ;; the styles of headings name this one, so it is always the first
  (define outline-num (and (for/or ([i (in-range max-levels)]) (numbered-level? i)) (new-num! (abstract-of "" outline) outline "outline")))
  (define no-number (x 'w:numPr '() (list (item 'w:numId "0"))))
  (define (num-pr id level) (x 'w:numPr '() (list (item 'w:ilvl (digits (min (sub1 word-levels) level))) (item 'w:numId id))))

  ;; ---- tracked changes

  (define regions        ; id -> (vector kind author time element)
    (for*/hash ([r (in-list (let ([t (element body 'text:tracked-changes)]) (if t (x-elements t) '())))] [e (in-list (x-elements r))])
      (define info (element e 'office:change-info))
      (define (its name) (let ([k (and info (element info name))]) (and k (x-text k))))
      (values (or (x-attr r 'xml:id) (x-attr r 'text:id) "") (vector (x-name e) (or (its 'dc:creator) "") (or (its 'dc:date) "") e))))
  (define inserting '())      ; (cons id (list author time)), the innermost first
  (define (kind-of-change e) (let ([r (hash-ref regions (x-attr e 'text:change-id "") #f)]) (and r (vector-ref r 0))))
  (define (change-mark! e)
    (define id (x-attr e 'text:change-id ""))
    (define r (hash-ref regions id #f))
    (cond [(not (and r (eq? (vector-ref r 0) 'text:insertion))) (void)]
          [(eq? (x-name e) 'text:change-start) (set! inserting (cons (cons id (list (vector-ref r 1) (vector-ref r 2))) inserting))]
          [else (set! inserting (filter (lambda (i) (not (string=? (car i) id))) inserting))]))
  (define change-count 0)
  (define (change-attributes who)
    (set! change-count (add1 change-count))
    (list (cons 'w:id (digits (+ 100000 change-count))) (cons 'w:author (first who)) (cons 'w:date (second who))))
  (define (now-inserted) (and (pair? inserting) (cdr (first inserting))))

  ;; ---- a paragraph

  (define characters 0)
  (define (count-letters! s)
    (set! characters (+ characters (string-length s)))
    (when (> characters most-characters) (refuse-file "it has more text than Rackmac can show.")))
  (define paragraph-count 0)
  (define (count-paragraph!)
    (set! paragraph-count (add1 paragraph-count))
    (when (> paragraph-count most-paragraphs) (refuse-file "it has more text than Rackmac can show.")))
  (define memo (make-hash))            ; (cons style spans) -> its w:rPr
  (define (rpr-of style spans)
    (hash-ref! memo (cons style spans)
               (lambda ()
                 (define its (append (span-properties st style spans) (if (null? spans) '() (list (item 'odf:style (string-join spans))))))
                 (and (pair? its) (x 'w:rPr '() its)))))
  (define style-memo (make-hash))
  (define (properties-of style)
    (hash-ref! style-memo style (lambda () (list (common-style st style) (own-paragraph-properties st style) (page-before? st style) (own-indent? style)))))
  ;; whether the paragraph's own style says where it stands, so that its list does not
  (define (own-indent? style)
    (define chain (style-chain st "paragraph" style))
    (define own (and (pair? chain) (element (first chain) 'style:paragraph-properties)))
    (cons (and own (points (x-attr own 'fo:margin-left))) (and own (points (x-attr own 'fo:text-indent)))))

  ;; One element of text, and what follows it: what is in its text boxes. e: a text:p or text:h. its: an in-list-item, or #f. -> blocks
  (define (paragraph e where its #:first? [first-block? #f] #:pre [pre '()])
    (define style (x-attr e 'text:style-name))
    (define break? (third (properties-of style)))
    (define boxes '())
    (define lines '())                 ; (cons element inlines mark) that deleted breaks ended, the last first
    (define out '())                   ; inlines, the last first
    (define (put! k) (set! out (cons k out)))
    (define space? #t)                 ; whether a space that comes now is one too many

    ;; around: (vector spans link deleted). link: a procedure that puts runs in it
    (define run-style style)           ; that of the paragraph, but for the deleted paragraphs before its own words
    (define (put-run! items spans deleted)
      (define rpr (rpr-of run-style spans))
      (define r (x 'w:r '() (append (if rpr (list rpr) '()) items)))
      (define gone (if deleted (x 'w:del (change-attributes deleted) (list r)) r))
      (put! (if (now-inserted) (x 'w:ins (change-attributes (now-inserted)) (list gone)) gone)))
    (define (text! s spans deleted)
      (unless (string=? s "")
        (count-letters! s)
        (put-run! (list (x (if deleted 'w:delText 'w:t) '((xml:space . "preserve")) (list s))) spans deleted)))
    (define (words! s spans deleted)
      (define t (regexp-replace* #px"[ \t\r\n\f\v]+" s " "))
      (define shown (if (and space? (string-prefix? t " ")) (substring t 1) t))
      (unless (string=? t "") (set! space? (string-suffix? t " ")))
      (text! (string-replace shown "\uFFFC" "") spans deleted))
    (define (hidden! e) (unless (here-locked? where) (put! (x 'w:proofErr (list (n e)) '()))))
    (define (object! item spans deleted) (set! space? #f) (put-run! (list item) spans deleted))
    ;; what is put in while this runs, in a container
    (define (inside name attributes run)
      (define before out)
      (set! out '())
      (run)
      (define its (reverse out))
      (set! out before)
      (put! (x name attributes its)))
    (define (inlines! kids spans deleted) (for ([k (in-list kids)]) (cond [(string? k) (words! k spans deleted)] [(x? k) (inline! k spans deleted)])))
    (define (inline! k spans deleted)
      (define (within) (inlines! (x-kids k) spans deleted))
      (case (x-name k)
        [(text:span) (inlines! (x-kids k) (let ([name (x-attr k 'text:style-name)]) (if (and name (not (string=? name ""))) (append spans (list name)) spans)) deleted)]
        [(text:s) (set! space? #f) (text! (make-string (count-of (x-attr k 'text:c) 1 1000) #\space) spans deleted)]
        [(text:tab) (set! space? #f) (put-run! (list (x 'w:tab '() '())) spans deleted)]
        [(text:line-break) (set! space? #t) (put-run! (list (x 'w:br '() '())) spans deleted)]
        [(text:a)
         (define to (place-of (x-attr k 'xlink:href "")))
         (cond [(string=? to "") (within)]
               [else (inside 'w:hyperlink
                             (list (if (and (string-prefix? to "#") (> (string-length to) 1)) (cons 'w:anchor (substring to 1)) (cons 'r:id (relation! "hyperlink" to #t))) (n k))
                             within)])]
        [(text:note)
         (define kind (if (equal? (x-attr k 'text:note-class) "endnote") 'endnote 'footnote))
         (define id (n-of k))
         (define its-body (element k 'text:note-body))
         (define outer inserting)
         (set! inserting '())          ; a note in what was inserted has no change of its own
         (define its-lines (blocks (if its-body (x-kids its-body) '()) (here #t #f (here-locked? where))))
         (set! inserting outer)
         (hash-update! notes kind (lambda (all) (cons (x (if (eq? kind 'footnote) 'w:footnote 'w:endnote) (list (cons 'w:id id) (n k)) (if (null? its-lines) (list (x 'w:p '() '())) its-lines)) all)) '())
         (object! (x (if (eq? kind 'footnote) 'w:footnoteReference 'w:endnoteReference) (list (cons 'w:id id) (n k)) '()) spans deleted)]
        [(office:annotation) (comment! k)]
        [(office:annotation-end)
         (define id (hash-ref comment-ids (x-attr k 'office:name "") #f))
         (when id (put! (x 'w:commentRangeEnd (list (cons 'w:id id) (n k)) '())) (reference! id))]
        [(text:change-start text:change-end) (change-mark! k) (unless (memq (kind-of-change k) '(text:insertion text:deletion)) (hidden! k))]
        [(text:change) (deletion! k spans deleted)]
        [(text:soft-page-break) (void)]
        [(text:bookmark-start) (put! (x 'w:bookmarkStart (list (cons 'w:id (n-of k)) (cons 'w:name (x-attr k 'text:name "")) (n k)) '()))]
        [(text:bookmark) (put! (x 'w:bookmarkStart (list (cons 'w:id (n-of k)) (cons 'w:name (x-attr k 'text:name "")) (n k)) '()))]
        [(text:bookmark-end) (put! (x 'w:bookmarkEnd (list (cons 'w:id (n-of k)) (n k)) '()))]
        [(text:reference-mark text:reference-mark-start text:reference-mark-end text:hidden-paragraph text:script office:event-listeners) (hidden! k)]
        [else
         (cond [(regexp-match? #rx"^(draw|dr3d):" (symbol->string (x-name k))) (drawing! k spans deleted)]
               ;; a field, or something that is not known here: its words show, and it stays as it is
               [else
                (define base (if (eq? (x-name k) 'text:ruby) (element k 'text:ruby-base) k))
                (define number? (or (eq? (x-name k) 'text:page-count) (and (eq? (x-name k) 'text:page-number) (member (x-attr k 'text:select-page "current") '("current")) (not (x-attr k 'text:page-adjust)))))
                (define words (let ([w (if base (words-of base) "")]) (if (and number? (string=? w "")) "1" w)))
                (if (string=? words "")
                    (hidden! k)
                    (inside 'w:fldSimple (list (cons 'w:instr (cond [(not number?) (symbol->string (x-name k))] [(eq? (x-name k) 'text:page-count) "NUMPAGES"] [else "PAGE"])) (n k)) (lambda () (words! words spans deleted))))])]))
    (define (reference! id) (put! (x 'w:r '() (list (x 'w:commentReference (list (cons 'w:id id)) '())))))
    (define (comment! k)
      (define name (x-attr k 'office:name))
      (define id (n-of k))
      (define (its what) (let ([e (element k what)]) (and e (x-text e))))
      (define lines (words-in (filter (lambda (e) (memq (x-name e) '(text:p text:list))) (x-elements k))))
      (define last-one (paragraph-id (hash-ref numbers k)))
      (define parent (hash-ref comment-paragraphs (x-attr k 'loext:parent-name "") #f))
      (when name (hash-set! comment-ids name id) (hash-set! comment-paragraphs name last-one))
      (define its-lines (string-split lines "\n" #:trim? #f))
      (define c
        (x 'w:comment (append (list (cons 'w:id id) (cons 'w:author (or (its 'dc:creator) "")) (cons 'w:date (or (its 'dc:date) ""))) (list (n k)))
           (for/list ([s (in-list (if (null? its-lines) '("") its-lines))] [left (in-range (max 1 (length its-lines)) 0 -1)])
             (x 'w:p (if (= left 1) (list (cons 'w14:paraId last-one)) '()) (list (x 'w:r '() (list (x 'w:t '((xml:space . "preserve")) (list s)))))))))
      (set! comments (cons (list c (x 'w15:commentEx (append (list (cons 'w15:paraId last-one)) (if parent (list (cons 'w15:paraIdParent parent)) '())
                                                             (list (cons 'w15:done (if (equal? (x-attr k 'loext:resolved) "true") "1" "0")))) '())) comments))
      ;; one that ends nowhere is about a place, and so has no range
      (if (and name (member name ended-comments)) (put! (x 'w:commentRangeStart (list (cons 'w:id id) (n k)) '())) (reference! id)))
    (define (deletion! k spans deleted)
      (define r (hash-ref regions (x-attr k 'text:change-id "") #f))
      (cond
        [(or deleted (not (and r (eq? (vector-ref r 0) 'text:deletion)))) (void)]
        [else
         (define who (list (vector-ref r 1) (vector-ref r 2)))
         (define all (filter (lambda (e) (not (eq? (x-name e) 'office:change-info))) (x-elements (vector-ref r 3))))
         (define its (paragraphs-in all))
         (define outer space?)
         (cond
           ;; with a table or a list in it, it is only shown, and so is the paragraph that it is in
           [(not (andmap (lambda (e) (memq (x-name e) '(text:p text:h))) all))
            (inside 'w:sdt (list (n k))
                    (lambda ()
                      (inside 'w:sdtContent '()
                              (lambda ()
                                (for ([p (in-list its)] [i (in-naturals)])
                                  (set! space? #t)
                                  (unless (zero? i) (put-run! (list (x 'w:br '() '())) spans who))
                                  (words! (words-of p) spans who))))))]
           [else
            ;; what was begun here ends with the first deleted break, and is a paragraph as the first of the deleted ones was
            (for ([p (in-list its)] [left (in-range (length its) 0 -1)])
              (set! space? #t)
              (set! run-style (if (> left 1) (x-attr p 'text:style-name) style))
              (inlines! (x-kids p) spans who)
              (when (> left 1)
                (set! lines (cons (list p (reverse out) who (now-inserted)) lines))
                (set! out '())))])
         (set! space? outer)]))
    (define (drawing! k spans deleted)
      (define (about) (for*/or ([name (in-list '(svg:title svg:desc))] [e (in-value (element k name))]) (and e (not (string=? (x-text e) "")) (x-text e))))
      (define (size name) (let ([p (points (x-attr k name))]) (digits (if (and p (> p 0.75)) (inexact->exact (round (* 12700 p))) 0))))
      (define kids (x-elements k))
      (define (one name) (findf (lambda (e) (eq? (x-name e) name)) kids))
      (define texts (filter (lambda (e) (memq (x-name e) '(text:p text:list))) kids))
      (define (drawn uri . inside)
        (object! (x 'w:drawing (list (n k))
                    (list (x 'wp:inline '()
                             (append (list (x 'wp:extent (list (cons 'cx (size 'svg:width)) (cons 'cy (size 'svg:height))) '())
                                           (x 'wp:docPr (append (list (cons 'id (n-of k)) (cons 'name (x-attr k 'draw:name ""))) (let ([a (about)]) (if a (list (cons 'descr a)) '()))) '()))
                                     (list (x 'a:graphic '() (list (x 'a:graphicData (list (cons 'uri uri)) inside))))))))
                 spans deleted))
      (define picture "http://schemas.openxmlformats.org/drawingml/2006/picture")
      (define (box! kids) (set! boxes (cons (cons k kids) boxes)) (hidden! k))
      (case (x-name k)
        [(draw:frame)
         (define shown (for/or ([i (in-list (pixels-first (filter (lambda (i) (eq? (x-name i) 'draw:image)) kids)))]) (picture-at (x-attr i 'xlink:href))))
         (cond [(one 'draw:text-box) => (lambda (box) (box! (x-kids box)))]
               [shown (drawn picture (x 'pic:pic '() (list (x 'pic:blipFill '() (list (x 'a:blip (list (cons 'r:embed (relation! "image" shown #f))) '()))))))]
               [(one 'draw:image) (drawn picture)]
               [(pair? kids) (object! (x 'w:object (list (n k)) '()) spans deleted)]
               [else (hidden! k)])]
        [else (if (pair? texts) (box! texts) (drawn "http://schemas.microsoft.com/office/word/2010/wordprocessingShape"))]))

    (define (made e inlines mark-deleted mark-inserted its break?)
      (count-paragraph!)
      (define style (x-attr e 'text:style-name))
      (define-values (common own _break? own-in) (apply values (properties-of style)))
      (define heading? (eq? (x-name e) 'text:h))
      (define (x-level e) (count-of (x-attr e 'text:outline-level) 1 100))
      (define level (and heading? (max 1 (min 6 (x-level e)))))
      (define styled-level (and common (style-level common)))
      (define rpr
        (append (if mark-inserted (list (x 'w:ins (change-attributes mark-inserted) '())) '()) (if mark-deleted (list (x 'w:del (change-attributes mark-deleted) '())) '())
                (let ([r (rpr-of style '())]) (if r (x-kids r) '()))))
      (define number (or (and its (in-list-item-number its)) (and styled-level (not (eqv? (and heading? (x-level e)) styled-level)) (numbered-level? (sub1 styled-level)) no-number)))
      (define labelled? (and its number (not (eq? number no-number))))
      ;; a list's item stands where its list says, unless the paragraph's own style does
      (define in (and its (in-list-item-in its)))
      (define ind
        (and in
             (or (not (in-list-item-number its)) (car own-in) (cdr own-in))
             (x 'w:ind (append (list (cons 'w:left (twips (or (car own-in) (car in)))))
                               (list (cons 'w:hanging (twips (- (or (cdr own-in) (if (in-list-item-number its) (cdr in) 0)))))))
                '())))
      (define all
        (for/fold ([all (for/hasheq ([e (in-list own)]) (values (x-name e) e))]) ([e (in-list (if ind (list ind) '()))]) (paragraph-over all (list e))))
      (define ppr
        (append (if common (list (item 'w:pStyle common)) '())
                (if number (list number) '())
                (for*/list ([name (in-list paragraph-order)] [e (in-value (hash-ref all name #f))] #:when e) e)
                (cond [(equal? level styled-level) '()] [level (list (item 'w:outlineLvl (digits (sub1 level))))] [else (list (item 'w:outlineLvl "9"))])
                (if (null? rpr) '() (list (x 'w:rPr '() rpr)))
                (if style (list (item 'odf:style style)) '())
                (if (here-item where) (list (item (if labelled? 'odf:item 'odf:within) (here-item where))) '())))
      (x 'w:p (if (here-locked? where) '() (list (cons 'w14:paraId (paragraph-id (hash-ref numbers e))) (n e)))
         (append (if (null? ppr) '() (list (x 'w:pPr '() ppr)))
                 (if break? (list (x 'w:r '() (list (x 'w:br '((w:type . "page")) '())))) '())
                 inlines)))

    (define break-here? (and break? (not first-block?) (not (here-in-cell? where)) (not (here-locked? where))))
    (for ([k (in-list pre)]) (inline! k '() #f))
    (inlines! (x-kids e) '() #f)
    (define all-lines (append (reverse lines) (list (list e (reverse out) #f (now-inserted)))))
    (append
     (for/list ([l (in-list all-lines)] [i (in-naturals)]) (made (first l) (second l) (third l) (fourth l) (if (= i 0) its (and its (here-item where) (in-list-item #f (in-list-item-in its)))) (and break-here? (= i 0))))
     (append* (for/list ([box (in-list (reverse boxes))])
                (define its-blocks (blocks (cdr box) locked))
                (if (null? its-blocks)
                    '()
                    (list (x 'w:sdt (append (list (cons 'odf:box (n-of (car box)))) (if (here-item where) (list (cons 'odf:item (here-item where))) '())) (list (x 'w:sdtContent '() its-blocks)))))))))

  (define style-levels (make-hash))
  (define (style-level common)
    (hash-ref! style-levels common
               (lambda ()
                 (define given (for/or ([e (in-list (style-chain st "paragraph" common))]) (let ([l (count-of (x-attr e 'style:default-outline-level) 0 10)]) (and (positive? l) l))))
                 (define e (first (style-chain st "paragraph" common)))
                 (cond [given (min 6 given)]
                       [(regexp-match #px"^[Hh]eading ([1-6])$" (x-attr e 'style:display-name (x-attr e 'style:name ""))) => (lambda (m) (string->number (cadr m)))]
                       [else #f]))))

  (define ended-comments (let find ([e body] [found '()]) (for/fold ([found (if (eq? (x-name e) 'office:annotation-end) (cons (x-attr e 'office:name "") found) found)]) ([k (in-list (x-kids e))] #:when (x? k)) (find k found))))

  ;; ---- blocks

  (define begun? #f)                   ; whether there is a paragraph already, for a page break before the first one shows nothing
  (define (blocks kids where) (append* (for/list ([e (in-list kids)] #:when (x? e)) (block e where))))
  (define (mark e where . more) (if (here-locked? where) '() (list (x 'w:proofErr (append (list (n e)) more (if (here-item where) (list (cons 'odf:item (here-item where))) '())) '()))))
  (define (only-shown e where shown)
    (cond [(here-locked? where) shown]
          [(null? shown) (mark e where)]
          [else (list (x 'w:sdt (append (list (n e)) (if (here-item where) (list (cons 'odf:item (here-item where))) '())) (list (x 'w:sdtContent '() shown))))]))
  (define (text e where its)
    (define first-block? (not begun?))
    (unless (here-in-cell? where) (set! begun? #t))
    (paragraph e where its #:first? first-block?))
  (define (block e where)
    (case (x-name e)
      [(text:p) (text e where #f)]
      [(text:h) (text e where (heading-item e))]
      [(text:list) (list-blocks e where)]
      [(table:table) (table e where)]
      [(text:section)
       (cond [(equal? (x-attr e 'text:display) "none") (mark e where)]
             [(here-locked? where) (blocks (x-kids e) where)]
             [else (append (mark e where '(odf:edge . "start")) (blocks (x-kids e) where) (mark e where '(odf:edge . "end")))])]
      [(text:table-of-content text:illustration-index text:table-index text:object-index text:user-index text:alphabetical-index text:bibliography)
       (define its-body (element e 'text:index-body))
       (only-shown e where (if its-body (blocks (x-kids its-body) locked) '()))]
      [(text:index-title) (blocks (x-kids e) where)]
      [(text:numbered-paragraph) (only-shown e where (blocks (x-kids e) locked))]
      [(text:change-start text:change-end) (change-mark! e) (mark e where)]
      [(text:change) (if (eq? (kind-of-change e) 'text:deletion) (only-shown e where (alone e)) (mark e where))]
      [(text:soft-page-break) '()]
      [else (if (regexp-match? #rx"^draw:" (symbol->string (x-name e))) (only-shown e where (alone e)) (mark e where))]))
  ;; what is in a paragraph elsewhere, on a line of its own
  (define (alone e) (paragraph (x 'text:p '() '()) locked #f #:pre (list e)))

  (define (heading-item e)
    (define level (sub1 (max 1 (count-of (x-attr e 'text:outline-level) 1 max-levels))))
    (cond [(not (numbered-level? level)) #f]
          [(equal? (x-attr e 'text:is-list-header) "true") (in-list-item no-number #f)]
          [else
           (when (equal? (x-attr e 'text:restart-numbering) "true")
             (set! outline-num (new-num! (abstract-of "" outline) outline "outline" (cons (min (sub1 word-levels) level) (count-of (x-attr e 'text:start-value) 1 30000)))))
           (in-list-item (num-pr outline-num level) (level-indents (vector-ref outline level)))]))

  (define nums-by-id (make-hash))      ; xml:id of a list -> its w:num
  (define nums-by-style (make-hash))
  (define (list-blocks e where [style #f] [level 0] [above #f])      ; above: (box num), of the outermost list
    (define its-style
      (or (x-attr e 'text:style-name) style
          (for*/first ([p (in-list (paragraphs-in (list e) 1))] [s (in-list (style-chain st "paragraph" (x-attr p 'text:style-name)))] [name (in-value (x-attr s 'style:list-style-name))] #:when name) name)
          ""))
    (define levels (levels-named its-style))
    (define num
      (cond [(and above (equal? its-style style)) above]
            [else
             (define id
               (or (hash-ref nums-by-id (x-attr e 'text:continue-list) #f)
                   (and (equal? (x-attr e 'text:continue-numbering) "true") (hash-ref nums-by-style its-style #f))
                   (new-num! (abstract-of its-style levels) levels (n-of e))))
             (box id)]))
    (define (remember!)
      (unless above
        (hash-set! nums-by-style its-style (unbox num))
        (when (x-attr e 'xml:id) (hash-set! nums-by-id (x-attr e 'xml:id) (unbox num)))))
    (remember!)
    (define in (level-indents (vector-ref levels level)))
    (begin0
      (append*
       (for/list ([i (in-list (x-elements e))] #:when (memq (x-name i) '(text:list-item text:list-header)))
         (define its-place (struct-copy here where [item (n-of i)]))
         (define-values (made _first?)
           (for/fold ([made '()] [first? (eq? (x-name i) 'text:list-item)]) ([k (in-list (x-elements i))])
             (case (x-name k)
               [(text:p text:h)
                (when (and first? (x-attr i 'text:start-value))
                  (set-box! num (new-num! (abstract-of its-style levels) levels (n-of e) (cons (min (sub1 word-levels) level) (count-of (x-attr i 'text:start-value) 1 30000)))))
                (values (append made (text k its-place (in-list-item (and first? (num-pr (unbox num) level)) in))) #f)]
               [(text:list) (values (append made (list-blocks k (if first? its-place its-place) its-style (min (sub1 max-levels) (add1 level)) num)) first?)]
               [else (values (append made (block k its-place)) first?)])))
         made))
      (remember!)))

  ;; ---- tables

  (define (rows-in e [header? #f])     ; (cons row header?)
    (append* (for/list ([k (in-list (x-elements e))])
               (case (x-name k)
                 [(table:table-row) (list (cons k header?))]
                 [(table:table-header-rows) (rows-in k #t)]
                 [(table:table-rows table:table-row-group) (rows-in k header?)]
                 [else '()]))))
  (define (columns-in e)
    (append* (for/list ([k (in-list (x-elements e))])
               (case (x-name k)
                 [(table:table-column) (make-list (max 1 (count-of (x-attr k 'table:number-columns-repeated) 1 max-columns))
                                                  (points (said (style-look st "table-column" (x-attr k 'table:style-name)) 'style:table-column-properties 'style:column-width)))]
                 [(table:table-header-columns table:table-columns table:table-column-group) (columns-in k)]
                 [else '()]))))
  (define (cell? k) (memq (x-name k) '(table:table-cell table:covered-table-cell)))
  (define (cells-in row)
    (define all (append* (for/list ([k (in-list (x-elements row))] #:when (cell? k)) (make-list (max 1 (count-of (x-attr k 'table:number-columns-repeated) 1 max-columns)) k))))
    (if (> (length all) max-columns) (take all max-columns) all))
  (define (repeats? e)
    (for/or ([r (in-list (rows-in e))])
      (or (x-attr (car r) 'table:number-rows-repeated) (for/or ([c (in-list (x-elements (car r)))]) (x-attr c 'table:number-columns-repeated)))))

  (define (table e where)
    (define rows (rows-in e))
    (cond
      [(null? rows) (mark e where)]
      ;; one that says of a cell how often it is there is only shown: no program of texts writes it so
      [(and (repeats? e) (not (here-locked? where))) (only-shown e where (whole-table e rows locked))]
      [else (whole-table e rows where)]))
  (define (whole-table e rows where)
    (set! begun? #t)
    (define widths (let ([all (columns-in e)]) (if (> (length all) max-columns) (take all max-columns) all)))
    (define all-cells (map (lambda (r) (cells-in (car r))) rows))
    (define columns (max 1 (length widths) (apply max (map length all-cells))))
    (define (fill-of family name properties) (color-of (said (style-look st family name) properties 'fo:background-color)))
    (define under (fill-of "table" (x-attr e 'table:style-name) 'style:table-properties))
    (define (n* e) (if (here-locked? where) '() (list (n e))))
    (define inside (here #t #f (here-locked? where)))
    (define covered (make-vector columns 0))      ; how many rows from this one on are covered by a cell above
    (define spans (make-vector columns 1))        ; how wide that cell is
    (define made
      (for/list ([cells (in-list all-cells)] [r (in-list rows)] [left (in-range (length rows) 0 -1)])
        (define row-fill (or (fill-of "table-row" (x-attr (car r) 'table:style-name) 'style:table-row-properties) under))
        (define-values (its _cells)
          (for/fold ([its '()] [cells cells] #:result (values (reverse its) cells)) ([column (in-range columns)])
            (define c (and (pair? cells) (first cells)))
            (define rest-of-them (if (pair? cells) (rest cells) '()))
            (define (width-of from wide) (for/sum ([i (in-range from (+ from wide))]) (or (and (< i (length widths)) (list-ref widths i)) 0)))
            (define look (style-look st "table-cell" (and c (x-attr c 'table:style-name))))
            (define-values (lines margins) (partition (lambda (e) (eq? (x-name e) 'w:tcBorders)) (cell-lines look)))
            (define (cell-of wide merge fill kids c)
              (define w (width-of column wide))
              (x 'w:tc (if c (n* c) '())
                 (cons (x 'w:tcPr '() (append (if (positive? w) (list (x 'w:tcW (list (cons 'w:w (twips w)) '(w:type . "dxa")) '())) '())
                                              (if (> wide 1) (list (item 'w:gridSpan (digits wide))) '())
                                              (case merge [(restart) (list (item 'w:vMerge "restart"))] [(continue) (list (x 'w:vMerge '() '()))] [else '()])
                                              lines
                                              (if fill (list (x 'w:shd (list '(w:val . "clear") '(w:color . "auto") (cons 'w:fill (string-upcase (substring fill 1)))) '())) '())
                                              margins))
                       (if (null? kids) (list (x 'w:p '() '())) kids))))
            (cond
              [(positive? (vector-ref covered column))
               (values (if (zero? (vector-ref spans column)) its (cons (cell-of (vector-ref spans column) 'continue #f '() c) its)) rest-of-them)]
              [(and c (eq? (x-name c) 'table:table-cell))
               (define wide
                 (let ([most (min (- columns column) (max 1 (count-of (x-attr c 'table:number-columns-spanned) 1 max-columns)))])
                   (or (for/first ([i (in-range 1 most)] #:when (positive? (vector-ref covered (+ column i)))) i) most)))
               (define high (max 1 (count-of (x-attr c 'table:number-rows-spanned) 1 left)))
               (for ([i (in-range wide)])
                 (vector-set! covered (+ column i) high)
                 (vector-set! spans (+ column i) (if (zero? i) wide 0)))
               (define fill (or (fill-of "table-cell" (x-attr c 'table:style-name) 'style:table-cell-properties) row-fill))
               (define its-blocks (blocks (x-kids c) inside))
               ;; one with nothing to show has a paragraph to type in
               (define kids (if (ormap (lambda (b) (memq (x-name b) '(w:p w:tbl w:sdt))) its-blocks) its-blocks (append its-blocks (list (x 'w:p '() '())))))
               (values (cons (cell-of wide (and (> high 1) 'restart) fill kids c) its) rest-of-them)]
              [else (values (cons (cell-of 1 #f #f '() c) its) rest-of-them)])))
        (for ([i (in-range columns)]) (vector-set! covered i (max 0 (sub1 (vector-ref covered i)))))
        (define (high name) (points (said (style-look st "table-row" (x-attr (car r) 'table:style-name)) 'style:table-row-properties name)))
        (define-values (exactly at-least) (values (high 'style:row-height) (high 'style:min-row-height)))
        (define row-properties
          (append (if (cdr r) (list (x 'w:tblHeader '() '())) '())
                  (if (or exactly at-least) (list (x 'w:trHeight (list (cons 'w:val (twips (max 0 (or exactly at-least)))) (cons 'w:hRule (if exactly "exact" "atLeast"))) '())) '())))
        (x 'w:tr (n* (car r)) (append (if (null? row-properties) '() (list (x 'w:trPr '() row-properties))) its))))
    (define (of-table name) (said (style-look st "table" (x-attr e 'table:style-name)) 'style:table-properties name))
    (define align (of-table 'table:align))
    (define its-place
      (cond [(member align '("center" "right")) (list (item 'w:jc align))]
            [(points (of-table 'fo:margin-left)) => (lambda (in) (list (x 'w:tblInd (list (cons 'w:w (twips in)) '(w:type . "dxa")) '())))]
            [else '()]))
    (list (x 'w:tbl (append (n* e) (if (here-item where) (list (cons 'odf:item (here-item where))) '()))
             (list* (x 'w:tblPr '() (cons (x 'w:tblW '((w:w . "0") (w:type . "auto")) '()) its-place))
                    (x 'w:tblGrid '() (if (and (= (length widths) columns) (andmap (lambda (w) (and w (positive? w))) widths))
                                          (for/list ([w (in-list widths)]) (x 'w:gridCol (list (cons 'w:w (twips w))) '()))
                                          (for/list ([_ (in-range columns)]) (x 'w:gridCol '() '()))))
                    made))))

  ;; ---- all of it

  (define all (blocks (x-kids body) (if only-shown? locked (here #f #f #f))))
  (converted-text all abstracts nums notes comments relations media numbered-level?))

;; ---- pages, headers and footers ---------------------------------------------------------------------

;; The master pages of the text. first: that of its first page, or #f. next: that of all pages after it where this is another, as in a letter, or #f. only?: whether all
;; pages are of these, so that they can be changed as the one section that is shown.
(struct masters (first next only?))
(define (masters-of root st)
  (define all (let ([m (element (styles-root st) 'office:master-styles)]) (if m (filter (lambda (e) (eq? (x-name e) 'style:master-page)) (x-elements m)) '())))
  (define (named name) (and name (findf (lambda (e) (equal? (x-attr e 'style:name) name)) all)))
  (define text (or (element root 'office:body 'office:text) (x 'none '() '())))
  ;; the one that a paragraph or a table begins, as its style says
  (define (begun e)
    (define-values (family style)
      (case (x-name e) [(text:p text:h) (values "paragraph" (x-attr e 'text:style-name))] [(table:table) (values "table" (x-attr e 'table:style-name))] [else (values #f #f)]))
    (and family (for/or ([s (in-list (style-chain st family style))]) (let ([m (x-attr s 'style:master-page-name)]) (and m (not (string=? m "")) (named m))))))
  (define used (let look ([e text]) (append (let ([m (begun e)]) (if m (list m) '())) (append* (map look (x-elements e))))))
  (define at-start
    (let look ([es (x-elements text)])
      (cond [(null? es) #f]
            [(memq (x-name (car es)) '(text:p text:h table:table)) (begun (car es))]
            [(memq (x-name (car es)) '(text:section text:list text:list-item)) (look (append (x-elements (car es)) (cdr es)))]
            [else (look (cdr es))])))
  (define (after m) (let ([n (and m (named (x-attr m 'style:next-style-name)))]) (and (not (eq? n m)) n)))
  (define its-first (or at-start (named "Standard") (and (pair? all) (car all))))
  (define its-next (after its-first))
  (masters its-first its-next
           (and (not (after its-next))
                (andmap (lambda (m) (or (eq? m its-first) (eq? m its-next))) used)
                ;; begun again later, the first one has more pages than the first page
                (or (not its-next) (<= (count (lambda (m) (eq? m its-first)) used) 1)))))

;; A header or footer. kind: 'header or 'footer. type: 'default, 'first or 'even, the pages that it is on. master: the master page that has the element. borrowed?: whether these
;; pages have the one of all others, since only the other of header and footer has one of its own for them.
(struct file-story (kind type element master borrowed?))
(define (story-part-name s i) (format "~a~a" (file-story-kind s) i))        ; i: its place among all, from 1
(define story-names
  '((style:header header . default) (style:header-left header . even) (style:header-first header . first) (loext:header-first header . first)
    (style:footer footer . default) (style:footer-left footer . even) (style:footer-first footer . first) (loext:footer-first footer . first)))
;; Those that show, for one that is not displayed is as if it were not there.
(define (stories-of its)
  (define (in master)
    (for*/list ([e (in-list (if master (x-elements master) '()))] [n (in-value (assq (x-name e) story-names))] #:when (and n (not (equal? (x-attr e 'style:display) "false"))))
      (file-story (cadr n) (cddr n) e master #f)))
  (define next (masters-next its))
  (if next
      ;; the master page of the first page has one page, and what it says of all of its pages is of this one, if it says nothing of the first
      (append (let ([all (in (masters-first its))])
                (for*/list ([kind (in-list '(header footer))]
                            [s (in-value (for*/or ([type (in-list '(first default))]) (findf (lambda (s) (and (eq? (file-story-kind s) kind) (eq? (file-story-type s) type))) all)))] #:when s)
                  (struct-copy file-story s [type 'first])))
              (filter (lambda (s) (not (eq? (file-story-type s) 'first))) (in next)))
      (let ([all (in (masters-first its))])
        (append all
                (for*/list ([type (in-list '(first even))] #:when (ormap (lambda (s) (eq? (file-story-type s) type)) all)
                            [kind (in-list '(header footer))] #:unless (ormap (lambda (s) (and (eq? (file-story-kind s) kind) (eq? (file-story-type s) type))) all)
                            [s (in-list all)] #:when (and (eq? (file-story-kind s) kind) (eq? (file-story-type s) 'default)))
                  (struct-copy file-story s [type type] [borrowed? #t]))))))
;; One as a text of its own, so that it is read and written as the text is. It comes first, so that its elements have the same numbers whatever styles there are.
(define (story-root e styles)
  (x 'office:document-content '()
     (list* (x 'office:body '() (list (x 'office:text '() (x-kids e))))
            (filter values (list (element styles 'office:font-face-decls) (or (element styles 'office:automatic-styles) (x 'office:automatic-styles '() '())))))))
;; Lists would count with those of the text, and notes and tracked changes have no place there: one with these is only shown.
(define (story-locked? e)
  (for/or ([k (in-list (x-elements e))])
    (or (and (memq (x-name k) '(text:list text:section text:tracked-changes text:note office:annotation style:region-left style:region-center style:region-right text:table-of-content)) #t) (story-locked? k))))

(define (layout-of master styles)
  (define layouts (element styles 'office:automatic-styles))
  (and master layouts (findf (lambda (e) (and (eq? (x-name e) 'style:page-layout) (equal? (x-attr e 'style:name) (x-attr master 'style:page-layout-name)))) (x-elements layouts))))
;; How high the header or the footer is with the space to the text, in points; 0 where there is none.
(define (story-height master layout header?)
  (define there? (and master (for/or ([e (in-list (x-elements master))]) (and (eq? (x-name e) (if header? 'style:header 'style:footer)) (not (equal? (x-attr e 'style:display) "false"))))))
  (define its (and there? layout (element layout (if header? 'style:header-style 'style:footer-style) 'style:header-footer-properties)))
  (define (length name) (or (and its (points (x-attr its name))) 0))
  ;; a line of text at least
  (if there? (max (length 'fo:min-height) (length 'svg:height) (+ 12 (length (if header? 'fo:margin-bottom 'fo:margin-top)))) 0))

;; The page of the text: that of its master page.
(define (page-of master styles)
  (define layout (layout-of master styles))
  (define its (and layout (element layout 'style:page-layout-properties)))
  (define (length name usual) (let ([v (and its (points (x-attr its name)))]) (if (and v (<= 0 v 20000)) v usual)))
  (define margin (or (and its (points (x-attr its 'fo:margin))) 56.7))
  (define (side name) (length (string->symbol (format "fo:margin-~a" name)) margin))
  (x 'w:sectPr '()
     (list (x 'w:pgSz (append (list (cons 'w:w (twips (length 'fo:page-width 595.3))) (cons 'w:h (twips (length 'fo:page-height 841.9))))
                              (if (and its (equal? (x-attr its 'style:print-orientation) "landscape")) '((w:orient . "landscape")) '())) '())
           (x 'w:pgMar (list (cons 'w:top (twips (+ (side "top") (story-height master layout #t)))) (cons 'w:right (twips (side "right")))
                             (cons 'w:bottom (twips (+ (side "bottom") (story-height master layout #f)))) (cons 'w:left (twips (side "left")))
                             (cons 'w:header (twips (side "top"))) (cons 'w:footer (twips (side "bottom"))) '(w:gutter . "0")) '()))))

;; ---- words only -------------------------------------------------------------------------------------

;; The words of a note or a comment.
(define (words-in elements) (string-trim (string-join (map words-of (paragraphs-in elements)) "\n")))
(define (words-of e)
  (define out (open-output-string))
  (let say ([e e])
    (for ([k (in-list (x-kids e))])
      (cond [(string? k) (write-string (regexp-replace* #px"[ \t\r\n\f\v]+" k " ") out)]
            [(not (x? k)) (void)]
            [else (case (x-name k)
                    [(text:s) (write-string (make-string (count-of (x-attr k 'text:c) 1 100) #\space) out)]
                    [(text:tab text:line-break) (write-string " " out)]
                    [(text:note office:annotation) (void)]
                    [else (say k)])])))
  (get-output-string out))
