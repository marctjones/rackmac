#lang racket/base
;; What a paragraph of the .docx document in memory is to look like, said so that two paragraphs that show the same are equal?, and with all that from-word.rkt needs to
;; write one (docs/RTF.md). Looks have the names and values that looks.rkt gives those of a file.
(require racket/contract/base racket/list racket/string "../rackmac-docx/package.rkt" "../rackmac-docx/xml.rkt" (only-in "as-word.rkt" paragraph-id) "looks.rkt" "read.rkt")
(provide
 (struct-out side) (struct-out wanted)
 (contract-out
  [side-of (-> rtf? pkg? (-> string? any) side?)]              ; cannot: says why something cannot be written
  [story-side (-> side? string? side?)]                        ; for what is in this part, such as a header
  [wanted-in (-> side? x? wanted?)]                            ; of a w:p
  [style-wanted (-> side? string? (values hash? hash?))]       ; the look of a style's paragraphs and that of their letters
  [style-named (-> side? string? (or/c #f x?))]
  [note-in (-> side? x? (or/c #f x?))]                         ; the note that a reference is for
  [comment-in (-> side? string? (or/c #f (cons/c x? any/c)))]  ; and what the document says of it elsewhere
  [part-at (-> side? string? any)]                             ; id -> bytes, or #f
  [root-at (-> side? string? (or/c #f x?))]                      ; id -> the outermost element of a part
  [kid (-> any/c symbol? (or/c #f x?))]
  [val (-> any/c symbol? (or/c #f string?))]
  [int (-> any/c (or/c #f exact-integer?))]
  [named? (->* (any/c) () #:rest (listof symbol?) boolean?)]
  [minute (-> string? string?)]))

;; links: id -> where it goes, of the part that is read
(struct side (file package cannot root path links styles-root styles numbering footnotes endnotes comments extended settings looks))
;; source: the number of the unit that it is or was made of, or #f. own?: whether it is that unit. style: an id or #f. number: (cons numId level) or #f. listed?: the look of the paragraph
;; and that of its end, with the number of the file's look. section: a w:sectPr or #f.
;; items: what is in it, a list of
;;   (list 'text string look-number look)
;;   (list 'thing n x look-number look more)     n: its number in the file or #f. look-number: also #f for one that is in no run. more: what else it says, such as the note's words
;;   (list 'span n kind to items)                kind: 'link or 'field. to: where it goes, or what it says
(struct wanted (source own? style number look end-look-number end-look section items) #:transparent)

(define (kid e name) (and e (x-kid e name)))
(define (val e name) (let ([k (kid e name)]) (and k (x-attr k 'w:val))))
(define (int s) (let ([n (and (string? s) (string->number s 10))]) (and (rational? n) (inexact->exact (round n)))))
(define (named? e . names) (and (x? e) (memq (x-name e) names) #t))
(define (on? e) (not (member (x-attr e 'w:val) '("0" "false" "off"))))
(define (minute s) (let ([m (regexp-match #px"^(\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2})" (or s ""))]) (if m (string-append (cadr m) ":00Z") "1900-01-01T00:00:00Z")))

(define (links-at p path) (for/hash ([r (in-list (part-rels p path))]) (values (rel-id r) (rel-target r))))
(define (side-of r p cannot)
  (define path "word/document.xml")
  (define rels (part-rels p path))
  (define (root type)
    (define its (findf (lambda (r) (string-suffix? (or (rel-type r) "") (string-append "/" type))) rels))
    (define xd (and its (package-xdoc p (resolve-target path (rel-target its)))))
    (and xd (xdoc-root xd)))
  (define (by e name attribute) (for/hash ([k (in-list (if e (x-kids-named e name) '()))]) (values (x-attr k attribute) k)))
  (define extended (by (root "commentsExtended") 'w15:commentEx 'w15:paraId))
  (side r p cannot (xdoc-root (package-xdoc p path)) path (links-at p path) (root "styles") (by (root "styles") 'w:style 'w:styleId) (root "numbering") (by (root "footnotes") 'w:footnote 'w:id) (by (root "endnotes") 'w:endnote 'w:id)
        (by (root "comments") 'w:comment 'w:id) extended (root "settings") (make-hash)))
(define (story-side s path) (struct-copy side s [path path] [links (links-at (side-package s) path)]))
(define (root-at s id)
  (define target (hash-ref (side-links s) id #f))
  (define xd (and target (package-xdoc (side-package s) (resolve-target (side-path s) target))))
  (and xd (xdoc-root xd)))
(define (part-at s id)
  (define target (hash-ref (side-links s) id #f))
  (define its (and target (package-ref (side-package s) (resolve-target (side-path s) target))))
  (and (bytes? its) its))
(define (style-named s id) (hash-ref (side-styles s) id #f))
(define (note-in s e) (hash-ref (if (named? e 'w:footnoteReference) (side-footnotes s) (side-endnotes s)) (x-attr e 'w:id "") #f))
(define (comment-in s id)
  (define c (hash-ref (side-comments s) id #f))
  (define last-paragraph (and c (let ([ps (x-kids-named c 'w:p)]) (and (pair? ps) (last ps)))))
  (and c (cons c (and last-paragraph (hash-ref (side-extended s) (x-attr last-paragraph 'w14:paraId "") #f)))))

;; ---- looks ------------------------------------------------------------------------------------------

(define (style-wanted s id)
  (define found
    (hash-ref! (side-looks s) id
               (lambda ()
                 (define e (style-named s id))
                 (define based (and e (val e 'w:basedOn)))
                 (hash-set! (side-looks s) id (cons usual-paragraph (usual-letters (side-file s))))        ; for one that is based on itself
                 (define-values (paragraph letters) (if (and based (not (equal? based id))) (style-wanted s based) (values usual-paragraph (usual-letters (side-file s)))))
                 (cons (paragraph-over paragraph (kid e 'w:pPr)) (letters-over s letters (kid e 'w:rPr))))))
  (values (car found) (cdr found)))
(define highlights
  (hash "yellow" "FFFF00" "green" "00FF00" "cyan" "00FFFF" "magenta" "FF00FF" "blue" "0000FF" "red" "FF0000" "darkBlue" "000080" "darkCyan" "008080" "darkGreen" "008000"
        "darkMagenta" "800080" "darkRed" "800000" "darkYellow" "808000" "darkGray" "808080" "lightGray" "C0C0C0" "black" "000000" "white" "FFFFFF"))
(define (color s) (and s (regexp-match? #px"^[0-9A-Fa-f]{6}$" s) (string-upcase s)))

;; A look with what a w:rPr says over it.
(define (letters-over s look rpr)
  (define with-style
    (let* ([id (val rpr 'w:rStyle)] [e (and id (style-named s id))])
      (if e (letters-over s (let ([based (val e 'w:basedOn)]) (if (and based (not (equal? based id)) (style-named s based)) (letters-over s look (kid (style-named s based) 'w:rPr)) look)) (kid e 'w:rPr)) look)))
  (define marked (kid rpr 'w:highlight))
  (define unchecked (kid rpr 'w:noProof))
  (define said
    (for/fold ([look with-style]) ([e (in-list (if rpr (x-elements rpr) '()))])
      (define v (x-attr e 'w:val))
      (define (set key value) (hash-set look key value))
      (case (x-name e)
        [(w:rFonts) (let ([f (or (x-attr e 'w:ascii) (x-attr e 'w:hAnsi))]) (if f (set 'font f) look))]
        [(w:b) (set 'bold (on? e))] [(w:i) (set 'italic (on? e))] [(w:caps) (set 'caps (on? e))] [(w:smallCaps) (set 'small-caps (on? e))] [(w:strike w:dstrike) (set 'strike (on? e))]
        [(w:lang) (if v (set 'language (and (not (string=? v "")) v)) look)]
        [(w:vanish) (set 'hidden (on? e))] [(w:color) (set 'color (color v))] [(w:sz) (if (int v) (set 'size (int v)) look)] [(w:u) (set 'underline (not (equal? v "none")))]
        [(w:shd) (set 'fill (color (x-attr e 'w:fill)))] [(w:vertAlign) (set 'position (and (member v '("superscript" "subscript")) v))]
        [(w:rPrChange) ((side-cannot s) "a tracked change of how letters look can only be kept in a .docx file. Turn off Track Changes, and then change them")]
        [else look])))
  (define new (if (and unchecked (on? unchecked)) (hash-set said 'language "zxx") said))
  (if marked (if (equal? (x-attr marked 'w:val) "none") new (hash-set new 'fill (hash-ref highlights (x-attr marked 'w:val) #f))) new))

(define (paragraph-over look ppr)
  (for/fold ([look look]) ([e (in-list (if ppr (x-elements ppr) '()))])
    (define v (x-attr e 'w:val))
    (define (set key value) (hash-set look key value))
    (define (numbers l) (for*/fold ([look look]) ([p (in-list l)] [n (in-value (int (x-attr e (cdr p))))] #:when n) (hash-set look (car p) n)))
    (case (x-name e)
      [(w:keepNext) (set 'keep-next (on? e))] [(w:keepLines) (set 'keep-lines (on? e))] [(w:pageBreakBefore) (set 'page-before (on? e))] [(w:contextualSpacing) (set 'contextual (on? e))]
      [(w:shd) (set 'shading (color (x-attr e 'w:fill)))]
      [(w:jc) (set 'align (case v [("center") "center"] [("right" "end") "right"] [("both" "distribute") "both"] [else "left"]))]
      [(w:outlineLvl) (set 'outline (let ([n (int v)]) (and n (<= 0 n 8) n)))]
      [(w:spacing)
       (define its (numbers '((before . w:before) (after . w:after))))
       (define line (int (x-attr e 'w:line)))
       (if line (hash-set its 'line (list line (x-attr e 'w:lineRule "auto"))) its)]
      [(w:ind)
       (define its (numbers '((left . w:start) (left . w:left) (right . w:end) (right . w:right) (first . w:firstLine))))
       (define hanging (int (x-attr e 'w:hanging)))
       (if hanging (hash-set its 'first (- hanging)) its)]
      [(w:tabs)
       (define now
         (for/fold ([all (hash-ref look 'tabs)]) ([t (in-list (x-kids-named e 'w:tab))])
           (define at (int (x-attr t 'w:pos)))
           (define others (filter (lambda (o) (not (eqv? (car o) at))) all))
           (define leader (x-attr t 'w:leader))
           (cond [(or (not at) (equal? (x-attr t 'w:val) "clear")) others]
                 [else (cons (list at (let ([kind (x-attr t 'w:val)]) (case kind [("start" "num" #f) "left"] [("end") "right"] [else kind])) (and leader (not (equal? leader "none")) (if (equal? leader "middleDot") "dot" leader))) others)])))
       (set 'tabs (sort now < #:key car))]
      [(w:pBdr)
       (set 'borders
            (for*/list ([name (in-list '(top left bottom right between))]
                        [b (in-value (let ([new (kid e (string->symbol (format "w:~a" name)))])
                                       (cond [(not new) (assq name (hash-ref look 'borders))]
                                             [(member (x-attr new 'w:val) '("nil" "none")) #f]
                                             [else (list name (x-attr new 'w:val "single") (or (int (x-attr new 'w:sz)) 4) (color (x-attr new 'w:color)) (or (int (x-attr new 'w:space)) 0))])))]
                        #:when b)
              b))]
      [else look])))

;; ---- a paragraph ------------------------------------------------------------------------------------

(define (level-of s number)            ; the w:pPr of its list's level
  (define (by e name attribute value) (and e (for/first ([k (in-list (x-kids-named e name))] #:when (equal? (x-attr k attribute) value)) k)))
  (define its (by (side-numbering s) 'w:num 'w:numId (car number)))
  (define level (number->string (cdr number)))
  (kid (or (kid (by its 'w:lvlOverride 'w:ilvl level) 'w:lvl) (by (and its (by (side-numbering s) 'w:abstractNum 'w:abstractNumId (val its 'w:abstractNumId))) 'w:lvl 'w:ilvl level)) 'w:pPr))

(define (wanted-in s p)
  (define cannot (side-cannot s))
  (define ppr (kid p 'w:pPr))
  (define style (val ppr 'w:pStyle))
  (define-values (style-paragraph style-letters) (style-wanted s (or style "s0")))
  (define numbering (kid ppr 'w:numPr))
  (define num (val numbering 'w:numId))
  (define number (and num (not (equal? num "0")) (cons num (min 8 (or (int (val numbering 'w:ilvl)) 0)))))
  (when (kid ppr 'w:pPrChange) (cannot "a tracked change of how a paragraph looks can only be kept in a .docx file. Turn off Track Changes, and then change it"))
  (define look (paragraph-over (if number (paragraph-over style-paragraph (level-of s number)) style-paragraph) ppr))
  (define (person e) (list (x-attr e 'w:author "") (minute (x-attr e 'w:date ""))))
  (define (its-number e) (int (x-attr e 'rtf:n)))
  (define (letters rpr inserted deleted)
    (define look (letters-over s style-letters rpr))
    (values (int (val rpr 'rtf:look)) (hash-set* look 'inserted inserted 'deleted deleted)))
  (define (one-thing e in-run? number look more) (list 'thing (its-number e) e (and in-run? number) look more))
  (define (items-of kids inserted deleted)
    (append*
     (for/list ([k (in-list (simple-fields (filter x? kids)))])
       (define (bare [more #f]) (list (one-thing k #f #f #f more)))
       (case (x-name k)
         [(w:pPr w:lastRenderedPageBreak) '()]
         [(w:r) (run-items k inserted deleted)]
         [(w:ins w:moveTo) (items-of (x-kids k) (person k) deleted)]
         [(w:del w:moveFrom) (items-of (x-kids k) inserted (person k))]
         [(w:smartTag) (items-of (x-kids k) inserted deleted)]
         [(w:hyperlink)
          (define to (string-append (hash-ref (side-links s) (x-attr k 'r:id "") "") (let ([a (x-attr k 'w:anchor)]) (if a (string-append "#" a) ""))))
          (list (list 'span (its-number k) 'link to (together (items-of (x-kids k) inserted deleted))))]
         [(w:fldSimple) (list (list 'span (its-number k) 'field (x-attr k 'w:instr "") (together (items-of (x-kids k) inserted deleted))))]
         ;; one without a number is only a mark of the program for its own use
         [(w:proofErr) (if (its-number k) (bare) '())]
         [(w:bookmarkStart w:bookmarkEnd) (bare)]
         [(w:commentRangeStart w:commentRangeEnd) (bare (and (comment-in s (x-attr k 'w:id "")) #t))]
         [else (cannot "it has a part of a kind that is only in .docx files")]))))
  (define (run-items r inserted deleted)
    (define-values (n look) (letters (kid r 'w:rPr) inserted deleted))
    (define (text s) (list (list 'text s n look)))
    (append*
     (for/list ([i (in-list (x-elements r))])
       (case (x-name i)
         [(w:rPr w:annotationRef w:lastRenderedPageBreak) '()]
         [(w:t w:delText) (text (x-text i))]
         [(w:tab) (text "\t")] [(w:cr) (text "\n")] [(w:br) (text (case (x-attr i 'w:type) [("page") "\f"] [("column") "\v"] [else "\n"]))]
         [(w:noBreakHyphen) (text "\u2011")] [(w:softHyphen) (text "\u00AD")]
         [(w:footnoteRef w:endnoteRef) (list (one-thing i #t n look #f))]
         [(w:footnoteReference w:endnoteReference) (list (one-thing i #t n look (note-in s i)))]
         [(w:commentReference) (list (one-thing i #t n look (comment-in s (x-attr i 'w:id ""))))]
         [(w:drawing w:object w:pict) (list (one-thing i #t n look #f))]
         [(w:fldChar w:instrText w:delInstrText) (cannot "a field of this kind can only be put in a .docx file")]
         [else (cannot "it has a part of a kind that is only in .docx files")]))))
  (define rpr (kid ppr 'w:rPr))
  (define-values (n end-look) (letters rpr (let ([i (kid rpr 'w:ins)]) (and i (person i))) (let ([d (kid rpr 'w:del)]) (and d (person d)))))
  (define source (its-number p))
  (wanted source (and source (equal? (x-attr p 'w14:paraId) (paragraph-id source))) style number look n end-look (kid ppr 'w:sectPr) (together (items-of (x-kids p) #f #f))))

;; Letters beside each other that look the same are one item.
(define (together items)
  (reverse
   (for/fold ([out '()]) ([i (in-list items)])
     (cond [(and (eq? (car i) 'text) (string=? (second i) "")) out]
           [(and (pair? out) (eq? (car i) 'text) (eq? (car (car out)) 'text) (equal? (cddr i) (cddr (car out)))) (cons (list* 'text (string-append (second (car out)) (second i)) (cddr i)) (cdr out))]
           [else (cons i out)]))))

;; A field that is in runs, from a mark for its beginning to one for its end, as one element with its result in it.
(define (simple-fields kids)
  (define (mark r) (and (named? r 'w:r) (let ([c (kid r 'w:fldChar)]) (and c (x-attr c 'w:fldCharType)))))
  (let loop ([kids kids])
    (cond
      [(null? kids) '()]
      [(equal? (mark (car kids)) "begin")
       ;; code and result, each the last first
       (let next ([l (cdr kids)] [depth 0] [code '()] [result #f])
         (cond
           [(null? l) (cons (car kids) (loop (cdr kids)))]
           [else
            (define r (car l))
            (define kind (mark r))
            (define (go depth) (if result (next (cdr l) depth code (cons r result)) (next (cdr l) depth (cons r code) #f)))
            (cond
              [(equal? kind "begin") (go (add1 depth))]
              [(and (equal? kind "end") (> depth 0)) (go (sub1 depth))]
              [(equal? kind "end")
               (define said (string-append* (append* (for/list ([c (in-list (reverse code))]) (map x-text (x-kids-named c 'w:instrText))))))
               (cons (x 'w:fldSimple (list (cons 'w:instr (string-trim said))) (loop (reverse (or result '())))) (loop (cdr l)))]
              [(and (equal? kind "separate") (= depth 0)) (next (cdr l) depth code '())]
              [else (go depth)])]))]
      [else (cons (car kids) (loop (cdr kids)))])))
