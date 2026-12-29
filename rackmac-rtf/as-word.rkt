#lang racket/base
;; An RTF file as a .docx document that is only ever in memory, so that Rackmac's one editor of documents shows and changes both (docs/RTF.md). from-word.rkt puts what
;; was changed back into the file.
;;
;; The .docx document says of what is in it where in the file it was, in names that no .docx document has:
;;   rtf:n      an attribute. Of a paragraph: the number of its unit. Of a table's row or cell, a section, and all else: its own number (blocks.rkt)
;;   rtf:look   an element of w:rPr: which of the file's looks of letters it was, by its place in `made-looks`
;;   rtf:glued  of a part that is only shown, since a field goes on over the ends of its paragraphs: the numbers of its first and its last unit
;; Editing leaves these alone, as it does all that it does not know. A paragraph that is made of another takes them along, so a paragraph is the unit itself only when its
;; w14:paraId says the same number. What has no place in a .docx document is a w:proofErr with its number, which shows nothing. The file itself is in the .docx document too.
(require racket/contract/base racket/list racket/string "../rackmac-docx/made-of.rkt" "../rackmac-docx/office-file.rkt" (only-in "../rackmac-docx/package.rkt" package->bytes pkg?) "../rackmac-docx/xml.rkt"
         (only-in "../rackmac-svg/main.rkt" drawing-ending)         "blocks.rkt" "looks.rkt" "read.rkt" "words.rkt")
(provide
 (contract-out
  [rtf->word (-> bytes? bytes?)]                               ; or exn:fail:user
  ;; for from-word.rkt. looks: number -> entries of letters
  [struct made ([package pkg?] [file rtf?] [parts parts?] [looks hash?])]
  [make (-> bytes? made?)]
  [paragraph-id (-> exact-nonnegative-integer? string?)]
  [row-edges (-> table-row? (listof exact-integer?))]          ; the left edge of each cell, and the right one of the last
  [link-of (-> string? (or/c #f string?))]                     ; where a field's instruction goes: an address, or "#name"
  [note-letters (-> entries? list?)]
  [page-numbers (-> rtf? section? hash?)]))                    ; in twips: width height top bottom left right header footer

(struct made (package file parts looks))
(define w-space "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define spaces
  (list (cons 'xmlns:w w-space) (cons 'xmlns:r office) '(xmlns:rtf . "urn:rackmac:rtf") '(xmlns:w14 . "http://schemas.microsoft.com/office/word/2010/wordml")
        '(xmlns:w15 . "http://schemas.microsoft.com/office/word/2012/wordml") '(xmlns:a . "http://schemas.openxmlformats.org/drawingml/2006/main")
        '(xmlns:pic . "http://schemas.openxmlformats.org/drawingml/2006/picture") '(xmlns:wp . "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing")
        '(xmlns:wps . "http://schemas.microsoft.com/office/word/2010/wordprocessingShape")))
(define most-picture-bytes (* 256 1024 1024))        ; of all pictures of a file together
(define most-columns 200)
(define word-levels 9)

(define (rtf->word bytes) (package->bytes (made-package (make bytes))))

(define (digits n) (number->string n))
(define (paragraph-id n) (let ([s (string-upcase (number->string (add1 n) 16))]) (string-append (make-string (max 0 (- 8 (string-length s))) #\0) s)))
(define (item name value) (x name (list (cons 'w:val value)) '()))
(define (switch name on?) (item name (if on? "1" "0")))
(define (text s) (x 'w:t '((xml:space . "preserve")) (list s)))

;; ---- looks ------------------------------------------------------------------------------------------

;; What is another than in `base`, as elements of w:rPr.
(define (letters->elements look base)
  (define (its key) (hash-ref look key))
  (for/list ([key (in-list '(font bold italic caps small-caps strike hidden color size underline fill position language))]
             #:unless (equal? (its key) (hash-ref base key)))
    (define v (its key))
    (case key
      [(font) (x 'w:rFonts (list (cons 'w:ascii v) (cons 'w:hAnsi v) (cons 'w:cs v)) '())]
      [(bold) (switch 'w:b v)] [(italic) (switch 'w:i v)] [(caps) (switch 'w:caps v)] [(small-caps) (switch 'w:smallCaps v)] [(strike) (switch 'w:strike v)] [(hidden) (switch 'w:vanish v)]
      [(color) (item 'w:color (or v "auto"))]
      [(size) (item 'w:sz (digits v))]
      [(underline) (item 'w:u (if v "single" "none"))]
      [(fill) (x 'w:shd (list '(w:val . "clear") '(w:color . "auto") (cons 'w:fill (or v "auto"))) '())]
      [(position) (item 'w:vertAlign (or v "baseline"))]
      [else (item 'w:lang (or v ""))])))        ; one that is not known here is not that of the style either

;; The same for w:pPr. listed?: whether it is an item, whose list has indents of its own, which it does not follow.
(define (paragraph->elements look base #:listed? [listed? #f] #:number [number #f])
  (define (its key) (hash-ref look key))
  (define (other? . keys) (for/or ([key (in-list keys)]) (not (equal? (its key) (hash-ref base key)))))
  (define tabs
    (let* ([now (its 'tabs)] [before (hash-ref base 'tabs)] [new (filter (lambda (t) (not (member t before))) now)] [gone (filter (lambda (t) (not (assv (car t) now))) before)])
      (append (for/list ([t (in-list gone)]) (x 'w:tab (list '(w:val . "clear") (cons 'w:pos (digits (car t)))) '()))
              (for/list ([t (in-list new)]) (x 'w:tab (append (list (cons 'w:val (second t)) (cons 'w:pos (digits (first t)))) (if (third t) (list (cons 'w:leader (third t))) '())) '())))))
  (filter values
          (list (and (other? 'keep-next) (switch 'w:keepNext (its 'keep-next)))
                (and (other? 'keep-lines) (switch 'w:keepLines (its 'keep-lines)))
                (and (other? 'page-before) (switch 'w:pageBreakBefore (its 'page-before)))
                number
                (and (other? 'borders)
                     (x 'w:pBdr '()
                        (for*/list ([side (in-list '(top left bottom right between))] [b (in-value (assq side (its 'borders)))] #:when (or b (assq side (hash-ref base 'borders))))
                          (x (string->symbol (format "w:~a" side))
                             (if b (list (cons 'w:val (second b)) (cons 'w:sz (digits (third b))) (cons 'w:space (digits (fifth b))) (cons 'w:color (or (fourth b) "auto"))) '((w:val . "nil"))) '()))))
                (and (other? 'shading) (x 'w:shd (list '(w:val . "clear") '(w:color . "auto") (cons 'w:fill (or (its 'shading) "auto"))) '()))
                (and (pair? tabs) (x 'w:tabs '() tabs))
                (and (other? 'before 'after 'line)
                     (x 'w:spacing (append (if (other? 'before) (list (cons 'w:before (digits (its 'before)))) '()) (if (other? 'after) (list (cons 'w:after (digits (its 'after)))) '())
                                           (if (other? 'line) (list (cons 'w:line (digits (first (its 'line)))) (cons 'w:lineRule (second (its 'line)))) '())) '()))
                (and (or listed? (other? 'left 'right 'first))
                     (x 'w:ind (append (if (or listed? (other? 'left)) (list (cons 'w:left (digits (its 'left)))) '()) (if (other? 'right) (list (cons 'w:right (digits (its 'right)))) '())
                                       (if (or listed? (other? 'first)) (list (cons 'w:hanging (digits (- (its 'first))))) '())) '()))
                (and (other? 'contextual) (switch 'w:contextualSpacing (its 'contextual)))
                (and (other? 'align) (item 'w:jc (its 'align)))
                (and (other? 'outline) (item 'w:outlineLvl (digits (or (its 'outline) 9)))))))

(define (style-id n) (string-append "s" (digits n)))
(define (styles-xml r)
  (define all (sort (filter (lambda (s) (eq? (style-kind s) 'paragraph)) (hash-values (rtf-styles r))) < #:key style-number))
  (define known (map style-number all))
  (define usual (usual-letters r))
  (define normal (x 'w:style '((w:type . "paragraph") (w:default . "1") (w:styleId . "s0")) (list (item 'w:name "Normal"))))
  (x 'w:styles (list (cons 'xmlns:w w-space))
     (append
      (list (x 'w:docDefaults '()
               (list (x 'w:rPrDefault '() (list (x 'w:rPr '() (let ([f (hash-ref usual 'font)]) (list (x 'w:rFonts (list (cons 'w:ascii f) (cons 'w:hAnsi f) (cons 'w:cs f)) '()) (item 'w:sz "24"))))))
                     (x 'w:pPrDefault '() (list (x 'w:pPr '() '()))))))
      (if (memv 0 known) '() (list normal))
      (for/list ([s (in-list all)])
        (define n (style-number s))
        (define-values (paragraph letters) (style-looks r n))
        (x 'w:style (append '((w:type . "paragraph")) (if (zero? n) '((w:default . "1")) '()) (list (cons 'w:styleId (style-id n))))
           (append (list (item 'w:name (cond [(not (string=? (style-name s) "")) (style-name s)] [(zero? n) "Normal"] [else (format "Style ~a" n)])))
                   (if (and (style-next s) (not (eqv? (style-next s) n)) (memv (style-next s) known)) (list (item 'w:next (style-id (style-next s)))) '())
                   (list (x 'w:pPr '() (paragraph->elements paragraph usual-paragraph)) (x 'w:rPr '() (letters->elements letters usual)))))))))

;; ---- lists ------------------------------------------------------------------------------------------

(define (number-format n) (case n [(0) "decimal"] [(1) "upperRoman"] [(2) "lowerRoman"] [(3) "upperLetter"] [(4) "lowerLetter"] [(5) "ordinal"] [(22) "decimalZero"] [(23) "bullet"] [(255) "none"] [else "decimal"]))
;; The letters of a label. A sign from a font of signs is the one of Unicode that looks like it, or a plain bullet.
(define (plain-signs s)
  (list->string
   (for/list ([c (in-string s)])
     (define n (char->integer c))
     (cond [(<= #xE000 n #xF8FF) (case (bitwise-and n #xFF) [(#xA7) #\u25AA] [(#xD8 #xE0) #\u2192] [(#xFC) #\u2713] [(#x2D) #\u2013] [(#x6F) #\u25CB] [(#xA8) #\u25A1] [else #\u2022])]
           [else c]))))
(define (level-element i format start label follow left first)
  (x 'w:lvl (list (cons 'w:ilvl (digits i)))
     (append (list (item 'w:start (digits (max 0 (min 32767 start)))) (item 'w:numFmt format))
             (case follow [(1) (list (item 'w:suff "space"))] [(2) (list (item 'w:suff "nothing"))] [else '()])
             (list (item 'w:lvlText label) (item 'w:lvlJc "left") (x 'w:pPr '() (list (x 'w:ind (list (cons 'w:left (digits left)) (cons 'w:hanging (digits (- first)))) '())))))))
(define (level->word r l i)
  (define p (paragraph-look r (list-level-paragraph l)))
  (define bullet? (eqv? (list-level-format l) 23))
  (define label
    (string-append* (for/list ([c (in-string (list-level-text l))])
                      (define n (char->integer c))
                      (cond [(< n word-levels) (if bullet? "" (format "%~a" (add1 n)))] [else (plain-signs (string c))]))))
  (level-element i (number-format (list-level-format l)) (list-level-start l) (if (and bullet? (string=? (string-trim label) "")) "\u2022" label) (list-level-follow l) (hash-ref p 'left) (hash-ref p 'first)))

;; A list as programs before Word 97 and WordPad say it, in the paragraph itself: (values level kind start before after).
(define (old-list r g)
  (define words (reverse (filter entry? (group-items g))))
  (define (its name) (number-of words name))
  (define (letters name) (let ([i (findf (lambda (i) (and (group? i) (ormap (lambda (e) (and (entry? e) (eq? (entry-name e) name))) (group-items i)))) (group-items g))]) (if i (group-words (rtf-bytes r) i) "")))
  (define kind (cond [(entry-named words 'pnlvlblt) 'bullet] [(entry-named words 'pnlvlcont) 'none] [(for/first ([e (in-list words)] #:when (memq (entry-name e) '(pndec pncard pnord pnordt pnucrm pnlcrm pnucltr pnlcltr))) (entry-name e))] [else 'pndec]))
  (define text (letters 'pntxtb))
  (list (max 0 (min 8 (sub1 (or (its 'pnlvl) 1)))) kind (or (its 'pnstart) 1) text (letters 'pntxta)))

;; ---- fields -----------------------------------------------------------------------------------------

(define (link-of instruction)
  (define m (regexp-match #px"^(?i:HYPERLINK)\\s+(.*)$" instruction))
  (cond
    [(not m) #f]
    [else
     (define place (let ([p (regexp-match #px"\\\\l\\s+(?:\"([^\"]*)\"|([^\\s\"]+))" (second m))]) (and p (or (second p) (third p)))))
     (define to (let ([a (regexp-match #px"^(?:\"([^\"]*)\"|([^\\s\"\\\\]\\S*))" (second m))]) (and a (or (second a) (third a)))))
     (define all (string-append (or to "") (if (and place (not (string=? place ""))) (string-append "#" place) "")))
     (and (not (string=? all "")) all)]))

(define (note-letters entries) (map (lambda (e) (list (entry-name e) (entry-number e) (entry-prefix e))) entries))

;; ---- pages ------------------------------------------------------------------------------------------

(define (page-numbers r s)
  (define all (rtf-words r))
  (define (its own whole usual most) (let ([v (or (number-of (section-entries s) own) (and whole (hash-ref all whole #f)) usual)]) (if (<= 0 (abs v) most) (abs v) usual)))
  (hasheq 'width (max 1 (its 'pgwsxn 'paperw 12240 31680)) 'height (max 1 (its 'pghsxn 'paperh 15840 31680)) 'top (its 'margtsxn 'margt 1440 20000) 'bottom (its 'margbsxn 'margb 1440 20000)
          'left (its 'marglsxn 'margl 1800 20000) 'right (its 'margrsxn 'margr 1800 20000) 'header (its 'headery #f 720 20000) 'footer (its 'footery #f 720 20000)))

(define (row-edges w)
  (define left (or (number-of (table-row-entries w) 'trleft) 0))
  (define-values (all _x)
    (for/fold ([all (list left)] [x left]) ([c (in-list (table-row-cells w))])
      (define d (table-cell-definition c))
      ;; a cell that is not wider than nothing is not there for a grid
      (define right (let ([r (if d (max -31680 (min 63360 (cell-definition-right d))) (+ x 1440))]) (if (> r (+ x 20)) r (+ x 20))))
      (values (cons right all) right)))
  (reverse all))

;; ---- the document -----------------------------------------------------------------------------------

(define (make bytes)
  (define r (read-rtf bytes))
  (define its (parts-of r))
  (define number (let ([all (parts-numbers its)]) (lambda (e) (digits (hash-ref all e)))))
  (define (n e) (cons 'rtf:n (number e)))
  (define looks (make-hasheqv))        ; number -> entries
  (define look-numbers (make-hash))
  (define look-memo (make-weak-hasheq))
  (define (look-number entries)
    (or (hash-ref look-memo entries #f)
        (let ([i (hash-ref! look-numbers (note-letters entries) (lambda () (let ([i (hash-count look-numbers)]) (hash-set! looks i entries) i)))]) (hash-set! look-memo entries i) i)))
  (define letters-memo (make-hasheqv))
  (define (letters-of i) (hash-ref! letters-memo i (lambda () (letters-look r (hash-ref looks i)))))

  ;; ---- parts that the document refers to

  (define relation-ids (make-parameter #f))
  (define relations (make-parameter #f))        ; a box: (list id type target external?), the last first. Each header has its own
  (define (relation! type target outside?)
    (hash-ref! (relation-ids) (cons type target)
               (lambda ()
                 (define id (string-append "rId" (digits (add1 (length (unbox (relations)))))))
                 (set-box! (relations) (cons (list id type target outside?) (unbox (relations))))
                 id)))
  (define media '())
  (define picture-bytes 0)
  (define (picture-part! file)
    (define kind (cond [(regexp-match? #rx#"^\211PNG" file) "png"] [(regexp-match? #rx#"^\377\330" file) "jpeg"] [else (or (drawing-ending file) "bmp")]))
    (set! picture-bytes (+ picture-bytes (bytes-length file)))
    (define name (format "media/image~a.~a" (add1 (length media)) kind))
    (set! media (cons (cons name file) media))
    name)

  ;; ---- lists

  (define abstracts '())
  (define nums '())
  (define abstract-ids (make-hasheqv))
  (define (abstract! levels)
    (define id (digits (length abstracts)))
    (set! abstracts (cons (x 'w:abstractNum (list (cons 'w:abstractNumId id)) (cons (item 'w:multiLevelType "multilevel") levels)) abstracts))
    id)
  (for ([o (in-list (sort (hash-values (rtf-overrides r)) < #:key override-number))])
    (define l (hash-ref (rtf-lists r) (override-list-id o) #f))
    (when (and l (positive? (override-number o)))
      (define id (hash-ref! abstract-ids (a-list-id l) (lambda () (abstract! (for/list ([v (in-list (a-list-levels l))] [i (in-naturals)]) (level->word r v i))))))
      (set! nums (cons (x 'w:num (list (cons 'w:numId (digits (override-number o))))
                          (cons (item 'w:abstractNumId id)
                                (for/list ([(level start) (in-hash (override-starts o))]) (x 'w:lvlOverride (list (cons 'w:ilvl (digits level))) (list (item 'w:startOverride (digits (max 0 (min 32767 start)))))))))
                       nums))))
  (define next-number (add1 (for/fold ([m 0]) ([k (in-hash-keys (rtf-overrides r))]) (max m k))))
  (define unit-before                  ; in its text, note or header
    (for*/fold ([h (hasheq)]) ([s (in-hash-keys (parts-blocks its))] [all (in-value (story-units s))] #:when (pair? all)) (for/fold ([h h]) ([a (in-list all)] [b (in-list (cdr all))]) (hash-set h b a))))
  (define last-old #f)                 ; (list bytes number unit), of the old list that the paragraph before is in
  (define (old-number! u e look)
    (define g (entry-number e))
    (define said (subbytes bytes (entry-from e) (entry-to e)))
    (define-values (level kind start before after) (apply values (old-list r g)))
    (define goes-on? (and last-old (equal? (first last-old) said) (eq? (hash-ref unit-before u #f) (third last-old))))
    (define id
      (cond [goes-on? (second last-old)]
            [else
             (define format (case kind [(bullet) "bullet"] [(none) "none"] [(pnucrm) "upperRoman"] [(pnlcrm) "lowerRoman"] [(pnucltr) "upperLetter"] [(pnlcltr) "lowerLetter"] [(pnord) "ordinal"] [else "decimal"]))
             (define label (case kind [(bullet) (let ([s (plain-signs before)]) (if (string=? (string-trim s) "") "\u2022" s))] [(none) ""] [else (string-append before "%1" after)]))
             (define abstract (abstract! (for/list ([i (in-range word-levels)]) (level-element i format start (string-replace label "%1" (string-append "%" (digits (add1 i)))) 0 (hash-ref look 'left) (hash-ref look 'first)))))
             (define new next-number)
             (set! next-number (add1 next-number))
             (set! nums (cons (x 'w:num (list (cons 'w:numId (digits new))) (list (item 'w:abstractNumId abstract))) nums))
             new]))
    (set! last-old (list said id u))
    (and (not (eq? kind 'none)) (num-pr id level)))
  (define (num-pr id level) (x 'w:numPr '() (list (item 'w:ilvl (digits level)) (item 'w:numId (digits id)))))

  ;; ---- notes and comments

  (define notes (make-hasheq))         ; 'footnote or 'endnote -> its elements, the last first
  (define comments '())                ; (list w:comment w15:commentEx), the last first
  ;; the name of a comment in the file -> its thing, for the marks where it begins and ends
  (define named-comments (for/hash ([(_n t) (in-hash (parts-things its))] #:when (and (eq? (thing-kind t) 'comment) (first (thing-data t)))) (values (first (thing-data t)) t)))
  (define change-count 0)
  (define (change-attributes who)
    (set! change-count (add1 change-count))
    (list (cons 'w:id (digits (+ 1000000 change-count))) (cons 'w:author (first who)) (cons 'w:date (second who))))

  ;; ---- a paragraph

  (define (paragraph u locked? #:section [section-element #f])
    (define entries (unit-paragraph u))
    (define style (number-of entries 's))
    (define-values (style-paragraph style-letters) (style-looks r style))
    (define look
      (let ([own (paragraph-look r entries)])
        ;; what a heading is, programs may leave to its style
        (if (entry-named entries 'outlinelevel) own (hash-set own 'outline (hash-ref style-paragraph 'outline)))))
    (define (rpr-of letters)
      (define i (look-number letters))
      (x 'w:rPr '() (append (letters->elements (letters-of i) style-letters) (list (item 'rtf:look (digits i))))))
    (define (run-of letters . items) (x 'w:r '() (cons (rpr-of letters) items)))
    ;; letters that were inserted or deleted while changes were tracked
    (define (changed letters made)
      (define l (letters-of (look-number letters)))
      (define gone (if (hash-ref l 'deleted) (x 'w:del (change-attributes (hash-ref l 'deleted)) (list made)) made))
      (if (hash-ref l 'inserted) (x 'w:ins (change-attributes (hash-ref l 'inserted)) (list gone)) gone))
    (define (deleted? letters) (hash-ref (letters-of (look-number letters)) 'deleted))
    (define (mine t) (if locked? '() (list (n t))))
    (define (put t . items) (changed (thing-look t) (apply run-of (thing-look t) items)))
    (define (hidden t) (if locked? '() (list (x 'w:proofErr (list (n t)) '()))))
    (define (drawing t uri inside #:size [size '(0 0)] #:about [about #f])
      (put t (x 'w:drawing (mine t)
                (list (x 'wp:inline '()
                         (list (x 'wp:extent (list (cons 'cx (digits (* 635 (first size)))) (cons 'cy (digits (* 635 (second size))))) '())
                               (x 'wp:docPr (append (list (cons 'id (number t)) '(name . "")) (if (and about (not (string=? about ""))) (list (cons 'descr about)) '())) '())
                               (x 'a:graphic '() (list (x 'a:graphicData (list (cons 'uri uri)) inside)))))))))
    (define picture-space "http://schemas.openxmlformats.org/drawingml/2006/picture")
    (define (picture t p)
      (define file (second p))
      (cond [(and file (< (+ picture-bytes (bytes-length file)) most-picture-bytes))
             (define name (picture-part! file))
             (drawing t picture-space (list (x 'pic:pic '() (list (x 'pic:blipFill '() (list (x 'a:blip (list (cons 'r:embed (relation! "image" name #f))) '())))))) #:size (list (or (third p) 0) (or (fourth p) 0)) #:about (fifth p))]
            [else (drawing t picture-space '())]))
    (define (one t)                    ; -> inlines
      (case (thing-kind t)
        [(tab) (list (put t (x 'w:tab '() '())))]
        [(line) (list (put t (x 'w:br '() '())))]
        [(page) (list (put t (x 'w:br '((w:type . "page")) '())))]
        [(column) (list (put t (x 'w:br '((w:type . "column")) '())))]
        [(page-number) (list (x 'w:fldSimple (append '((w:instr . "PAGE")) (mine t)) (list (run-of (thing-look t) (text "1")))))]
        [(note-number) (list (put t (x 'w:footnoteRef (mine t) '())))]
        [(bookmark-start) (list (x 'w:bookmarkStart (list* (cons 'w:id (number t)) (cons 'w:name (thing-data t)) (mine t)) '()))]          ; also where nothing can be changed, since a field may name it
        [(bookmark-end) (let ([start (bookmark-of t)]) (if start (list (x 'w:bookmarkEnd (cons (cons 'w:id (number start)) (mine t)) '())) (hidden t)))]
        [(picture) (list (picture t (thing-data t)))]
        [(object)
         (define-values (kind shown) (apply values (thing-data t)))
         (cond [shown (list (picture t shown))]
               [(eq? kind 'object) (list (put t (x 'w:object (mine t) '())))]
               [else (list (drawing t "http://schemas.microsoft.com/office/word/2010/wordprocessingShape" '()))])]
        [(note)
         (define-values (kind s) (values (car (thing-data t)) (cdr (thing-data t))))
         (define-values (note-name mark-name) (if (eq? kind 'footnote) (values 'w:footnote 'w:footnoteReference) (values 'w:endnote 'w:endnoteReference)))
         (unless locked?
           (define its-blocks (blocks (hash-ref (parts-blocks its) s) #f))
           (hash-update! notes kind (lambda (all) (cons (x note-name (list (cons 'w:id (number t)) (n t)) (if (null? its-blocks) (list (x 'w:p '() '())) its-blocks)) all)) '()))
         (list (put t (x mark-name (cons (cons 'w:id (number t)) (mine t)) '())))]
        [(comment-start comment-end)
         (define c (hash-ref named-comments (thing-data t) #f))
         (if (and c (not locked?)) (list (x (if (eq? (thing-kind t) 'comment-start) 'w:commentRangeStart 'w:commentRangeEnd) (list (cons 'w:id (number c)) (n t)) '())) (hidden t))]
        [(comment) (cond [locked? '()] [else (comment! t) (list (x 'w:r '() (list (x 'w:commentReference (list (cons 'w:id (number t)) (n t)) '()))))])]
        [(field-begin field-end) '()]
        [else (hidden t)]))
    (define (inlines items)
      (cond
        [(null? items) '()]
        [(words-item? (car items))
         (define-values (s letters) (values (words-item-string (car items)) (words-item-look (car items))))
         (cons (changed letters (run-of letters (if (deleted? letters) (x 'w:delText '((xml:space . "preserve")) (list s)) (text s)))) (inlines (cdr items)))]
        [(and (eq? (thing-kind (car items)) 'field-begin) (not (field-split? (thing-data (car items)))))
         (define f (thing-data (car items)))
         (define-values (inside others) (splitf-at (cdr items) (lambda (i) (not (and (thing? i) (eq? (thing-kind i) 'field-end) (eq? (thing-data i) f))))))
         (define to (link-of (field-instruction f)))
         (define mark (mine (car items)))
         (define made (inlines inside))
         (append (cond [(not to) (list (x 'w:fldSimple (cons (cons 'w:instr (field-instruction f)) mark) made))]
                       [(string-prefix? to "#") (list (x 'w:hyperlink (cons (cons 'w:anchor (substring to 1)) mark) made))]
                       [else (list (x 'w:hyperlink (cons (cons 'r:id (relation! "hyperlink" to #t)) mark) made))])
                 (inlines (if (pair? others) (cdr others) '())))]
        [else (append (one (car items)) (inlines (cdr items)))]))
    (define old (entry-named entries 'pn))
    (define ls (number-of entries 'ls))
    (define list-there (and ls (positive? ls) (let ([o (hash-ref (rtf-overrides r) ls #f)]) (and o (hash-ref (rtf-lists r) (override-list-id o) #f)))))
    (define number-element
      (cond [list-there (num-pr ls (max 0 (min 8 (or (number-of entries 'ilvl) 0))))]
            [old (old-number! u old look)]
            [else #f]))
    (define mark-letters (letters-of (look-number (unit-letters u))))
    (define mark
      (x 'w:rPr '() (append (for/list ([kind (in-list '(inserted deleted))] [name (in-list '(w:ins w:del))] #:when (hash-ref mark-letters kind)) (x name (change-attributes (hash-ref mark-letters kind)) '()))
                            (x-kids (rpr-of (unit-letters u))))))
    (define ppr
      (x 'w:pPr '() (append (if style (list (item 'w:pStyle (style-id style))) '())
                            (paragraph->elements look style-paragraph #:listed? (and number-element #t) #:number number-element)
                            (list mark)
                            (if section-element (list section-element) '()))))
    (define made (inlines (unit-items u)))
    (x 'w:p (if locked? '() (list (cons 'w14:paraId (paragraph-id (unit-n u))) (cons 'rtf:n (digits (unit-n u))))) (cons ppr made)))

  (define bookmarks                    ; the end of a bookmark -> its beginning
    (let ([starts (make-hash)] [ends (make-hasheq)] [things (parts-things its)])
      (for ([i (in-range (hash-count things))])
        (define t (hash-ref things i))
        (case (thing-kind t) [(bookmark-start) (hash-set! starts (thing-data t) t)] [(bookmark-end) (let ([s (hash-ref starts (thing-data t) #f)]) (when s (hash-remove! starts (thing-data t)) (hash-set! ends t s)))] [else (void)]))
      ends))
  (define (bookmark-of t) (hash-ref bookmarks t #f))

  (define (comment! t)
    (define-values (_name author date s) (apply values (thing-data t)))
    (define its-units (story-units s))
    (define words (map (lambda (u) (string-append* (for/list ([i (in-list (unit-items u))]) (cond [(words-item? i) (words-item-string i)] [(memq (thing-kind i) '(tab line)) " "] [else ""])))) its-units))
    (define last-one (format "7~a" (substring (paragraph-id (string->number (number t))) 1)))
    (define c (x 'w:comment (list (cons 'w:id (number t)) (cons 'w:author author) (cons 'w:date (stamp->date date)) (n t))
                 (for/list ([s (in-list (if (null? words) '("") words))] [left (in-range (max 1 (length words)) 0 -1)])
                   (x 'w:p (if (= left 1) (list (cons 'w14:paraId last-one)) '()) (list (x 'w:r '() (list (text (string-trim s)))))))))
    (set! comments (cons (list c (x 'w15:commentEx (list (cons 'w15:paraId last-one) '(w15:done . "0")) '())) comments)))

  ;; ---- blocks

  (define (last-unit b) (if (unit? b) b (table-row-end (last (table-block-rows b)))))
  (define (first-unit b) (if (unit? b) b (car (table-row-units (first (table-block-rows b))))))
  ;; a field goes on from one cell to the next
  (define (cut? b) (and (table-block? b) (for*/or ([w (in-list (table-block-rows b))] [c (in-list (table-row-cells w))]) (or (unit-glued? (table-cell-end c)) (ormap cut? (table-cell-blocks c))))))
  (define (blocks all locked?)
    (cond
      [(null? all) '()]
      [locked? (append* (map (lambda (b) (block b #t)) all))]
      [else
       (define-values (its others)
         (let loop ([its (list (car all))] [others (cdr all)])
           (if (and (unit-glued? (last-unit (car its))) (pair? others)) (loop (cons (car others) its) (cdr others)) (values (reverse its) others))))
       (append (if (or (pair? (cdr its)) (cut? (car its)))
                   (list (x 'w:sdt (list (cons 'rtf:glued (format "~a ~a" (unit-n (first-unit (first its))) (unit-n (last-unit (last its)))))) (list (x 'w:sdtContent '() (blocks its #t)))))
                   (block (car its) #f))
               (blocks others #f))]))
  (define (block b locked?)
    (cond [(table-block? b) (tables b locked?)]
          ;; the end of a row that has no cells
          [(memq (unit-end b) '(row nested-row)) (if locked? '() (list (x 'w:proofErr (list (cons 'rtf:n (digits (unit-n b))) '(rtf:row . "1")) '())))]
          [else (list (paragraph b locked? #:section (and (eq? (unit-end b) 'section) (not locked?) (hash-ref ending-sections (unit-section b) #f))))]))
  (define (tables b locked?)
    (define rows (table-block-rows b))
    ;; rows that have nothing in common would have more columns together than a table can have
    (if (<= (length (edges-of rows)) (add1 most-columns)) (list (table rows locked?)) (map (lambda (w) (table (list w) locked?)) rows)))
  (define (edges-of rows)              ; edges that are nearly the same are one
    (define all (sort (remove-duplicates (append* (map row-edges rows))) <))
    (reverse (for/fold ([kept '()]) ([e (in-list all)]) (if (and (pair? kept) (< (- e (car kept)) 20)) kept (cons e kept)))))
  (define (table rows locked?)
    (define edges (list->vector (edges-of rows)))
    (define (column-at e)              ; the last edge that is not to the right of this
      (let loop ([from 0] [to (vector-length edges)])
        (if (<= (- to from) 1) from (let ([middle (quotient (+ from to) 2)]) (if (<= (vector-ref edges middle) e) (loop middle to) (loop from middle))))))
    (define open (make-hasheqv))       ; column -> how wide the cell is that goes on below it
    (define (width a b) (- (vector-ref edges b) (vector-ref edges a)))
    (x 'w:tbl '()
       (list* (x 'w:tblPr '() (list (x 'w:tblW '((w:w . "0") (w:type . "auto")) '())
                                    (item 'w:jc (let ([entries (table-row-entries (first rows))]) (cond [(entry-named entries 'trqc) "center"] [(entry-named entries 'trqr) "right"] [else "left"])))
                                    (x 'w:tblInd (list (cons 'w:w (digits (vector-ref edges 0))) '(w:type . "dxa")) '())
                                    (x 'w:tblCellMar '() (row-margins (first rows)))))
              (x 'w:tblGrid '() (for/list ([i (in-range (sub1 (vector-length edges)))]) (x 'w:gridCol (list (cons 'w:w (digits (width i (add1 i))))) '())))
              (for/list ([w (in-list rows)])
                (define its-edges (row-edges w))
                (define before (column-at (first its-edges)))
                ;; cells that go on in the one to their right are one with it
                (define groups
                  (let loop ([cells (table-row-cells w)] [i 0])
                    (cond [(null? cells) '()]
                          [else
                           (define-values (more others) (if (says? (car cells) 'clmgf) (splitf-at (cdr cells) (lambda (c) (says? c 'clmrg))) (values '() (cdr cells))))
                           (cons (list (car cells) i (+ i 1 (length more))) (loop others (+ i 1 (length more))))])))
                (define last-column (column-at (last its-edges)))
                (define after (- (sub1 (vector-length edges)) last-column))
                (define properties
                  (append (if (positive? before) (list (item 'w:gridBefore (digits before))) '()) (if (positive? after) (list (item 'w:gridAfter (digits after))) '())
                          (if (entry-named (table-row-entries w) 'trhdr) (list (x 'w:tblHeader '() '())) '())
                          (let ([high (number-of (table-row-entries w) 'trrh)])
                            (if (and high (not (zero? high))) (list (x 'w:trHeight (list (cons 'w:val (digits (abs high))) (cons 'w:hRule (if (< high 0) "exact" "atLeast"))) '())) '()))))
                (define made-cells
                  (for/list ([g (in-list groups)])
                    (define-values (c from to) (apply values g))
                    (define-values (a b) (values (column-at (list-ref its-edges from)) (column-at (list-ref its-edges to))))
                    (define d (table-cell-definition c))
                    (define goes-on? (and (says? c 'clvmrg) (eqv? (hash-ref open a #f) (- b a))))
                    (for ([i (in-range a b)]) (unless goes-on? (hash-remove! open i)))
                    (when (says? c 'clvmgf) (hash-set! open a (- b a)))
                    (define fill (and d (color-at r (number-of (cell-definition-entries* d) 'clcbpat))))
                    (x 'w:tc (if locked? '() (list (n c)))
                       (cons (x 'w:tcPr '() (append (list (x 'w:tcW (list (cons 'w:w (digits (width a b))) '(w:type . "dxa")) '()))
                                                    (if (> (- b a) 1) (list (item 'w:gridSpan (digits (- b a)))) '())
                                                    (cond [goes-on? (list (x 'w:vMerge '() '()))] [(says? c 'clvmgf) (list (item 'w:vMerge "restart"))] [else '()])
                                                    (cell-borders d)
                                                    (if fill (list (x 'w:shd (list '(w:val . "clear") '(w:color . "auto") (cons 'w:fill fill)) '())) '())
                                                    (cell-margins d)
                                                    (cond [(says? c 'clvertalc) (list (item 'w:vAlign "center"))] [(says? c 'clvertalb) (list (item 'w:vAlign "bottom"))] [else '()])))
                             (blocks (table-cell-blocks c) locked?)))))
                (x 'w:tr (if locked? '() (list (n w))) (append (if (null? properties) '() (list (x 'w:trPr '() properties))) made-cells))))))
  ;; The margins in the cells of a row, in twips: half of the gap between two cells, or for each side its own where the row says that these are in twips.
  (define (row-margins w)
    (define entries (table-row-entries w))
    (define gap (max 0 (or (number-of entries 'trgaph) 0)))
    (for/list ([side (in-list '(w:top w:left w:bottom w:right))] [own (in-list '(trpaddt trpaddl trpaddb trpaddr))] [unit (in-list '(trpaddft trpaddfl trpaddfb trpaddfr))]
               [usual (in-list (list 0 gap 0 gap))])
      (define its (and (eqv? (number-of entries unit) 3) (number-of entries own)))
      (x side (list (cons 'w:w (digits (max 0 (or its usual)))) '(w:type . "dxa")) '())))
  ;; Those of one cell. Word has the words for its top and its left the wrong way round, and all programs follow it.
  (define (cell-margins d)
    (define entries (if d (cell-definition-entries* d) '()))
    (define its
      (for/list ([side (in-list '(w:top w:left w:bottom w:right))] [own (in-list '(clpadl clpadt clpadb clpadr))] [unit (in-list '(clpadfl clpadft clpadfb clpadfr))]
                 #:when (and (eqv? (number-of entries unit) 3) (number-of entries own)))
        (x side (list (cons 'w:w (digits (max 0 (number-of entries own)))) '(w:type . "dxa")) '())))
    (if (null? its) '() (list (x 'w:tcMar '() its))))
  (define (cell-definition-entries* d) (reverse (cell-definition-entries d)))
  (define (says? c name) (let ([d (table-cell-definition c)]) (and d (for/or ([e (in-list (cell-definition-entries d))]) (eq? (entry-name e) name)))))
  (define (cell-borders d)
    (define-values (all _side)
      (for/fold ([all (hasheq)] [side #f]) ([e (in-list (if d (cell-definition-entries d) '()))])
        (define w (entry-name e))
        (define (say key v) (if side (hash-update all side (lambda (h) (hash-set h key v)) (hasheq)) all))
        (cond [(border-of w) (values all (case w [(clbrdrt) 'top] [(clbrdrl) 'left] [(clbrdrb) 'bottom] [(clbrdrr) 'right] [else #f]))]
              [(eq? w 'brdrw) (values (say 'width (or (entry-number e) 15)) side)] [(eq? w 'brdrcf) (values (say 'color (color-at r (entry-number e))) side)]
              [(memq w '(brdrnone brdrnil brsp brdrtbl)) (values all side)] [(border-word? w) (values (say 'style (case w [(brdrdb) "double"] [(brdrtriple) "triple"] [(brdrdot) "dotted"] [(brdrdash brdrdashsm brdrdashd brdrdashdd) "dashed"] [else "single"])) side)] [else (values all side)])))
    (define made
      (for*/list ([side (in-list '(top left bottom right))] [h (in-value (hash-ref all side #f))] #:when (and h (hash-ref h 'style #f)))
        (x (string->symbol (format "w:~a" side)) (list (cons 'w:val (hash-ref h 'style)) (cons 'w:sz (digits (max 2 (min 96 (round (* 2/5 (hash-ref h 'width 15))))))) '(w:space . "0") (cons 'w:color (or (hash-ref h 'color #f) "auto"))) '())))
    (if (null? made) '() (list (x 'w:tcBorders '() made))))

  ;; ---- sections, headers and footers

  (define all-units (story-units (rtf-story r)))
  (define last-section (if (null? all-units) 0 (unit-section (last all-units))))
  (define shown-sections (filter (lambda (s) (<= (section-n s) last-section)) (rtf-sections r)))
  (define facing? (and (hash-has-key? (rtf-words r) 'facingp) (not (eqv? (hash-ref (rtf-words r) 'facingp) 0))))
  (define story-parts '())             ; (list name root relations), the last first
  (define document-relations (box '()))
  (define document-ids (make-hash))
  (define (section-element s)
    (define entries (section-entries s))
    (define page (page-numbers r s))
    (define (in-twips key) (digits (hash-ref page key)))
    (define references
      (for/list ([i (in-list (section-stories s))]
                 #:when (or facing? (not (memq (first i) '(headerl footerl)))))
        (define name (symbol->string (first i)))
        (define kind (substring name 0 6))
        (define part (format "~a~a" kind (add1 (length story-parts))))
        (define-values (made its-relations)
          (let ([box (box '())])
            (parameterize ([relations box] [relation-ids (make-hash)])
              (define kids (blocks (hash-ref (parts-blocks its) (third i)) #f))
              (values (x (if (string=? kind "header") 'w:hdr 'w:ftr) spaces (if (null? kids) (list (x 'w:p '() '())) kids)) (unbox box)))))
        (set! story-parts (cons (list part made its-relations) story-parts))
        (define id (parameterize ([relations document-relations] [relation-ids document-ids]) (relation! part (string-append part ".xml") #f)))
        (x (if (string=? kind "header") 'w:headerReference 'w:footerReference)
           (list (cons 'w:type (case (string-ref (string-append name " ") 6) [(#\l) "even"] [(#\f) "first"] [else "default"])) (cons 'r:id id) (cons 'rtf:story name)) '())))
    (define start (for/first ([e (in-list entries)] #:when (memq (entry-name e) '(sbknone sbkcol sbkpage sbkeven sbkodd))) (entry-name e)))
    (define columns (or (number-of entries 'cols) 1))
    (x 'w:sectPr (list (cons 'rtf:n (digits (section-n s))))
       (append references
               (list (item 'w:type (case start [(sbknone) "continuous"] [(sbkcol) "nextColumn"] [(sbkeven) "evenPage"] [(sbkodd) "oddPage"] [else "nextPage"]))
                     (x 'w:pgSz (append (list (cons 'w:w (in-twips 'width)) (cons 'w:h (in-twips 'height))) (if (> (hash-ref page 'width) (hash-ref page 'height)) '((w:orient . "landscape")) '())) '())
                     (x 'w:pgMar (list (cons 'w:top (in-twips 'top)) (cons 'w:right (in-twips 'right)) (cons 'w:bottom (in-twips 'bottom)) (cons 'w:left (in-twips 'left)) (cons 'w:header (in-twips 'header)) (cons 'w:footer (in-twips 'footer)) '(w:gutter . "0")) '()))
               (if (switched-on? entries 'pgnrestart) (list (x 'w:pgNumType (list (cons 'w:start (digits (max 0 (or (number-of entries 'pgnstarts) 1))))) '())) '())
               (if (> columns 1) (list (x 'w:cols (list (cons 'w:num (digits (min 45 columns))) (cons 'w:space (digits (max 0 (or (number-of entries 'colsx) 720))))) '())) '())
               (if (entry-named entries 'titlepg) (list (x 'w:titlePg '() '())) '()))))
  (define section-elements (for/list ([s (in-list shown-sections)]) (section-element s)))
  (define ending-sections (for/hasheqv ([s (in-list shown-sections)] [e (in-list section-elements)] #:when (< (section-n s) last-section)) (values (section-n s) e)))

  ;; ---- all of it

  (define body (parameterize ([relations document-relations] [relation-ids document-ids]) (blocks (hash-ref (parts-blocks its) (rtf-story r)) #f)))
  ;; behind a table there is a paragraph to type in
  (define whole (if (and (pair? body) (memq (x-name (last body)) '(w:tbl w:sdt))) (append body (list (x 'w:p '() '()))) body))
  (define words (rtf-words r))
  (define protection
    (and (eqv? (hash-ref words 'enforceprot #f) 1)
         (cond [(hash-has-key? words 'readprot) "readOnly"] [(hash-has-key? words 'annotprot) "comments"] [(hash-has-key? words 'revprot) "trackedChanges"] [(hash-has-key? words 'formprot) "forms"] [else #f])))
  (define parts
    (filter values
            (list* (list "styles" (styles-xml r))
                   (and (pair? nums) (list "numbering" (x 'w:numbering spaces (append (reverse abstracts) (reverse nums)))))
                   (and (pair? comments) (list "comments" (x 'w:comments spaces (reverse (map first comments)))))
                   (and (pair? comments) (list "commentsExtended" (x 'w15:commentsEx spaces (reverse (map second comments)))))
                   (and (hash-ref notes 'footnote #f) (list "footnotes" (x 'w:footnotes spaces (reverse (hash-ref notes 'footnote)))))
                   (and (hash-ref notes 'endnote #f) (list "endnotes" (x 'w:endnotes spaces (reverse (hash-ref notes 'endnote)))))
                   (list "settings" (x 'w:settings spaces (append (if (and (hash-has-key? words 'revisions) (not (eqv? (hash-ref words 'revisions) 0))) (list (x 'w:trackRevisions '() '())) '())
                                                                  (if protection (list (x 'w:documentProtection (list (cons 'w:edit protection) '(w:enforcement . "1")) '())) '())
                                                                  (if facing? (list (x 'w:evenAndOddHeaders '() '())) '())
                                                                  ;; without the word both the space after a paragraph and the one before the next are left between them
                                                                  (list (x 'w:compat '() (append (if (hash-has-key? words 'htmautsp) '() (list (x 'w:doNotUseHTMLParagraphAutoSpacing '() '())))
                                                                                                 ;; where a table starts is said of its edge, not of the words in it
                                                                                                 (list (x 'w:compatSetting '((w:name . "compatibilityMode") (w:val . "15")) '()))))))))
                   (reverse story-parts))))
  (define all-relations
    (for/fold ([all (map (lambda (l) (list* (first l) (regexp-replace #rx"^(header|footer)[0-9]+$" (second l) "\\1") (cddr l))) (unbox document-relations))])
              ([p (in-list parts)] #:unless (regexp-match? #rx"^(header|footer)" (first p)))
      (cons (list (string-append "rId" (digits (add1 (length all)))) (first p) (string-append (first p) ".xml") #f) all)))
  (define document (x 'w:document spaces (list (x 'w:body '() (append whole (list (last section-elements)))))))
  (made (word-package document parts all-relations media 'rtf bytes) r its looks))

