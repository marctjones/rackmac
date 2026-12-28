#lang racket/base
;; The sections of a document (docs/WORD-PROCESSOR.md): the paper, the margins, and where one ends and a page breaks. In the file a w:sectPr says it of the section
;; that ends there: in the last paragraph of each, and of the last one at the end of the body. Which kind of break there is before a section stands in its own
;; w:sectPr, and so behind the break. Sections are counted from 0. Places are those of the text that text.rkt gives. What is not named here stays in the file as it was.
(require racket/contract/base racket/list racket/string
         "model.rkt" "package.rkt" "references.rkt" "revision-changes.rkt" "text.rkt" "xml.rkt" (submod "ops.rkt" internals) (only-in "ops.rkt" call-with-id-source paragraph-length))
(define section-start/c (or/c 'next-page 'continuous 'even-page 'odd-page 'column))
(provide section-start/c
         (contract-out
          ;; In twips. start: how it begins.
          [struct page ([start section-start/c] [width real?] [height real?] [top real?] [bottom real?] [left real?] [right real?])]
          [docx-pages (-> docx? (listof page?))]
          ;; change: what the page of each of these sections becomes. Its start stays.
          [with-pages (-> docx? (listof exact-nonnegative-integer?) (-> page? page?) docx?)]
          ;; The number that the first page of each section has, or #f where they go on from the section before.
          [docx-page-starts (-> docx? (listof (or/c #f exact-nonnegative-integer?)))]
          [with-page-start (-> docx? exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?) docx?)]
          [text-width (-> page? real?)]                  ; between the margins
          ;; In which section a place is.
          [section-number-at (-> docx? exact-nonnegative-integer? exact-nonnegative-integer?)]
          [with-section-break (-> docx? exact-nonnegative-integer? section-start/c docx?)]
          ;; The break at the end of this section. The two become one, with the pages, headers and footers of the first.
          [without-section-break (-> docx? exact-nonnegative-integer? docx?)]
          [with-page-break (-> docx? exact-nonnegative-integer? track/c docx?)]
          ;; Blocks in front of the paragraph that this place begins, or else after the one that it is in.
          [with-blocks (-> docx? exact-nonnegative-integer? list? docx?)]
          ;; for headers.rkt: the w:sectPr of each section, and the document with others instead
          [section-elements (-> docx? (listof x?))]
          [section-edge-distance (-> x? (or/c 'header 'footer) (>=/c 0))]      ; how far its headers or footers are from the edge of the paper, in twips
          [with-section-elements (-> docx? (listof x?) docx?)]
          [with-section-child (-> x? x? x?)]
          [without-section-children (-> x? (listof symbol?) x?)]
          ;; (cons element's name type) -> the id of its relationship: the headers and footers that this section names itself, and those that it has
          [own-references (-> x? hash?)]
          [references-in-effect (-> (listof x?) (listof hash?))]))

(define (cannot why) (raise-user-error why))
(define (named? k name) (and (x? k) (eq? (x-name k) name)))

;; ---- the elements -------------------------------------------------------------------------------------

;; In the order of the schema (CT_SectPr).
(define section-order
  '(w:headerReference w:footerReference w:footnotePr w:endnotePr w:type w:pgSz w:pgMar w:paperSrc w:pgBorders w:lnNumType w:pgNumType w:cols w:formProt w:vAlign
    w:noEndnote w:titlePg w:textDirection w:bidi w:rtlGutter w:docGrid w:printerSettings w:sectPrChange))
(define (without-section-children e names) (struct-copy x e [kids (filter (lambda (k) (not (and (x? k) (memq (x-name k) names)))) (x-kids e))]))
;; In the place of the one that it has of this name. For a reference, of which there are several, that is not asked.
(define (with-section-child e kid)
  (define reference? (memq (x-name kid) '(w:headerReference w:footerReference)))
  (define others (if reference? e (without-section-children e (list (x-name kid)))))
  ;; the two kinds of references may stand in any order, and before all else
  (define kids (if reference? (let-values ([(ones rest) (splitf-at (x-kids others) (lambda (k) (or (named? k 'w:headerReference) (named? k 'w:footerReference))))]) (append ones (list kid) rest))
                   (ordered-insert (x-kids others) kid section-order)))
  (struct-copy x e [kids kids]))

(define (its-section p) (and (para-ppr p) (x-kid (para-ppr p) 'w:sectPr)))
(define (ends-of d) (filter its-section (all-paragraphs (docx-body d))))
(define (last-element d) (for/last ([b (in-list (docx-body d))] #:when (named? b 'w:sectPr)) b))
(define (section-elements d)
  (define (hidden? e) (or (named? e 'w:sectPr) (and (x? e) (ormap hidden? (x-kids e)))))
  (when (for/or ([b (in-list (docx-body d))]) (and (x? b) (not (named? b 'w:sectPr)) (hidden? b)))
    (cannot "This document has a section break in a content control. Its pages can only be changed in Word."))
  (append (map its-section (ends-of d)) (list (or (last-element d) (x 'w:sectPr '() '())))))

(define (with-own-section p e)
  (define ppr (or (para-ppr p) (x 'w:pPr '() '())))
  (define others (filter (lambda (k) (not (named? k 'w:sectPr))) (x-kids ppr)))
  (define kids (if e (ordered-insert others e ppr-order) others))
  (struct-copy para p [ppr (and (pair? kids) (struct-copy x ppr [kids kids]))]))
(define (with-section-elements d new)
  (define of-body (last new))
  (define body
    (replace-paragraphs (docx-body d)
      (for/hash ([p (in-list (ends-of d))] [e (in-list new)]) (values (para-id p) (lambda (p) (with-own-section p e))))))
  (define old (last-element d))
  (docx-with-body d (cond [old (map (lambda (b) (if (eq? b old) of-body b)) body)]
                          [(and (null? (x-kids of-body)) (null? (x-attrs of-body))) body]
                          [else (append body (list of-body))])))

(define (own-references e)
  (for/hash ([k (in-list (x-kids e))] #:when (or (named? k 'w:headerReference) (named? k 'w:footerReference)))
    (values (cons (x-name k) (x-attr k 'w:type "default")) (x-attr k 'r:id))))
;; A section that names none has those of the one before.
(define (references-in-effect elements)
  (define-values (all _last)
    (for/fold ([all '()] [now (hash)]) ([e (in-list elements)])
      (define its (for/fold ([h now]) ([(k id) (in-hash (own-references e))]) (hash-set h k id)))
      (values (cons its all) its)))
  (reverse all))

;; ---- the page ---------------------------------------------------------------------------------------------

(struct page (start width height top bottom left right) #:transparent)

(define starts '(("nextPage" . next-page) ("continuous" . continuous) ("evenPage" . even-page) ("oddPage" . odd-page) ("nextColumn" . column)))
(define (start-of e) (cond [(assoc (let ([k (x-kid e 'w:type)]) (and k (x-attr k 'w:val))) starts) => cdr] [else 'next-page]))
(define (type-element start) (x 'w:type (list (cons 'w:val (car (findf (lambda (s) (eq? (cdr s) start)) starts)))) '()))

;; What a file does not say is what Word takes then: Letter, with an inch at each side.
(define (number-of e name default . attributes)
  (define k (x-kid e name))
  (or (for/or ([a (in-list attributes)]) (let ([v (and k (x-attr k a))]) (and v (string->number v)))) default))
(define (page-of e)
  (page (start-of e) (number-of e 'w:pgSz 12240 'w:w) (number-of e 'w:pgSz 15840 'w:h)
        ;; a negative one is one that the header may not move
        (abs (number-of e 'w:pgMar 1440 'w:top)) (abs (number-of e 'w:pgMar 1440 'w:bottom)) (number-of e 'w:pgMar 1440 'w:left 'w:start) (number-of e 'w:pgMar 1440 'w:right 'w:end)))
(define (section-edge-distance e kind) (max 0 (number-of e 'w:pgMar 720 (if (eq? kind 'header) 'w:header 'w:footer))))
(define (docx-pages d) (map page-of (section-elements d)))
(define (text-width p) (- (page-width p) (page-left p) (page-right p)))

(define (with-attributes attributes new)
  (for/fold ([all attributes]) ([n (in-list new)])
    (cond [(not (cdr n)) (filter (lambda (a) (not (eq? (car a) (car n)))) all)]
          [(assq (car n) all) (map (lambda (a) (if (eq? (car a) (car n)) n a)) all)]
          [else (append all (list n))])))
;; With its paper and margins written out, also where the file left them to the program that reads it, as each has its own idea of them then.
(define (page-elements width height margins)
  (values (x 'w:pgSz (list (cons 'w:w width) (cons 'w:h height)) '())
          (x 'w:pgMar (append (for/list ([side (in-list '(w:top w:right w:bottom w:left))]) (cons side margins)) '((w:header . "720") (w:footer . "720") (w:gutter . "0"))) '())))
(define (said e)
  (define-values (size margins) (page-elements "12240" "15840" "1440"))
  (for/fold ([e e]) ([k (in-list (list size margins))]) (if (x-kid e (x-name k)) e (with-section-child e k))))
;; The numbers that Windows has for a kind of paper, by its short and its long side, which Word gives to the printer.
(define paper-codes '(((12240 . 15840) . "1") ((15840 . 24480) . "3") ((12240 . 20160) . "5") ((10440 . 15120) . "7") ((16838 . 23811) . "8") ((11906 . 16838) . "9") ((8391 . 11906) . "11")))
(define (written n) (number->string (inexact->exact (round n))))
(define (with-page e0 new)
  (define e (said e0))
  (define old (page-of e))
  (define (same? . fields) (for/and ([f (in-list fields)]) (= (f old) (f new))))
  (define (attributes-of name) (x-attrs (x-kid e name)))
  (define-values (width height) (values (page-width new) (page-height new)))
  (define sized
    (if (same? page-width page-height)
        e
        (with-section-child e
          (x 'w:pgSz (with-attributes (attributes-of 'w:pgSz)
                       (list (cons 'w:w (written width)) (cons 'w:h (written height)) (cons 'w:orient (and (> width height) "landscape"))
                             (cons 'w:code (cond [(assoc (cons (min width height) (max width height)) paper-codes) => cdr] [else #f]))))
             '()))))
  (if (same? page-top page-bottom page-left page-right)
      sized
      (with-section-child sized
        (x 'w:pgMar (with-attributes (with-attributes (attributes-of 'w:pgMar)
                                       '((w:start . #f) (w:end . #f)))
                      (list (cons 'w:top (written (page-top new))) (cons 'w:right (written (page-right new))) (cons 'w:bottom (written (page-bottom new))) (cons 'w:left (written (page-left new)))))
           '()))))

(define (docx-page-starts d)
  (for/list ([e (in-list (section-elements d))])
    (define its (x-kid e 'w:pgNumType))
    (define n (and its (string->number (x-attr its 'w:start "") 10)))
    (and (exact-nonnegative-integer? n) n)))
(define (starting-at e n)
  (define numbers (x-kid e 'w:pgNumType))
  (define left (with-attributes (if numbers (x-attrs numbers) '()) (list (cons 'w:start (and n (number->string n))))))
  (if (null? left) (without-section-children e '(w:pgNumType)) (with-section-child e (x 'w:pgNumType left '()))))
(define (with-page-start d section n)
  (with-section-elements d (for/list ([e (in-list (section-elements d))] [i (in-naturals)]) (if (= i section) (starting-at e n) e))))

(define (with-pages d which change)
  (with-section-elements d
    (for/list ([e (in-list (section-elements d))] [i (in-naturals)])
      (cond [(memv i which)
             (define new (change (page-of e)))
             (when (or (< (- (page-width new) (page-left new) (page-right new)) 720) (< (- (page-height new) (page-top new) (page-bottom new)) 720))
               (cannot "With these margins there is no room left for text on the page."))
             (with-page e new)]
            [else e]))))

;; ---- breaks -------------------------------------------------------------------------------------------------

;; The paragraph of the body that a place is in, and how far in it.
(define (paragraph-at d at)
  (define place (place-in d at))
  (define p (findf (lambda (b) (and (para? b) (equal? (para-id b) (car place)))) (docx-body d)))
  (unless p (cannot "This cannot be put in a table."))
  (values p (cdr place)))
;; The body with these blocks instead of one of its own.
(define (instead d b new) (docx-with-body d (append* (for/list ([o (in-list (docx-body d))]) (if (eq? o b) new (list o))))))
(define (neighbours d b)
  (define i (index-of (docx-body d) b eq?))
  (define rest-of-it (drop (docx-body d) (add1 i)))
  (values (and (> i 0) (list-ref (docx-body d) (sub1 i))) (and (pair? rest-of-it) (first rest-of-it))))
(define (new-paragraph d ppr kids)
  (define-values (id paraId) (fresh-paragraph-id d (used-paragraph-ids d)))
  (para id (if paraId (list (cons 'w14:paraId paraId)) '()) ppr kids))
(define (split d p offset)
  (define-values (id paraId) (fresh-paragraph-id d (used-paragraph-ids d)))
  (split-para p offset id paraId #:keep 'second))
;; Which section a paragraph is in.
(define (section-of d p) (length (takef (filter (lambda (q) (or (eq? q p) (its-section q))) (all-paragraphs (docx-body d))) (lambda (q) (not (eq? q p))))))

(define (section-number-at d at) (let-values ([(p _offset) (paragraph-at d at)]) (section-of d p)))

(define (with-section-break d0 at start)
  (call-with-id-source d0
    (lambda ()
      (define-values (p offset) (paragraph-at d0 at))
      (define-values (before after) (neighbours d0 p))
      (define i (section-of d0 p))
      (define old (said (list-ref (section-elements d0) i)))
      ;; it goes on as it was before the break, with its own headers and footers, and what comes after has them from it. The numbers of the pages go on too.
      (define first-one (without-section-children old '(w:sectPrChange)))
      (define second-one
        (with-section-child (starting-at (without-section-children old '(w:headerReference w:footerReference w:titlePg)) #f) (type-element start)))
      (define (ending q) (with-own-section q first-one))
      (define d
        (cond
          ;; no empty paragraph is made where the break can stand at the end of one that is there
          [(and (zero? offset) (para? before) (not (its-section before))) (instead d0 before (list (ending before)))]
          [(zero? offset) (instead d0 p (list (ending (new-paragraph d0 #f '())) p))]
          [(and (= offset (paragraph-length p)) (not (its-section p)) (or (para? after) (tbl? after))) (instead d0 p (list (ending p)))]
          [else (define-values (one two) (split d0 p offset)) (instead d0 p (list (ending one) two))]))
      (with-section-elements d (for/list ([e (in-list (section-elements d))] [n (in-naturals)]) (if (= n (add1 i)) second-one e))))))

(define (without-section-break d i)
  (define elements (section-elements d))
  (unless (< (add1 i) (length elements)) (cannot "There is no section break here."))
  (define-values (one two) (values (list-ref elements i) (list-ref elements (add1 i))))
  (define in-effect (references-in-effect elements))
  (define left (append (take elements i) (list one) (drop elements (+ i 2))))
  ;; the section after the two may have had headers from the second
  (define after
    (let ([now (references-in-effect left)])
      (for/list ([e (in-list left)] [n (in-naturals)] [has (in-list now)])
        (if (= n (add1 i))
            (for/fold ([e e]) ([(k id) (in-hash (list-ref in-effect (add1 n)))] #:unless (equal? (hash-ref has k #f) id))
              (with-section-child e (x (car k) (list (cons 'w:type (cdr k)) (cons 'r:id id)) '())))
            e))))
  (define end (list-ref (ends-of d) i))
  (with-section-elements (docx-with-body d (replace-paragraphs (docx-body d) (hash (para-id end) (lambda (p) (with-own-section p #f))))) after))

;; The rest of the paragraph is one of its own on the next page, as in Word. After a heading it is an ordinary one, when there is no more of that.
(define (with-page-break d at track)
  (call-with-id-source d
    (lambda ()
      (define-values (p offset) (paragraph-at d at))
      (define break (let ([r (run '() #f (list (x 'w:br '((w:type . "page")) '())))]) (if track (rev 'ins (attributes track) (list r)) r)))
      (define (mine q) (if track (with-break-state q track #f) q))
      (cond
        [(and (zero? offset) (positive? (paragraph-length p))) (instead d p (list (mine (new-paragraph d #f (list break))) p))]
        [else
         (define-values (one two) (split d p offset))
         (define heads-or-counts? (for/or ([s (in-list (car (first (paragraph-looks d (list (para-ppr p))))))]) (memq (car s) '(word-outline word-number))))
         (define rest-of-it
           (if (and heads-or-counts? (zero? (paragraph-length two)))
               (struct-copy para two [ppr (and (its-section two) (x 'w:pPr '() (list (its-section two))))])
               two))
         (instead d p (list (mine (struct-copy para one [kids (append (para-kids one) (list break))])) rest-of-it))]))))

(define (with-blocks d at blocks)
  (define-values (p offset) (paragraph-at d at))
  (define-values (_before after) (neighbours d p))
  (cond [(zero? offset) (instead d p (append blocks (list p)))]
        ;; what ends the section has to come after them
        [(its-section p) (instead d p (append (list (with-own-section p #f)) blocks (list (with-own-section (new-paragraph d #f '()) (its-section p)))))]
        [else (instead d p (append (list p) blocks (if (para? after) '() (list (new-paragraph d #f '())))))]))
