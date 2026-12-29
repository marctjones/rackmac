#lang racket/base
;; The document model of word/document.xml (docs/RICH-DOCUMENTS-DESIGN.md §2.2, §2.4). The body is
;; a list of blocks: paragraphs, tables, and islands -- any element the model does not interpret,
;; kept verbatim in its place. A paragraph holds its properties element as it was read and a list
;; of inlines: runs, revision wrappers (w:ins, w:del, w:moveFrom, w:moveTo), containers
;; (hyperlinks, simple fields, smart tags) and inline islands (bookmarks, comment ranges, content
;; controls...). Run contents stay XML elements, interpreted only by the functions here, so the
;; writer always puts back exactly what was read: `docx->package` with no edits is the original.
;;
;; Element names are WordprocessingML names with the `w:` prefix. A part that binds the
;; namespace to another prefix (or as the default namespace) is renamed on reading (package-xdoc),
;; and once it is changed it is written so. Strict OOXML (a different namespace) is refused, as the design says.
(require racket/list racket/string (only-in "office-file.rkt" refuse-file) "xml.rkt" "package.rkt" "symbols.rkt")
(provide (struct-out docx) (struct-out para) (struct-out tbl) (struct-out row) (struct-out cell)
         (struct-out run) (struct-out rev) (struct-out wrap)
         open-docx docx-with-body docx->package docx->bytes save-docx! read-story-blocks
         x->blocks blocks->x block->x x->inline inline->x
         run-text item-text para-text blocks-text document-text
         para-mark-revision all-paragraphs map-paragraphs
         rev-author rev-date rev-id wml-ns strict-wml-ns)

;; pkg: the package as read; main: the main part's name; xdoc: document.xml as read;
;; body: blocks; body0: the body as read (so an unedited document saves as it was);
;; body-attrs: the w:body element's attributes.
(struct docx (pkg main xdoc body body0 body-attrs) #:transparent)
(struct para (id attrs ppr kids) #:transparent)  ; ppr: the w:pPr element or #f; kids: inlines
(struct tbl (attrs kids) #:transparent)          ; kids: islands (w:tblPr, w:tblGrid...) and rows
(struct row (attrs kids) #:transparent)          ; kids: islands (w:trPr...) and cells
(struct cell (attrs kids) #:transparent)         ; kids: blocks (w:tcPr is an island)
(struct run (attrs rpr items) #:transparent)     ; rpr: the w:rPr element or #f; items: elements
(struct rev (kind attrs kids) #:transparent)     ; kind: 'ins 'del 'moveFrom 'moveTo
(struct wrap (name attrs kids) #:transparent)    ; w:hyperlink, w:fldSimple, w:smartTag, ...

(define wml-ns "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
(define strict-wml-ns "http://purl.oclc.org/ooxml/wordprocessingml/main")

(define (rev-author r) (cdr (or (assq 'w:author (rev-attrs r)) '(#f . #f))))
(define (rev-date r) (cdr (or (assq 'w:date (rev-attrs r)) '(#f . #f))))
(define (rev-id r) (cdr (or (assq 'w:id (rev-attrs r)) '(#f . #f))))

;; ---- reading -------------------------------------------------------------------------------

;; Whitespace between elements of a structural element (body, paragraph, run, table) is never
;; content -- text lives only in w:t and its siblings -- so the model drops it. The canonical
;; comparison ignores it too, which is what keeps the round trip exact.
(define (structural kids)
  (filter (lambda (k) (not (and (string? k) (string=? (string-trim k) "")))) kids))

(define revision-kinds '((w:ins . ins) (w:del . del) (w:moveFrom . moveFrom) (w:moveTo . moveTo)))
(define wrapper-names '(w:hyperlink w:fldSimple w:smartTag w:customXml w:bdo w:dir))

;; Paragraph IDs while a document is read: w14:paraId when the file has one that is not taken yet
;; (copied paragraphs can repeat an ID), otherwise a fresh "rdN", which no w14:paraId (eight hex
;; digits) can equal.
(define id-counter (make-parameter #f))
(define ids-seen (make-parameter #f))
(define id-prefix (make-parameter "rd"))
(define (fresh-id!)
  (define b (id-counter))
  (set-box! b (add1 (unbox b)))
  (format "~a~a" (id-prefix) (unbox b)))

(define (x->blocks kids)
  (for/list ([k (in-list (structural kids))])
    (cond
      [(not (x? k)) k]
      [(eq? (x-name k) 'w:p) (x->para k)]
      [(eq? (x-name k) 'w:tbl) (x->tbl k)]
      [else k])))

(define (x->para e)
  (define kids (structural (x-kids e)))
  (define ppr (for/first ([k (in-list kids)] #:when (and (x? k) (eq? (x-name k) 'w:pPr))) k))
  (define pid (x-attr e 'w14:paraId))
  (define seen (ids-seen))
  (para (cond
          [(and pid seen (not (hash-ref seen pid #f))) (hash-set! seen pid #t) pid]
          [(and pid (not seen)) pid]
          [(id-counter) (fresh-id!)]
          [else #f])
        (x-attrs e)
        ppr
        (for/list ([k (in-list kids)] #:unless (eq? k ppr)) (x->inline k))))

(define (x->inline k)
  (cond
    [(not (x? k)) k]
    [(eq? (x-name k) 'w:r)
     (define kids (structural (x-kids k)))
     (define rpr (for/first ([c (in-list kids)] #:when (and (x? c) (eq? (x-name c) 'w:rPr))) c))
     (run (x-attrs k) rpr (for/list ([c (in-list kids)] #:unless (eq? c rpr)) c))]
    [(assq (x-name k) revision-kinds)
     => (lambda (p) (rev (cdr p) (x-attrs k) (map x->inline (x-kids k))))]
    [(memq (x-name k) wrapper-names) (wrap (x-name k) (x-attrs k) (map x->inline (x-kids k)))]
    [else k]))

(define (x->tbl e)
  (tbl (x-attrs e)
       (for/list ([k (in-list (structural (x-kids e)))])
         (if (and (x? k) (eq? (x-name k) 'w:tr))
             (row (x-attrs k)
                  (for/list ([c (in-list (structural (x-kids k)))])
                    (if (and (x? c) (eq? (x-name c) 'w:tc))
                        (cell (x-attrs c) (x->blocks (x-kids c)))
                        c)))
             k))))

;; The blocks of a header, footer or note, with IDs of their own: a paragraph without a
;; w14:paraId gets "<prefix>N", so a story's IDs never collide with the body's "rdN".
(define (read-story-blocks kids prefix)
  (parameterize ([id-counter (box 0)] [ids-seen (make-hash)] [id-prefix prefix])
    (x->blocks kids)))

;; ---- writing -------------------------------------------------------------------------------

(define (block->x b)
  (cond
    [(para? b) (x 'w:p (para-attrs b) (append (if (para-ppr b) (list (para-ppr b)) '())
                                              (map inline->x (para-kids b))))]
    [(tbl? b) (x 'w:tbl (tbl-attrs b) (map tbl-kid->x (tbl-kids b)))]
    [else b]))

(define (tbl-kid->x k)
  (if (row? k)
      (x 'w:tr (row-attrs k) (for/list ([c (in-list (row-kids k))])
                               (if (cell? c) (x 'w:tc (cell-attrs c) (blocks->x (cell-kids c))) c)))
      k))

(define (blocks->x bs) (map block->x bs))

(define (inline->x i)
  (cond
    [(run? i) (x 'w:r (run-attrs i) (append (if (run-rpr i) (list (run-rpr i)) '()) (run-items i)))]
    [(rev? i) (x (string->symbol (format "w:~a" (rev-kind i))) (rev-attrs i) (map inline->x (rev-kids i)))]
    [(wrap? i) (x (wrap-name i) (wrap-attrs i) (map inline->x (wrap-kids i)))]
    [else i]))

;; ---- opening and saving --------------------------------------------------------------------

(define not-a-document "it is damaged, or it is not a .docx file.")
(define (open-docx src #:read-before? [read-before? #f])
  (define pk (if (pkg? src) src (read-package src #:read-before? read-before?)))
  (define main (main-document-name pk))
  (define d (or (package-xdoc pk main)
                (refuse-file not-a-document)))
  (define root (xdoc-root d))
  (define namespaces (map cdr (x-attrs root)))
  (when (member strict-wml-ns namespaces)
    (raise-user-error "This document uses Strict Office Open XML, which Rackmac does not open yet: open it in Word and save it as an ordinary .docx file."))
  (unless (member wml-ns namespaces)
    (refuse-file not-a-document))
  (define body-x (whole-body (x-kids-named root 'w:body)))
  (define body (parameterize ([id-counter (box 0)] [ids-seen (make-hash)]) (x->blocks (x-kids body-x))))
  (docx pk main d body body (x-attrs body-x)))

;; A document has one body. Where a program wrote several, they are one after the other, with the page of the last.
(define (whole-body bodies)
  (cond [(null? bodies) (x 'w:body '() '())]
        [(null? (rest bodies)) (first bodies)]
        [else
         (define-values (before its-last) (split-at-right bodies 1))
         (define (words b) (filter (lambda (k) (not (and (x? k) (eq? (x-name k) 'w:sectPr)))) (x-kids b)))
         (x 'w:body (x-attrs (first bodies)) (append (append-map words before) (x-kids (first its-last))))]))

(define (docx-with-body d body) (struct-copy docx d [body body]))

;; The document.xml tree for the current body, with the root's other children as they were read.
(define (current-root d)
  (define root (xdoc-root (docx-xdoc d)))
  (define (body? k) (and (x? k) (eq? (x-name k) 'w:body)))
  (define its (x-kid root 'w:body))
  (struct-copy x root
               [kids (for/list ([k (in-list (x-kids root))] #:unless (and (body? k) (not (eq? k its))))
                       (if (eq? k its) (x 'w:body (docx-body-attrs d) (blocks->x (docx-body d))) k))]))

;; With `#:force? #f` an unedited document gives back the package exactly as read.
(define (docx->package d #:force? [force? #f] #:parts [extra '()])
  (define unchanged? (and (not force?) (equal? (docx-body d) (docx-body0 d))))
  (define base (if unchanged?
                   (docx-pkg d)
                   (package-set (docx-pkg d) (docx-main d)
                                (struct-copy xdoc (docx-xdoc d) [root (current-root d)]))))
  (for/fold ([p base]) ([e (in-list extra)]) (package-set p (car e) (cdr e))))

(define (docx->bytes d #:force? [force? #f]) (package->bytes (docx->package d #:force? force?)))
(define (save-docx! d path #:force? [force? #f]) (write-package! (docx->package d #:force? force?) path))

;; ---- text views ----------------------------------------------------------------------------
;; view: 'accepted (insertions kept, deletions gone), 'original (the reverse) or 'all (both).

(define (item-text it)
  (cond
    [(not (x? it)) ""]
    [else
     (case (x-name it)
       [(w:t w:delText) (x-text it)]
       [(w:tab w:ptab) "\t"]
       [(w:br) (if (member (x-attr it 'w:type) '("page" "column")) "\f" "\n")]
       [(w:cr) "\n"]
       [(w:noBreakHyphen) (string (integer->char #x2011))]
       [(w:softHyphen) (string (integer->char #xAD))]
       [(w:sym) (sign-text it)]
       [else ""])]))

;; A sign that nothing is known of is a box, one letter as each of them is.
(define (sign-text e)
  (define n (let ([c (x-attr e 'w:char)]) (and c (string->number c 16))))
  (cond [(not (and n (or (< -1 n #xD800) (< #xDFFF n #x110000)))) ""]
        [else (define c (integer->char n))
              (define letter (if (place-in-font? c) (integer->char (- n #xF000)) c))
              (string (cond [(font-sign (x-attr e 'w:font) c)] [(char-iso-control? letter) #\u25A1] [else letter]))]))

(define (run-text r) (string-append* (map item-text (run-items r))))

(define (inlines-text kids view)
  (string-append*
   (for/list ([i (in-list kids)])
     (cond
       [(run? i) (run-text i)]
       [(rev? i)
        (define inserted? (memq (rev-kind i) '(ins moveTo)))
        (if (or (eq? view 'all) (if inserted? (eq? view 'accepted) (eq? view 'original)))
            (inlines-text (rev-kids i) view)
            "")]
       [(wrap? i) (inlines-text (wrap-kids i) view)]
       [else ""]))))

(define (para-text p #:view [view 'accepted]) (inlines-text (para-kids p) view))

;; 'ins, 'del (or 'moveFrom/'moveTo) when the paragraph mark itself is a tracked change.
(define (para-mark-revision p)
  (define ppr (para-ppr p))
  (define rpr (and ppr (x-kid ppr 'w:rPr)))
  (and rpr (for/first ([k (in-list (x-kids rpr))]
                       #:when (and (x? k) (assq (x-name k) revision-kinds)))
             (cdr (assq (x-name k) revision-kinds)))))

(define (mark-present? p view)
  (case (para-mark-revision p)
    [(ins moveTo) (not (eq? view 'original))]
    [(del moveFrom) (not (eq? view 'accepted))]
    [else #t]))

;; Paragraph texts joined by "\n", a paragraph mark that the view removes joining its neighbours;
;; table cells are separated by "\t" and rows end in "\n".
(define (blocks-text bs #:view [view 'accepted])
  (define out (open-output-string))
  (let loop ([bs bs])
    (for ([b (in-list bs)])
      (cond
        [(para? b)
         (write-string (para-text b #:view view) out)
         (when (mark-present? b view) (write-string "\n" out))]
        [(tbl? b)
         (for ([r (in-list (tbl-kids b))] #:when (row? r))
           (for ([c (in-list (filter cell? (row-kids r)))] [i (in-naturals)])
             (unless (zero? i) (write-string "\t" out))
             (write-string (string-trim (blocks-text (cell-kids c) #:view view) "\n" #:left? #f) out))
           (write-string "\n" out))]
        [else (void)])))
  (get-output-string out))

(define (document-text d #:view [view 'accepted]) (blocks-text (docx-body d) #:view view))

(define (all-paragraphs bs)
  (append*
   (for/list ([b (in-list bs)])
     (cond
       [(para? b) (list b)]
       [(tbl? b) (append* (for*/list ([r (in-list (tbl-kids b))] #:when (row? r)
                                      [c (in-list (row-kids r))] #:when (cell? c))
                            (all-paragraphs (cell-kids c))))]
       [else '()]))))

;; Applies f to every paragraph's block list position, tables included; f: para -> (listof block).
(define (map-paragraphs f bs)
  (append*
   (for/list ([b (in-list bs)])
     (cond
       [(para? b) (f b)]
       [(tbl? b) (list (struct-copy tbl b [kids (for/list ([r (in-list (tbl-kids b))])
                                                   (if (row? r)
                                                       (struct-copy row r [kids (for/list ([c (in-list (row-kids r))])
                                                                                  (if (cell? c)
                                                                                      (struct-copy cell c [kids (map-paragraphs f (cell-kids c))])
                                                                                      c))])
                                                       r))]))]
       [else (list b)]))))
