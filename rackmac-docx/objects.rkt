#lang racket/base
;; What a piece of content Rackmac does not edit is, so that nothing is ever left out silently
;; (docs/RICH-DOCUMENTS-DESIGN.md §2.4, §3.1). Every run item, inline element and block that the
;; projection cannot show as text is classified here and gets a label and a status:
;;   'read-only    shown as it is (a picture, a content control's text), but not editable;
;;   'placeholder  a labelled placeholder stands in; its content is not shown (a chart, a text box);
;;   'not-shown    nothing appears in its place (imported content in another part).
;; An element this module does not know is 'placeholder with its own name as the detail, never
;; dropped. The file keeps all of them byte for byte whatever their status.
(require racket/list racket/string "xml.rkt")
(provide local-name find-desc named? has-text-box? picture-in chart-in classify-run-item classify-inline classify-block what-label what-status snippet text-in)

(define (local-name e) (let* ([s (symbol->string (x-name e))] [i (let loop ([k (sub1 (string-length s))]) (cond [(< k 0) #f] [(char=? (string-ref s k) #\:) k] [else (loop (sub1 k))]))])
                         (if i (substring s (add1 i)) s)))
(define (find-desc e pred)
  (let loop ([e e])
    (cond [(not (x? e)) #f]
          [(pred e) e]
          [else (for/or ([k (in-list (x-kids e))]) (loop k))])))
(define (named? . locals) (lambda (e) (member (local-name e) locals)))

;; The text inside an element (w:t only), for snippets.
(define (text-in e)
  (cond [(and (x? e) (eq? (x-name e) 'w:t)) (x-text e)]
        [(x? e) (string-append* (for/list ([k (in-list (x-kids e))]) (text-in k)))]
        [else ""]))
(define (snippet s)
  (define t (string-normalize-spaces s))
  (cond [(string=? t "") #f]
        [(> (string-length t) 40) (string-append (substring t 0 40) (string (integer->char #x2026)))]
        [else t]))

;; The words, and in brackets how they are read, as where a program cannot put the one over the other.
(define (ruby-words e)
  (define (its name) (let ([k (x-kid e name)]) (if k (text-in k) "")))
  (define-values (base guide) (values (its 'w:rubyBase) (its 'w:rt)))
  (snippet (if (string=? guide "") base (string-append base "(" guide ")"))))

(define graphic-kinds
  '(("http://schemas.openxmlformats.org/drawingml/2006/picture" . image)
    ("http://schemas.openxmlformats.org/drawingml/2006/chart" . chart)
    ("http://schemas.microsoft.com/office/drawing/2014/chartex" . chart)
    ("http://schemas.openxmlformats.org/drawingml/2006/diagram" . smartart)
    ("http://schemas.microsoft.com/office/word/2010/wordprocessingShape" . shape)
    ("http://schemas.microsoft.com/office/word/2010/wordprocessingGroup" . group)
    ("http://schemas.microsoft.com/office/word/2010/wordprocessingCanvas" . canvas)
    ("http://schemas.openxmlformats.org/drawingml/2006/lockedCanvas" . canvas)))

(define (has-text-box? e) (and (find-desc e (named? "txbx" "txbxContent" "textbox")) #t))

(define (classify-drawing e)
  (define gd (find-desc e (named? "graphicData")))
  (define kind (or (and gd (let ([p (assoc (x-attr gd 'uri) graphic-kinds)]) (and p (cdr p)))) 'drawing))
  (define txt (snippet (text-in e)))
  (cond
    [(and (memq kind '(shape group canvas drawing)) (has-text-box? e)) (cons 'text-box txt)]
    [else (cons kind txt)]))

(define (classify-vml e)
  (cond [(has-text-box? e) (cons 'text-box (snippet (text-in e)))]
        [(find-desc e (named? "imagedata")) (cons 'image #f)]
        [else (cons 'vml-shape #f)]))

;; The first picture in a w:drawing or w:pict: (list relationship-id width height description), the sizes in pixels or #f; or #f.
(define (picture-in e)
  (define blip (find-desc e (named? "blip")))
  (define data (find-desc e (named? "imagedata")))
  (define style (let ([s (find-desc e (named? "shape"))]) (or (and s (x-attr s 'style)) "")))
  (define (points name)
    (define m (regexp-match (pregexp (string-append "(?:^|;)\\s*" name ":\\s*([0-9]+(?:[.][0-9]+)?)pt")) style))
    (define n (and m (string->number (cadr m) 10 'number-or-false 'decimal-as-exact)))
    (and n (positive? n) (* n 4/3)))
  (cond
    [(and blip (x-attr blip 'r:embed)) => (lambda (id) (cons id (size-and-words e)))]
    [(and data (x-attr data 'r:id)) => (lambda (id) (list id (points "width") (points "height") (x-attr data 'o:title)))]
    [else #f]))

;; The chart in a w:drawing, as picture-in gives a picture; or #f.
(define (chart-in e)
  (define data (find-desc e (named? "graphicData")))
  (define id (let ([c (and data (find-desc data (named? "chart")))]) (and c (x-attr c 'r:id))))
  (and id (cons id (size-and-words e))))
;; The width and height that a w:drawing says, in pixels or #f, and what it shows, in words or #f.
(define (size-and-words e)
  (define extent (find-desc e (named? "extent")))
  (define about (find-desc e (named? "docPr")))
  (define (emus name) (let ([n (and extent (string->number (or (x-attr extent name) "") 10))]) (and n (positive? n) (/ n 9525))))
  (list (emus 'cx) (emus 'cy) (and about (x-attr about 'descr))))

;; Run items the projection itself turns into text or handles (and those that never show) are not
;; classified: -> #f. Anything else -> (cons what detail).
(define handled '(w:t w:delText w:tab w:ptab w:br w:cr w:noBreakHyphen w:softHyphen w:sym w:fldChar
                  w:instrText w:delInstrText w:commentReference w:annotationRef w:lastRenderedPageBreak
                  w:footnoteRef w:endnoteRef w:separator w:continuationSeparator w:rPr))
(define date-items '(w:dayShort w:dayLong w:monthShort w:monthLong w:yearShort w:yearLong))

(define (classify-run-item e)
  (case (x-name e)
    [(w:drawing) (classify-drawing e)]
    [(w:pict) (classify-vml e)]
    [(w:object) (cons 'embedded (let ([o (find-desc e (named? "OLEObject"))]) (and o (x-attr o 'ProgID))))]
    [(mc:AlternateContent)
     (define choice (for/first ([k (in-list (x-elements e))] #:when (equal? (local-name k) "Choice")) k))
     (define inner (and choice (for/first ([k (in-list (x-elements choice))]) k)))
     (or (and inner (classify-run-item inner)) (cons 'drawing #f))]
    [(w:footnoteReference) (cons 'footnote (x-attr e 'w:id))]
    [(w:endnoteReference) (cons 'endnote (x-attr e 'w:id))]
    [(w:ruby) (cons 'ruby (ruby-words e))]
    [(w:pgNum) (cons 'page-number #f)]
    [else
     (cond [(memq (x-name e) handled) #f]
           [(memq (x-name e) date-items) (cons 'date-field #f)]
           [else (cons 'unknown (symbol->string (x-name e)))])]))

;; Paragraph-level elements that are neither runs, revisions, containers nor position markers.
(define (classify-inline e)
  (case (x-name e)
    [(m:oMath m:oMathPara) (cons 'equation #f)]
    [(w:sdt) (cons 'content-control (snippet (text-in e)))]
    [(w:subDoc) (cons 'subdocument #f)]
    [else (cons 'unknown (symbol->string (x-name e)))]))

;; Body-level elements other than paragraphs and tables. -> #f for those that are not content.
(define (classify-block e)
  (case (x-name e)
    [(w:sectPr w:bookmarkStart w:bookmarkEnd w:proofErr w:permStart w:permEnd w:moveFromRangeStart w:moveFromRangeEnd
      w:moveToRangeStart w:moveToRangeEnd w:commentRangeStart w:commentRangeEnd w:customXmlInsRangeStart w:customXmlInsRangeEnd
      w:customXmlDelRangeStart w:customXmlDelRangeEnd w:customXmlMoveFromRangeStart w:customXmlMoveFromRangeEnd w:customXmlMoveToRangeStart w:customXmlMoveToRangeEnd
      w:tcPr w:tblPr w:tblGrid w:trPr w:tblPrEx) #f]               ; positions and table structure, not content
    [(w:altChunk) (cons 'imported #f)]
    [(w:sdt) (cons 'content-control (snippet (text-in e)))]
    [(w:customXml) (cons 'tagged (snippet (text-in e)))]
    [(m:oMathPara) (cons 'equation #f)]
    [else (cons 'unknown (symbol->string (x-name e)))]))

(define labels
  '((image "Picture" read-only) (chart "Chart" placeholder) (smartart "SmartArt graphic" placeholder)
    (shape "Shape" placeholder) (group "Grouped drawing" placeholder) (canvas "Drawing canvas" placeholder)
    (drawing "Drawing" placeholder) (vml-shape "Drawing" placeholder) (text-box "Text box" placeholder)
    (embedded "Embedded object" placeholder) (equation "Equation" placeholder) (ruby "Phonetic guide" placeholder)
    (page-number "Page number" placeholder) (date-field "Date" placeholder) (subdocument "Subdocument link" placeholder)
    (form-checkbox "Form check box" placeholder) (form-field "Form field" read-only)
    (content-control "Content control" read-only) (tagged "Tagged content" read-only)
    (imported "Imported content (altChunk)" not-shown) (footnote "Footnote reference" supported)
    (endnote "Endnote reference" supported) (note-mark "Note number" supported) (hidden "Hidden text" hidden) (header-footer "Headers and footers" read-only)
    (layout "Page layout" not-shown) (revision "Changes Rackmac cannot accept or reject" read-only)
    (stale-field "Cross-reference that may be out of date" stale)
    (missing-target "Cross-reference to a bookmark that is gone" stale)
    (page-field "Page number or page reference (Word updates these)" read-only)
    (word-field "Table of contents or index (Word rebuilds these)" read-only)
    (unknown "Unsupported item" placeholder)))
(define (what-label w) (let ([p (assq w labels)]) (if p (cadr p) (symbol->string w))))
(define (what-status w) (let ([p (assq w labels)]) (if p (caddr p) 'placeholder)))
