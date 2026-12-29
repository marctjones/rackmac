#lang racket/base
;; Charts in .docx documents: they show in their place, a Save keeps them as they are, and one that is deleted leaves nothing in the file.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/rally/documents.rkt" document-save!) (only-in "../../rally/rally/draw.rkt" picture-pixels)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-spec inline-image-description inline-image-height inline-image-picture inline-image-width inline-image?
                  shown-as-content shown-as?)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-properties property-set->list)
         (only-in "../../rackmac-docx/package.rkt" package->bytes package-names package-ref package-set read-package) "../../rackmac-docx/tests/build.rkt" "../docx.rkt" "../files.rkt" "../workspace.rkt")
(start-shell!)

(define drawing "http://schemas.openxmlformats.org/drawingml/2006/")
(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships/")
(define (relations . all)
  (format "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~a</Relationships>"
          (string-append* (for/list ([r (in-list all)]) (format "<Relationship Id=\"~a\" Type=\"~a~a\" Target=\"~a\"/>" (first r) office (second r) (third r))))))
(define (words w) (format "<w:p><w:r><w:t>~a</w:t></w:r></w:p>" w))
(define (frame id about [wide 1905000])      ; 200 by 100 pixels
  (format (string-append "<w:p><w:r><w:drawing><wp:inline xmlns:wp=\"~awordprocessingDrawing\"><wp:extent cx=\"~a\" cy=\"952500\"/><wp:docPr id=\"1\" name=\"Chart\" descr=\"~a\"/>"
                         "<a:graphic xmlns:a=\"~amain\"><a:graphicData uri=\"~achart\"><c:chart xmlns:c=\"~achart\" r:id=\"~a\"/></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")
          drawing wide about drawing drawing drawing id))
;; Both bars are as high as the plot, in the first colour of the theme; the plot is the whole chart.
(define (chart kind secret [more ""])
  (format (string-append "<c:chartSpace xmlns:c=\"~achart\" xmlns:a=\"~amain\"><c:chart><c:autoTitleDeleted val=\"1\"/><c:plotArea><c:layout><c:manualLayout><c:layoutTarget val=\"inner\"/>"
                         "<c:xMode val=\"edge\"/><c:yMode val=\"edge\"/><c:x val=\"0.1\"/><c:y val=\"0.1\"/><c:w val=\"0.8\"/><c:h val=\"0.6\"/></c:manualLayout></c:layout>"
                         "<c:~a><c:barDir val=\"col\"/><c:ser><c:idx val=\"0\"/><c:tx><c:v>~a</c:v></c:tx><c:cat><c:strLit><c:pt idx=\"0\"><c:v>May</c:v></c:pt><c:pt idx=\"1\"><c:v>June</c:v></c:pt></c:strLit></c:cat>"
                         "<c:val><c:numLit><c:pt idx=\"0\"><c:v>5</c:v></c:pt><c:pt idx=\"1\"><c:v>5</c:v></c:pt></c:numLit></c:val></c:ser><c:gapWidth val=\"0\"/><c:axId val=\"1\"/><c:axId val=\"2\"/></c:~a>"
                         "<c:catAx><c:axId val=\"1\"/><c:axPos val=\"b\"/></c:catAx><c:valAx><c:axId val=\"2\"/><c:scaling><c:max val=\"5\"/><c:min val=\"0\"/></c:scaling><c:axPos val=\"l\"/></c:valAx>"
                         "</c:plotArea></c:chart>~a</c:chartSpace>")
          drawing drawing kind secret kind more))
(define (colors tag inner-tag accent) (format "<a:~a xmlns:a=\"~amain\">~a<a:clrScheme name=\"x\"><a:accent1><a:srgbClr val=\"~a\"/></a:accent1></a:clrScheme>~a</a:~a>" tag drawing (if inner-tag "<a:themeElements>" "") accent (if inner-tag "</a:themeElements>" "") tag))
(define report
  (package->bytes
   (for/fold ([p (make-package (doc-xml (string-append (words "Before") (frame "rIdA" "") (words "Between") (frame "rIdB" "Sales by month") (frame "rIdC" "A web of numbers" 19050000) (words "After")))
                               #:parts (list (cons "word/theme/theme1.xml" (colors "theme" #t "FF0000"))))])
             ([part (in-list (list (cons "word/charts/chart1.xml" (chart "barChart" "FirstSeries")) (cons "word/charts/chart2.xml" (chart "barChart" "SecondSeries" (format "<c:externalData xmlns:r=\"~a\" r:id=\"rId2\"/>" (regexp-replace #rx"/$" office "")))) (cons "word/charts/chart3.xml" (chart "radarChart" "ThirdSeries"))
                                   (cons "word/theme/themeOverride1.xml" (colors "themeOverride" #f "0000FF")) (cons "word/embeddings/book1.xlsx" "WorkbookSecret")
                                   (cons "word/charts/_rels/chart2.xml.rels" (relations '("rId1" "themeOverride" "../theme/themeOverride1.xml") '("rId2" "package" "../embeddings/book1.xlsx")))))])
     (define with (package-set p (car part) (string->bytes/utf-8 (cdr part))))
     (package-set with "word/_rels/document.xml.rels"
                  (regexp-replace #rx#"</Relationships>$" (regexp-replace* #rx#"<Relationship Id=\"rId[ABC]\"[^>]*>" (package-ref with "word/_rels/document.xml.rels") #"")
                                  (string->bytes/utf-8 (string-append (regexp-replace #rx"^<Relationships[^>]*>" (relations '("rIdA" "chart" "charts/chart1.xml") '("rIdB" "chart" "charts/chart2.xml") '("rIdC" "chart" "charts/chart3.xml")) ""))))))))

(define (record view) (view-record (current-workspace) view))
(define (objects view) (map fourth (filter (lambda (p) (eq? (third p) 'word-object)) (property-set->list (document-properties (document-record-value (record view)))))))
(define (shown view)
  (until "the charts" (lambda () (hash-has-key? (document-record-derived (record view)) 'wordprocessor-pictures)))
  (for/list ([d (in-list (sort (decoration-set->list (hash-ref (document-record-derived (record view)) 'wordprocessor-pictures)) < #:key decoration-from))])
    (define spec (decoration-spec d))
    (if (shown-as? spec) (shown-as-content spec) spec)))
(define (color-at image x y)
  (define-values (wide _high pixels) (picture-pixels (inline-image-picture image)))
  (define scale (/ wide (inline-image-width image)))
  (define at (* 4 (+ (* wide (inexact->exact (floor (* y scale)))) (inexact->exact (floor (* x scale))))))
  (for/list ([i 3]) (bytes-ref pixels (+ at i))))
(define (near? a b) (andmap (lambda (a b) (< (abs (- a b)) 12)) a b))
(define (saved name) (read-package (file->bytes (file name))))

(test-case "a chart shows in its place, in the colours of the document or in its own"
  (define view (open-file! (put! "report.docx" report)))
  (check-equal? (map first (objects view)) '(chart chart chart))
  (check-equal? (map (lambda (o) (list (length (third o)) (take (third o) 4))) (take (objects view) 2))
                '((7 ("word/charts/chart1.xml" 200 100 "")) (7 ("word/charts/chart2.xml" 200 100 "Sales by month"))))
  (define-values (one two three) (apply values (shown view)))
  (check-true (and (inline-image? one) (inline-image? two)))
  (check-equal? (map inline-image-width (list one two)) '(200 200))
  (check-equal? (map inline-image-height (list one two)) '(100 100))
  (check-true (near? (color-at one 60 40) '(255 0 0)) (format "~a" (color-at one 60 40)))
  (check-true (near? (color-at two 60 40) '(0 0 255)) (format "~a" (color-at two 60 40)))
  (check-equal? (color-at one 3 3) '(255 255 255))
  (check-regexp-match #rx"FirstSeries: May 5, June 5" (inline-image-description one))
  ;; what is not drawn says why
  (check-regexp-match #rx"^\\[This chart is a radar chart.*stays in the file.\\]$" three)
  (close-all!))

(test-case "a change elsewhere draws no chart again, and a Save keeps them all as they were"
  (define view (open-file! (put! "report.docx" report)))
  (define before (shown view))
  (check-equal? (run! view 'edit-text '((0 6 "Earlier"))) 'done)
  (until "the new places" (lambda () (let ([now (shown view)]) (and (= (length now) 3) (string-prefix? (text-in view) "Earlier")))))
  (check-eq? (inline-image-picture (first (shown view))) (inline-image-picture (first before)))
  (document-save! (file-of view))
  (define-values (was is) (values (read-package report) (saved "report.docx")))
  (for ([name (in-list (package-names was))] #:when (regexp-match? #rx"chart|theme|embed" name)) (check-equal? (package-ref is name) (package-ref was name) name))
  (check-equal? (regexp-match* #rx#"<w:drawing>.*?</w:drawing>" (package-ref is "word/document.xml")) (regexp-match* #rx#"<w:drawing>.*?</w:drawing>" (package-ref was "word/document.xml")))
  (check-equal? (file-faults (file->bytes (file "report.docx"))) (file-faults report))
  (close-all!))

(test-case "a chart that is deleted leaves neither its numbers nor its workbook in the file"
  (define view (open-file! (put! "report.docx" report)))
  (define at (caar (regexp-match-positions #rx"\uFFFC\nBetween\n\uFFFC" (text-in view))))
  (define second-one (+ at (string-length "\uFFFC\nBetween\n")))
  (check-equal? (run! view 'edit-text (list (list second-one (add1 second-one) ""))) 'done)
  (document-save! (file-of view))
  (define left (saved "report.docx"))
  (define all (apply bytes-append (for/list ([n (in-list (package-names left))]) (package-ref left n))))
  (check-equal? (for/list ([w '(#"FirstSeries" #"SecondSeries" #"WorkbookSecret" #"ThirdSeries")]) (and (regexp-match? w all) #t)) '(#t #f #f #t))
  (close-all!))

(test-case "damaged charts say so"
  (check-equal? (chart-shown #"<nothing" #f #f 100 50 1 4/3) '(#f . "This chart cannot be shown. It is damaged."))
  (check-regexp-match #rx"Office 2016" (cdr (chart-shown #"<cx:chartSpace xmlns:cx=\"http://schemas.microsoft.com/office/drawing/2014/chartex\"><cx:chartData/><cx:chart/></cx:chartSpace>" #f #f 100 50 1 4/3))))
