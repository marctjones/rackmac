#lang racket/base
;; Shapes and text boxes in .docx documents: they show where they are anchored, with their words, and a Save keeps them as they are.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/rally/documents.rkt" document-save!) (only-in "../../rally/rally/draw.rkt" picture-pixels render-picture write-picture)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-spec inline-image-description inline-image-height inline-image-picture inline-image-width inline-image?
                  shown-as-content shown-as?)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-docx/package.rkt" package-ref read-package) "../../rackmac-docx/tests/build.rkt" "../docx.rkt" "../files.rkt" "../workspace.rkt")
(start-shell!)

(define (words w) (format "<w:p><w:r><w:t>~a</w:t></w:r></w:p>" w))
(define (pict inside) (format "<w:p><w:r><w:pict xmlns:v=\"urn:schemas-microsoft-com:vml\">~a</w:pict></w:r></w:p>" inside))
(define (text-box style more) (pict (format "<v:rect style=\"~a\" fillcolor=\"red\" stroked=\"f\"><v:textbox inset=\"0,0,0,0\"><w:txbxContent>~a</w:txbxContent></v:textbox></v:rect>" style more)))
(define file-bytes
  (docx-bytes (string-append (words "Before")
                             (text-box "width:75pt;height:60pt" (words "Kept as high"))
                             (text-box "position:absolute;width:75pt;height:600pt" (words "Only words"))
                             (pict "<v:line from=\"0,0\" to=\"90pt,0\" strokecolor=\"blue\" strokeweight=\"4pt\"/>")
                             (pict "<v:rect style=\"width:9000pt;height:3000pt\"/>")
                             (pict "<v:shapetype id=\"nothing\"/>")
                             (words "After"))))

(define (record view) (view-record (current-workspace) view))
(define (shown view)
  (until "the drawings" (lambda () (hash-has-key? (document-record-derived (record view)) 'wordprocessor-pictures)))
  (for/list ([d (in-list (sort (decoration-set->list (hash-ref (document-record-derived (record view)) 'wordprocessor-pictures)) < #:key decoration-from))])
    (define spec (decoration-spec d))
    (if (shown-as? spec) (shown-as-content spec) spec)))
(define (color-at image x y)
  (define-values (wide _high pixels) (picture-pixels (inline-image-picture image)))
  (define scale (/ wide (inline-image-width image)))
  (define at (* 4 (+ (* wide (inexact->exact (floor (* y scale)))) (inexact->exact (floor (* x scale))))))
  (for/list ([i 3]) (bytes-ref pixels (+ at i))))

(test-case "text boxes and shapes show where their names in brackets were"
  (define view (open-file! (put! "drawn.docx" file-bytes)))
  (define all (shown view))
  (check-equal? (length all) 4)
  (check-true (andmap inline-image? all))
  (define-values (box floating line large) (apply values all))
  (check-equal? (list (inline-image-width box) (inline-image-height box)) '(100 80))
  (check-equal? (color-at box 95 75) '(255 0 0))
  (check-equal? (inline-image-description box) "[Text box: Kept as high]")
  ;; one with a place of its own on the page is as high as its words, as no room was kept for it
  (check-equal? (inline-image-width floating) 100)
  (check-true (< 10 (inline-image-height floating) 40) (format "~a" (inline-image-height floating)))
  (check-equal? (color-at line 60 (/ (inline-image-height line) 2)) '(0 0 255))
  (check-true (and (<= (inline-image-width large) 640) (<= (inline-image-height large) 800)))
  (close-all!))

(test-case "a line that goes straight down has no width, and shows with the others"
  (define line "<v:line from=\"0,0\" to=\"0,90pt\" strokecolor=\"blue\" strokeweight=\"4pt\"/>")
  (define arrow (string-append "<w:p><w:r><w:drawing><wp:inline xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\"><wp:extent cx=\"0\" cy=\"1143000\"/>"
                               "<a:graphic xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"><a:graphicData uri=\"http://schemas.microsoft.com/office/word/2010/wordprocessingShape\">"
                               "<wps:wsp xmlns:wps=\"http://schemas.microsoft.com/office/word/2010/wordprocessingShape\"><wps:cNvCnPr/><wps:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"0\" cy=\"1143000\"/></a:xfrm>"
                               "<a:prstGeom prst=\"line\"><a:avLst/></a:prstGeom><a:ln w=\"38100\"><a:solidFill><a:srgbClr val=\"0000FF\"/></a:solidFill></a:ln></wps:spPr><wps:bodyPr/></wps:wsp>"
                               "</a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>"))
  (define all (shown (open-file! (put! "down.docx" (docx-bytes (string-append (pict line) arrow (text-box "width:75pt;height:60pt" (words "Beside"))))))))
  (check-equal? (length (filter inline-image? all)) 3)
  (close-all!))

(test-case "a Save after a change elsewhere keeps them to the letter"
  (define view (open-file! (put! "kept.docx" file-bytes)))
  (shown view)
  (define (drawings bytes) (regexp-match* #rx#"<w:pict.*?</w:pict>" (package-ref (read-package bytes) "word/document.xml")))
  (define before (drawings (file->bytes (file "kept.docx"))))
  (check-equal? (run! view 'edit-text '((0 6 "Changed"))) 'done)
  (document-save! (file-of view))
  (until "the file" (lambda () (regexp-match? #rx#"Changed" (package-ref (read-package (file->bytes (file "kept.docx"))) "word/document.xml"))))
  (check-equal? (drawings (file->bytes (file "kept.docx"))) before)
  (check-equal? (length before) 5)
  (close-all!))

(test-case "a picture whose size is no whole number shows too"
  (define png (write-picture (render-picture 4 4 (lambda (g) (void)))))
  (check-not-false (picture-shown png 312.4 100/3 1)))
