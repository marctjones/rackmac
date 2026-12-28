#lang racket/base
;; What drawings.rkt reads of shapes, text boxes and groups, in both ways that Word writes them.
(require rackunit racket/list racket/string "build.rkt" "../drawings.rkt" "../model.rkt" "../text.rkt")

(define spaces (string-append "xmlns:v=\"urn:schemas-microsoft-com:vml\" xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\" "
                              "xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\" xmlns:wps=\"http://schemas.microsoft.com/office/word/2010/wordprocessingShape\" "
                              "xmlns:wpg=\"http://schemas.microsoft.com/office/word/2010/wordprocessingGroup\""))
(define (pict inside) (format "<w:p><w:r><w:pict ~a>~a</w:pict></w:r></w:p>" spaces inside))
(define (modern kind uri inside)      ; 100 by 50 points
  (format (string-append "<w:p><w:r><w:drawing ~a><wp:~a><wp:extent cx=\"1270000\" cy=\"635000\"/><a:graphic><a:graphicData uri=\"http://schemas.microsoft.com/office/word/2010/~a\">~a"
                         "</a:graphicData></a:graphic></wp:~a></w:drawing></w:r></w:p>") spaces kind uri inside kind))
(define (box x y w h look [more ""])
  (format (string-append "<wps:wsp><wps:spPr><a:xfrm><a:off x=\"~a\" y=\"~a\"/><a:ext cx=\"~a\" cy=\"~a\"/></a:xfrm>~a</wps:spPr>~a</wps:wsp>") x y w h look more))
(define (words s) (format "<w:txbxContent><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>~a</w:t></w:r></w:p></w:txbxContent>" s))

(define (objects body) (for/list ([s (in-list (word-text-settings (docx->text (open-docx (docx-bytes body)))))] #:when (eq? (third s) 'word-object)) (fourth s)))
(define (detail body) (third (first (objects body))))
(define (drawn body) (data->drawing (fifth (detail body))))
(define (only body) (first (drawing-shapes (drawn body))))
(define (text-of s) (car (body-words (shape-body s))))

(test-case "a text box of either kind has its words, and what the text says of it is data"
  (define its (modern "anchor" "wordprocessingShape"
                      (box 5 5 1270000 635000 "<a:prstGeom prst=\"roundRect\"><a:avLst/></a:prstGeom><a:solidFill><a:srgbClr val=\"FF0000\"/></a:solidFill><a:ln w=\"25400\"><a:solidFill><a:srgbClr val=\"0000FF\"/></a:solidFill></a:ln>"
                           (string-append "<wps:txbx>" (words "In the box") "</wps:txbx><wps:bodyPr lIns=\"0\" anchor=\"ctr\" vert=\"vert270\"/>"))))
  (define s (only its))
  (check-equal? (map (lambda (v) (if (real? v) (round v) v)) (take (detail its) 4)) (list "In the box" 133.0 67.0 "In the box"))
  (check-true (drawing-floats? (drawn its)))
  (check-equal? (second (shape-form s)) "roundRect")
  (check-equal? (list (shape-fill s) (vector-ref (shape-line s) 0) (vector-ref (shape-line s) 1)) '("#ff0000" 2.0 "#0000ff"))
  (check-equal? (text-of s) "In the box\n")
  (check-not-false (member '(0 10 bold #t) (cdr (body-words (shape-body s)))))
  (check-equal? (list (body-insets (shape-body s)) (body-anchor (shape-body s)) (body-turn (shape-body s))) '((0 3.6 7.2 3.6) middle 270))
  (define old (only (pict (string-append "<v:rect style=\"position:absolute;width:100pt;height:50pt\" fillcolor=\"yellow\" strokecolor=\"#00f\" strokeweight=\"3pt\"><v:textbox inset=\"0,1mm,,\">" (words "Older") "</v:textbox></v:rect>"))))
  (check-equal? (text-of old) "Older\n")
  (check-equal? (list (shape-fill old) (vector-ref (shape-line old) 0) (vector-ref (shape-line old) 1)) '("#ffff00" 3.0 "#0000ff"))
  (check-equal? (map (lambda (n) (exact->inexact (/ (round (* 10 n)) 10))) (body-insets (shape-body old))) '(0.0 2.8 7.2 3.6)))

(test-case "a line goes the way that it was drawn, and a group keeps its own lengths"
  (define line (only (pict "<v:line from=\"10pt,60pt\" to=\"110pt,20pt\"><v:stroke endarrow=\"block\" dashstyle=\"dash\"/></v:line>")))
  (check-equal? (shape-spot line) (spot 0 0 100 40 0 #f #t))
  (check-equal? (list (vector-ref (shape-line line) 2) (vector-ref (shape-line line) 3) (vector-ref (shape-line line) 4)) '(dash #f #t))
  (define group (only (pict "<v:group style=\"width:200pt;height:100pt\" coordorigin=\"1000,500\" coordsize=\"4000,2000\"><v:oval style=\"left:1000;top:500;width:2000;height:1000\" filled=\"f\"/></v:group>")))
  (check-equal? (shape-group-room group) '(1000 500 4000 2000))
  (define oval (first (shape-group-shapes group)))
  (check-equal? (list (shape-spot oval) (shape-fill oval) (second (shape-form oval))) (list (spot 1000 500 2000 1000 0 #f #f) #f "ellipse")))

(test-case "a shape's own path is in parts of its box, and word art is words"
  (define free (only (pict "<v:shape style=\"width:10pt;height:10pt\" coordsize=\"100,200\" path=\"m,l100,,50,200xe\"/>")))
  (check-equal? (shape-form free) '(steps ((move 0 0) (line 1 0) (line 1/2 1) (close))))
  (define art (only (pict "<v:shape style=\"width:100pt;height:30pt\" fillcolor=\"#0f0\"><v:textpath string=\"Hello\"/></v:shape>")))
  (check-equal? (list (text-of art) (body-fits? (shape-body art)) (shape-fill art) (shape-line art)) '("Hello\n" #t #f #f)))

(test-case "what is wrong or endless in a file is not there, and the rest is"
  (for ([bad (in-list (list "<v:line from=\"x\" to=\"\"/>" "<v:polyline points=\"1\"/>" "<v:shape path=\"m l q @1\" coordsize=\"0,0\"/>" "<v:rect style=\"width:-5pt;height:abc;rotation:up\" fillcolor=\"none of these\"/>"
                            "<v:group coordsize=\"0,0\"><v:rect/></v:group>" "<v:group/>"))])
    (check-equal? (length (objects (pict bad))) 1 bad))
  (check-false (detail (pict "<v:shapetype id=\"a\"/>")))
  (define deep (for/fold ([its (words "Deep")]) ([_ 60]) (format "<w:txbxContent>~a</w:txbxContent>" (pict (format "<v:rect><v:textbox>~a</v:textbox></v:rect>" its)))))
  (check-equal? (length (objects (pict (format "<v:rect><v:textbox>~a</v:textbox></v:rect>" deep)))) 1))
