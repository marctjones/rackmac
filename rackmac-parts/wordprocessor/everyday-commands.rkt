#lang rackmac/part
;; The formatting that office work needs every day, beside bold and alignment: font, size, colour and highlighting of the selected words, and how far apart lines are. Each is
;; said of the words or paragraphs themselves, never of a style of the file, so nothing else in the document changes with them.
(require racket/list rackmac/docx rackmac/shell rackmac/text "format.rkt")
(provide add-everyday-commands!)

(define (add-everyday-commands! here)
  (define (add! name title help run group order argument #:toolbar [toolbar #f])
    (add-command! here name title help run #f group order #:arguments (list argument) #:margins? #t)
    (when toolbar (register! 'toolbar-item name (toolbar-item name (first toolbar) 30 (second toolbar)) #:scope here)))
  (add! 'wordprocessor-font "F&ont\u2026" "Gives the selected words another font." (lambda (ctx font) (give! ctx "Font" 'word-font font)) 15 10 #:toolbar '(text-font 2)
        (make-argument 'font (one-of-type "font" fonts-for) #:prompt "Font" #:default (lambda (ctx) (said-here ctx 'word-font))))
  (add! 'wordprocessor-text-size "Text Si&ze\u2026" "Gives the selected words the size you type, in points." (lambda (ctx n) (give! ctx "Text Size" 'word-size (points n))) 15 20 #:toolbar '(text-font-size 4)
        (make-argument 'size number-type #:prompt "Size in points" #:default (lambda (ctx) (let ([n (said-here ctx 'word-size)]) (and n (if (integer? n) n (exact->inexact n)))))))
  (add! 'wordprocessor-text-color "Te&xt Color\u2026" "Gives the selected words the color you pick." (lambda (ctx name) (give! ctx "Text Color" 'word-color (named name colors))) 15 30 #:toolbar '(text-color 22)
        (make-argument 'color (one-of-type "color" (map car colors)) #:prompt "Color"))
  (add! 'wordprocessor-highlight "&Highlight\u2026" "Marks the selected words with a color, as with a highlighter, or takes the mark away."
        (lambda (ctx name) (give! ctx "Highlight" 'word-highlight (named name highlights))) 15 40 #:toolbar '(highlight 24)
        (make-argument 'color (one-of-type "color" (map car highlights)) #:prompt "Highlight with"))
  (add! 'wordprocessor-line-spacing "Line S&pacing\u2026" "Sets how far apart the lines of the selected paragraphs are."
        (lambda (ctx name) (line-spacing! ctx (named name spacings))) 50 5 #:toolbar '(text-line-spacing 40)
        (make-argument 'spacing (one-of-type "line spacing" (map car spacings)) #:prompt "Line spacing")))

(define (named name all) (cdr (assoc name all)))
;; #f is what the text's own colour is, which is dark on a light window and light on a dark one.
(define colors
  '(("Automatic" . #f) ("Gray" . "#7f7f7f") ("Dark Red" . "#c00000") ("Red" . "#ff0000") ("Orange" . "#ffc000") ("Yellow" . "#ffff00") ("Light Green" . "#92d050") ("Green" . "#00b050")
    ("Light Blue" . "#00b0f0") ("Blue" . "#0070c0") ("Dark Blue" . "#002060") ("Purple" . "#7030a0") ("White" . "#ffffff")))
;; Those that Word's highlighter has.
(define highlights
  '(("Yellow" . "#ffff00") ("Bright Green" . "#00ff00") ("Turquoise" . "#00ffff") ("Pink" . "#ff00ff") ("Red" . "#ff0000") ("Light Gray" . "#c0c0c0") ("None" . #f)))
;; In 240ths of a line, as the file has them.
(define spacings '(("Single" . (240 "auto")) ("1.15 Lines" . (276 "auto")) ("1.5 Lines" . (360 "auto")) ("Double" . (480 "auto"))))
(define usual-fonts
  '("Aptos" "Arial" "Arial Narrow" "Book Antiqua" "Bookman Old Style" "Calibri" "Cambria" "Century Schoolbook" "Consolas" "Courier New" "Garamond" "Georgia" "Gill Sans MT" "Helvetica" "Liberation Sans"
    "Liberation Serif" "Palatino Linotype" "Segoe UI" "Tahoma" "Times New Roman" "Trebuchet MS" "Verdana"))

;; Those of the document first, the one with the most text before the others.
(define (fonts-for ctx)
  (define letters
    (for/fold ([h (hash)]) ([p (in-list (property-set->list (document-properties (document-at ctx))))] #:when (eq? (third p) 'word-font))
      (hash-update h (fourth p) (lambda (n) (+ n (- (second p) (first p)))) 0)))
  (define its (sort (hash-keys letters) > #:key (lambda (font) (hash-ref letters font))))
  (append its (remove* its usual-fonts)))

;; The files have sizes in halves of a point, up to this one.
(define most-points 1638)
(define (points n)
  (unless (and (rational? n) (<= 1 n most-points)) (error (format "Type a size from 1 to ~a points." most-points)))
  (/ (inexact->exact (round (* 2 n))) 2))

;; What the first of the selected letters has, or the one before the caret.
(define (said-here ctx key)
  (define document (document-at ctx))
  (define-values (from to) (let ([s (selection-at ctx)]) (values (first s) (second s))))
  (define (at place) (and (<= 0 place) (< place (rope-length (document-text document))) (hash-ref (property-set-at (document-properties document) place) key #f)))
  (if (< from to) (at from) (or (at (sub1 from)) (at from))))

(define (give! ctx label key value)
  (define document (document-at ctx))
  (define-values (from to) (chosen-words document (selection-at ctx)))
  (define stretches (words-in document from to))
  (when (null? stretches) (error (if (< from to) "That part of the document cannot be changed here." "Select the words first.")))
  (letters-said! ctx label stretches key value))

(define (line-spacing! ctx spacing)
  (define document (document-at ctx))
  (define ends (ends-in document (selection-at ctx)))
  (when (null? ends) (error "That part of the document cannot be changed here."))
  (commit! ctx "Line Spacing"
           (for*/list ([end (in-list ends)] [at (in-list (breaks-of document end))]
                       #:unless (equal? (hash-ref (property-set-at (document-properties document) at) 'word-line-spacing #f) spacing))
             (list at (add1 at) 'word-line-spacing spacing))
           '()))
