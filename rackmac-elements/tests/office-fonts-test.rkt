#lang racket/base
;; The fonts that stand in for Office's (rackmac #330). What is checked holds with the real font installed too: a text is as wide in it as in its stand-in.
(require "../../rackmac-shell/tests/isolated.rkt" rackunit racket/file racket/list racket/runtime-path
         (only-in "../../rally/rally/draw.rkt" font lay-out-text styled-run text-layout-width)
         (only-in "../../rally/rally/private/drawing/fonts.rkt" register-font-file!)
         "../../rackmac-kernel/main.rkt" "../../rackmac-shell/tests/support.rkt" "../office-fonts.rkt" (only-in "../../rackmac-shell/slide-text.rkt" families))
(start-shell!)
(define-runtime-path fonts "../fonts")
(define styles '(("Regular" normal normal) ("Bold" bold normal) ("Italic" normal italic) ("BoldItalic" bold italic)))
(define (width name style)
  (text-layout-width
   (lay-out-text (list (styled-run "Whereas the 12 parties agree, in Zürich:" (font #:family (list name 'monospace) #:size 100 #:weight (second style) #:slant (third style)) "#000000")))))

;; each stand-in under a name that no computer has
(define (known-as stand-in) (string-append "Test " stand-in))
(define stand-ins (remove-duplicates (map second office-fonts)))
(for* ([stand-in (in-list stand-ins)] [style (in-list styles)])
  (define file (string-append stand-in "-" (first style) ".ttf"))
  (check-true (register-font-file! (findf (lambda (p) (regexp-match? (regexp-quote file) (path->string p))) (find-files file-exists? fonts)) (known-as stand-in)) file))

(test-case "a text in a font of Office's is as wide as in its stand-in, in each style"
  (for* ([f (in-list office-fonts)] #:unless (regexp-match? #rx"^Aptos|Light$|^Helvetica$|^Times$|^Courier$|^DengXian$|^SimSun$|Narrow$|^Tahoma$|[^a-zA-Z ]" (first f)) [style (in-list styles)])
    (check-equal? (office-font (first f)) (first f))
    (check-= (width (first f) style) (width (known-as (second f)) style) 5 (format "~a ~a" f style))))

(test-case "every font of the list is there once it was named, and is not the last resort"
  (for ([f (in-list office-fonts)] #:unless (equal? (second f) "LiberationMono"))
    (void (office-font (first f)))
    (check-true (> (abs (- (width (first f) (first styles)) (width "No Such Font" (first styles)))) 5) (first f))))

(test-case "a name is found however it is written, and one that is not of Office's stays as it is"
  (check-equal? (office-font "times NEW roman") "Times New Roman")
  (check-equal? (office-font "Garamond") "Garamond")
  (check-equal? (map office-font '("TimesNewRoman,Bold" "ArialMT" "Garamond,Italic" "" ", ")) '("Times New Roman" "Arial" "Garamond" "Arial" "Arial"))
  (check-equal? (map font-there? '("calibri" "等线" "No Such Font")) '(#t #t #f))
  (check-equal? (families " calibri") '("Calibri" sans-serif)))

(test-case "a part that styles a text with such a font has it"
  (define style
    (part-started
     (load-approved! (part-folder 'styled '((needs (view elements))) '(require rackmac/editor) '(provide start)
                                  '(define (start grants) (lambda (family) (text-style-family (text-style #:weight 'bold #:family family))))))))
  (check-equal? (style "cambria") "Cambria")
  (check-equal? (style 'code) 'code)
  (check-equal? (style #f) #f)
  (check-= (width "Cambria" (second styles)) (width (known-as "Caladea") (second styles)) 5))

(test-case "each family has its licence beside it"
  (for ([folder (in-list (directory-list fonts #:build? #t))])
    (check-true (for/or ([name '("OFL.txt" "LICENSE")]) (and (file-exists? (build-path folder name)) (regexp-match? #rx"SIL OPEN FONT LICENSE" (file->string (build-path folder name))))) (path->string folder))))
