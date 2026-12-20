#lang racket/base
;; The .docx page in light and dark (rackmac/docx-theme.rkt): the page, automatic text, selection,
;; comment fill and table colors follow the tokens; a file's own colors are kept when readable and
;; lightened just enough when not; light changes nothing. Pure data, no window.
(require "no-front.rkt")
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/list
         "../rackmac/ext/word/docx-theme.rkt" "../rackmac/ext/word/docx-render.rkt" "../rackmac/doc-style.rkt"
         (only-in "../rackmac/ui/tokens.rkt" token-hex contrast-ratio))

(define (bare role app) (substring (token-hex role app) 1))
(define (ratio a b) (contrast-ratio (string-append "#" a) (string-append "#" b)))

(test-case "light: a white page, black text, Word's pale yellow comment"
  (define p (docx-palette 'light))
  (check-equal? (hash-ref p 'page) "FFFFFF")
  (check-equal? (hash-ref p 'text) "000000")
  (check-equal? (hash-ref p 'comment) "FFF2A8")
  (check-equal? (hash-ref p 'selection) (bare 'selection 'light)))

(test-case "dark: the page, text, selection, caret, comment and table colors are the dark tokens"
  (define p (docx-palette 'dark))
  (check-equal? (hash-ref p 'page) (bare 'surface 'dark))
  (check-equal? (hash-ref p 'text) (bare 'text 'dark))
  (check-equal? (hash-ref p 'caret) (bare 'text 'dark))
  (check-equal? (hash-ref p 'placeholder) (bare 'text-2 'dark))
  (check-equal? (hash-ref p 'selection) (bare 'selection 'dark))
  (check-equal? (hash-ref p 'comment) (bare 'match 'dark))
  (check-equal? (table-palette 'dark) (hasheq 'border (bare 'stroke 'dark) 'shade (bare 'line-highlight 'dark)))
  (check-equal? (table-palette 'light) (hasheq 'border (bare 'stroke 'light) 'shade (bare 'line-highlight 'light))))

(test-case "every palette color differs between light and dark, except none by accident"
  (define l (docx-palette 'light)) (define d (docx-palette 'dark))
  (for ([k (in-list (hash-keys l))])
    (check-not-equal? (hash-ref l k) (hash-ref d k) (format "~a" k))))

(test-case "text and labels are readable on the page, and the comment fill keeps text readable, in both"
  (for ([app '(light dark)])
    (define p (docx-palette app))
    (check-true (>= (ratio (hash-ref p 'text) (hash-ref p 'page)) 4.5) (format "~a text on page" app))
    (check-true (>= (ratio (hash-ref p 'placeholder) (hash-ref p 'page)) 4.5) (format "~a label on page" app))
    (check-true (>= (ratio (hash-ref p 'text) (hash-ref p 'comment)) 4.5) (format "~a text on comment fill" app))
    (check-true (>= (ratio (hash-ref p 'text) (hash-ref p 'selection)) 4.5) (format "~a text on selection" app))))

(define (run color #:bg [bg #f] #:under [u #f])
  (hasheq 'color color 'background bg 'underline-color u 'strike-color #f))

(test-case "light is the identity: the file's colors were chosen for white"
  (define r (run "1F3864" #:bg "FFFF00" #:under "C00000"))
  (check-equal? (adapt-run-colors r 'light) r))

(test-case "dark: automatic and explicit black become the palette's text, never the file's black on dark paper"
  (check-equal? (hash-ref (adapt-run-colors (run "000000") 'dark) 'color) (bare 'text 'dark)))

(test-case "dark: a color that is already readable is kept; one that is not is lightened, keeping its hue"
  (define page (bare 'surface 'dark))
  (check-equal? (hash-ref (adapt-run-colors (run "FFD966") 'dark) 'color) "FFD966" "light amber stays")
  (define navy (hash-ref (adapt-run-colors (run "1F3864") 'dark) 'color))
  (check-not-equal? navy "1F3864")
  (check-true (>= (ratio navy page) 4.5) "readable now")
  (define (chan hex i) (string->number (substring hex (* 2 i) (+ 2 (* 2 i))) 16))
  (check-true (> (chan navy 2) (chan navy 0)) "still blue-ish")
  (define red (hash-ref (adapt-run-colors (run "C00000") 'dark) 'color))
  (check-true (>= (ratio red page) 4.5)))

(test-case "dark: text on a highlight or shading is judged against it, not the page"
  (check-equal? (hash-ref (adapt-run-colors (run "000000" #:bg "FFFF00") 'dark) 'color) "000000" "black on yellow")
  (check-equal? (hash-ref (adapt-run-colors (run "000000" #:bg "1F3864") 'dark) 'color) (bare 'text 'dark) "light on navy")
  (define blue-on-yellow (hash-ref (adapt-run-colors (run "0000FF" #:bg "FFFF00") 'dark) 'color))
  (check-true (>= (ratio blue-on-yellow "FFFF00") 4.5)))

(test-case "dark: revision underline and strike colors stay visible (3:1) on the dark page"
  (define r (adapt-run-colors (hash 'color "C00000" 'background #f 'underline-color "C00000" 'strike-color "0055D4") 'dark))
  (for ([k '(underline-color strike-color)])
    (check-true (>= (ratio (hash-ref r k) (bare 'surface 'dark)) 3.0) (format "~a" k)))
  (check-false (hash-ref (adapt-run-colors (run "000000") 'dark) 'underline-color) "absent stays absent"))

(test-case "readable-on: a readable color is returned as is; the result is never worse than the input"
  (check-equal? (readable-on "FFFFFF" "1C1C1C") "FFFFFF")
  (check-equal? (readable-on "000000" "FFFFFF") "000000")
  (check-true (>= (ratio (readable-on "2A2A28" "1C1C1C") "1C1C1C") 4.5))
  (check-true (>= (ratio (readable-on "F0F0F0" "F8F8F6") "F8F8F6") 4.5) "light text on light moves darker"))

(test-case "every Word highlight color: author text on it is readable in dark after adaptation"
  (for ([h '("FFFF00" "00FF00" "00FFFF" "FF00FF" "0000FF" "FF0000" "000080" "008080" "008000" "800080" "800000" "808000" "808080" "C0C0C0" "000000" "FFFFFF")])
    (define c (hash-ref (adapt-run-colors (run "000000" #:bg h) 'dark) 'color))
    (check-true (>= (ratio c h) 3.0) (format "~a: ~a on it is ~a" h c (ratio c h)))))

(test-case "the page rule: a .docx page is white by default, the surface in dark only with the setting; notes and Docling always the surface"
  (check-eq? (page-paper 'docx 'dark #f) 'white)
  (check-eq? (page-paper 'docx 'dark #t) 'appearance)
  (check-eq? (page-paper 'docx 'light #t) 'white)
  (check-eq? (docx-page-appearance 'dark #f) 'light "the default page is drawn in the light palette in Dark Mode")
  (for ([k '(markdown docling)] [app '(light dark)])
    (check-eq? (page-paper k app #f) 'appearance)))
