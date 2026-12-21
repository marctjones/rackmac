#lang racket/base
;; The .docx page in light and dark (docs/PRODUCT.md, "Look"). A Word file stores its own colors, chosen
;; for white paper, so a dark page cannot just swap the background: dark-blue headings, black text and
;; yellow highlights would turn unreadable or glaring. Like Word's own dark page, the surface and the
;; text Word calls "automatic" follow the appearance, and every color the file *chose* is kept when it
;; is readable and moved just far enough toward light (or dark) when it is not. Pure data over
;; ui/tokens.rkt, so docx-view.rkt only translates it into NSColor and every rule here is tested without
;; a window. Light is exactly what the view always drew: a white page and black text.
(require racket/list racket/string "../../ui/tokens.rkt" "../../settings.rkt"
         (only-in "../../doc-style.rkt" register-page-paper!))
(provide docx-palette readable-on adapt-run-colors docx-comment-fill table-palette docx-page-appearance)

;; ---- the page in Dark Mode (docs/DOCLING-MODE-DESIGN.md §11.7, decision R5, rule C; the opt-in added 2026-10-20) ----
;;
;; A .docx file carries its author's text colors, highlights and shading, chosen for white paper, so by rule C
;; its page stays white in every appearance. The owner chose (2026-10-20) to make a dark Word page an opt-in:
;; with "Dark Word pages in Dark Mode" on, a dark appearance gives the .docx page the dark surface, the file's
;; colors kept when readable and lightened when not (below, as Word's own dark page does). Word registers this
;; rule with the core's page registry (doc-style.rkt `page-paper`); with Word left out nothing names it.
(define-setting docx-page-follows-theme
  #:contract boolean?
  #:default #f
  #:category "Appearance"
  #:label "Dark Word pages in Dark Mode"
  #:doc "Give a Word document a dark page in Dark Mode, as Word's own dark page does. It recolours the author's text, highlights and shading to stay readable, so the page may then look different from Word. Off: a Word page is white in every theme.")

;; The palette the .docx page is drawn in: 'dark only when the setting is on and the appearance is dark.
(define (docx-page-appearance [appearance current-appearance] [follows? (setting-ref 'docx-page-follows-theme)])
  (if (and follows? (eq? appearance 'dark)) 'dark 'light))

;; Word's page: white paper, or the editor surface when its palette is dark.
(register-page-paper! 'docx
                      (lambda (appearance [follows? (setting-ref 'docx-page-follows-theme)])
                        (if (eq? (docx-page-appearance appearance follows?) 'dark) 'appearance 'white)))

(define (bare hex) (substring hex 1))
(define (->hex s) (string-append "#" s))

;; The page's role colors as "RRGGBB" in `appearance`: the page, automatic text, labels Rackmac adds
;; (a placeholder's name), the selection, the caret, and the fill and rule of comments and tables.
(define (docx-palette [appearance current-appearance])
  (define light? (eq? appearance 'light))
  (hasheq 'page (if light? "FFFFFF" (bare (token-hex 'surface appearance)))
          'text (if light? "000000" (bare (token-hex 'text appearance)))
          'placeholder (bare (token-hex 'text-2 appearance))
          'selection (bare (token-hex 'selection appearance))
          'caret (bare (token-hex 'text appearance))
          'comment (docx-comment-fill appearance)
          'table-border (bare (token-hex 'stroke appearance))
          'table-shade (bare (token-hex 'line-highlight appearance))))

;; The highlight behind commented text: Word's pale yellow on white, the ochre family on dark paper.
(define (docx-comment-fill [appearance current-appearance])
  (if (eq? appearance 'light) "FFF2A8" (bare (token-hex 'match appearance))))

;; Table rules and shading, for rd-tabs-view: the same tokens as a Docling table (docling-table.rkt).
(define (table-palette [appearance current-appearance])
  (define p (docx-palette appearance))
  (hasheq 'border (hash-ref p 'table-border) 'shade (hash-ref p 'table-shade)))

;; ---- readable colors ---------------------------------------------------------------------------

(define (rgb hex) (let ([n (string->number hex 16)])
                    (list (quotient n 65536) (modulo (quotient n 256) 256) (modulo n 256))))
(define (hex-of c)
  (string-upcase (apply string-append
                        (for/list ([v (in-list c)])
                          (let ([s (number->string (max 0 (min 255 (inexact->exact (round v)))) 16)])
                            (if (= 1 (string-length s)) (string-append "0" s) s))))))
(define (ratio a b) (contrast-ratio (->hex a) (->hex b)))
(define (dark-surface? hex) (< (ratio hex "000000") (ratio hex "FFFFFF")))
(define (mix a b t) (for/list ([x (in-list (rgb a))] [y (in-list (rgb b))]) (+ x (* t (- y x)))))

;; `fg` ("RRGGBB") as it should be drawn on `bg`: itself when it already has `min-ratio` against it,
;; else the least change toward white (on a dark background) or black (on a light one) that does.
;; Hue is kept, so a red revision stays red and a navy heading stays blue-ish, only lighter.
(define (readable-on fg bg [min-ratio 4.5])
  (cond
    [(>= (ratio fg bg) min-ratio) fg]
    [else
     (define target (if (dark-surface? bg) "FFFFFF" "000000"))
     (or (for/first ([step (in-range 1 21)]
                     #:when (>= (ratio (hex-of (mix fg target (/ step 20.0))) bg) min-ratio))
           (hex-of (mix fg target (/ step 20.0))))
         target)]))

;; A run hash from docx-render.rkt's run-spec with its colors made readable in `appearance`. Light is
;; the identity (the file's colors were chosen for it). In dark, text sits on the run's own background
;; (a highlight or shading) when it has one, else on the dark page, and black, which is what the file
;; means by "automatic" and by an explicit 000000, becomes the palette's text or stays black, whichever
;; reads better there. Underline and strike colors need only 3:1 (they are lines, not letters).
(define (adapt-run-colors r [appearance current-appearance])
  (cond
    [(eq? appearance 'light) r]
    [else
     (define pal (docx-palette appearance))
     (define bg (or (hash-ref r 'background #f) (hash-ref pal 'page)))
     (define (text c)
       (if (string=? c "000000")
           (if (> (ratio (hash-ref pal 'text) bg) (ratio "000000" bg)) (hash-ref pal 'text) "000000")
           (readable-on c bg)))
     (define (line c) (and c (readable-on c bg 3.0)))
     (hash-set* r
                'color (text (hash-ref r 'color))
                'underline-color (line (hash-ref r 'underline-color #f))
                'strike-color (line (hash-ref r 'strike-color #f)))]))
