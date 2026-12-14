#lang racket/base
;; A contact sheet of Rackmac's own controls (rackmac/ui/controls/, docs/TEXT-ENGINE-DESIGN.md §8
;; "The chrome"): every control in its states (normal, hover, pressed, focused, disabled), in light
;; and dark, drawn by the controls' own drawing functions into one image, never shown. For a person
;; to look at; nothing compares it (font rasterization differs between machines).
;;
;;   racket tools/controls-sheet.rkt OUT.png [SCALE]      SCALE 1 or 2 (default 2)
(require racket/class racket/draw racket/list
         "../rackmac/ui/controls/main.rkt" "../rackmac/ui/tokens.rkt" "../rackmac/theme.rkt"
         "../rackmac/ui/gfx.rkt")

(current-print void)          ; drawing calls answer #t; print none of them
(define args (current-command-line-arguments))
(define out (vector-ref args 0))
(define scale (if (> (vector-length args) 1) (string->number (vector-ref args 1)) 2))

(define states
  (list (cons "normal" plain-state) (cons "hover" (cstate #t #f #f #t)) (cons "pressed" (cstate #t #t #f #t))
        (cons "focused" (cstate #f #f #t #t)) (cons "disabled" (cstate #f #f #f #f))))

;; Each row: a name, the cell size, and (draw g w h st).
(define rows
  (list
   (list "label" 120 20 (lambda (g w h st) (draw-label g w h "Font size" st)))
   (list "button" 110 28 (lambda (g w h st) (draw-button g w h "Edit as Code" st)))
   (list "default" 110 28 (lambda (g w h st) (draw-button g w h "Close" st #:default? #t)))
   (list "checkbox" 150 22 (lambda (g w h st) (draw-checkbox g w h "Spell check" #f st)))
   (list "checked" 150 22 (lambda (g w h st) (draw-checkbox g w h "Spell check" #t st)))
   (list "chooser" 200 28 (lambda (g w h st) (draw-chooser g w h "Theme" '("Use System Setting" "Light" "Dark") 0 st)))
   (list "field" 200 28 (lambda (g w h st) (draw-text-field g w h "Width" "72" 0 2 2 2 st)))
   (list "field-sel" 200 28 (lambda (g w h st) (draw-text-field g w h #f "Engagement letter" 0 0 10 10 st)))
   (list "field-long" 200 28
         (lambda (g w h st) (define s "A rather long value that scrolls past the box")
           (draw-text-field g w h #f s (field-first-visible (measure-gfx) s 0 (string-length s) 168)
                            (string-length s) (string-length s) (string-length s) st)))
   (list "tabs" 200 30 (lambda (g w h st) (draw-tabs g w h '("General" "Editor" "Publishing") 1 2 st)))
   (list "list" 200 96 (lambda (g w h st) (draw-list g w h (for/list ([i 12]) (format "Matter ~a" i)) 2 3 4 st)))
   (list "columns" 320 120
         (lambda (g w h st)
           (draw-list g w h '(("Save" "File" "⌘S") ("Save As…" "File" "⇧⌘S") ("Select All" "Edit" "⌘A") ("Undo" "Edit" "⌘Z"))
                      0 1 2 st #:columns '("Command" "Category" "Shortcut") #:fixed '(80 70))))))

(define pad 10)
(define col-w (+ pad (apply max (map second rows))))
(define name-w 80)
(define W (+ name-w (* (length states) col-w) pad))
(define H (+ pad 18 (for/sum ([r rows]) (+ pad (third r)))))

(define (sheet appearance)
  (define before (current-theme-name))
  (set-theme! appearance)
  (define img (make-image W H #:scale scale #:opaque? #t))
  (define g (image-gfx img))
  (gfx-set-smoothing! g 'smoothed)
  (ground! g W H 'surface)
  (for ([s states] [i (in-naturals)])
    (draw-text! g (car s) (+ name-w (* i col-w)) pad control-font (token 'text-2)))
  (for/fold ([y (+ pad 18)]) ([r rows])
    (draw-text! g (first r) pad y control-font (token 'text-2))
    (for ([s states] [i (in-naturals)])
      (call-with-translation g (+ name-w (* i col-w)) y
                             (lambda () ((fourth r) g (second r) (third r) (cdr s)))))
    (+ y (third r) pad))
  (set-theme! before)
  img)

(define light (sheet 'light))
(define dark (sheet 'dark))
(define both (make-image W (* 2 H) #:scale scale #:opaque? #t))
(define gb (image-gfx both))
(draw-image! gb light 0 0)
(draw-image! gb dark 0 H)
(send both save-file out 'png #:unscaled? #t)
(printf "wrote ~a\n" out)
