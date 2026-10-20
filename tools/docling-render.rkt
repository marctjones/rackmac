#lang racket/base
;; Draws Docling documents as the page shows them, without a window, into PNG tiles: the before and
;; after images of a change to the Docling view (docs/DOCLING-MODE-DESIGN.md §11.1, #508).
;;
;;   racket tools/docling-render.rkt [--out DIR] [--theme light|dark] [--view reading|structure]
;;                                   [--tiles N] FILE.json ...
;;
;; Each file is opened as the app opens it (`open-file!`), in a process that never brings Rackmac to
;; the front, and drawn through an editor admin whose dc is a bitmap (§10.5): the same drawing as on
;; screen, paint hooks included, at the prose measure and the 48 px inset above a note's first line.
;; Tiles are 980 × 1400 at 2×, named <file>-<theme>-<view><n>.png.

;; First, before racket/gui loads: never take keyboard focus (rackmac/no-front.rkt).
(module no-front racket/base
  (require "../rackmac/no-front.rkt")
  (void (enable-no-front!)))
(require 'no-front)

(require racket/class racket/gui/base racket/path racket/list racket/file racket/cmdline
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/theme.rkt" "../rackmac/modes.rkt"
         "../rackmac/lang-docling.rkt" "../rackmac/ui/layout.rkt"
         (rename-in "../rackmac/ui/tokens.rkt" [token color-token]))
(provide render-docling-tiles tile-width tile-height)

(define tile-width 980)
(define tile-height 1400)

;; An admin that hands the document a bitmap's dc, scrolled to `top`.
(define (make-admin dc get-top)
  (new (class editor-admin%
         (super-new)
         (define/override (get-dc [x #f] [y #f]) (when x (set-box! x 0)) (when y (set-box! y (get-top))) dc)
         (define/override (get-view x y w h [full? #f])
           (when x (set-box! x 0)) (when y (set-box! y (get-top)))
           (when w (set-box! w tile-width)) (when h (set-box! h tile-height)))
         (define/override (get-max-view x y w h [full? #f]) (get-view x y w h full?))
         (define/override (needs-update a b c d) (void))
         (define/override (refresh-delayed?) #f)
         (define/override (resized r?) (void))
         (define/override (grab-caret [d 'global]) (void))
         (define/override (scroll-to . _) #f)
         (define/override (update-cursor) (void))
         (define/override (modified m?) (void)))))

;; The tiles of `path` as bitmaps, at most `max-tiles`, in `theme` ('light or 'dark) and `view`
;; ('reading or 'structure). The theme and view are set for the whole process, as a person would.
(define (render-docling-tiles path #:theme [theme 'light] #:view [view 'reading] #:max-tiles [max-tiles 6])
  ;; the view is a setting, which persists: never into the person's own settings
  (unless (getenv "RACKMAC_HOME") (own-home!))
  (set-theme! theme)
  (setting-set! 'docling-show-labels (eq? view 'structure))
  (define b (open-file! path))
  (define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
  (define top 0)
  (send b set-admin (make-admin dc (lambda () top)))
  (define measure (or (send b measure-width) 640))
  (send b set-max-width measure)
  (define left (lead-inset tile-width measure (send b local-ref 'measure-lead 0)))   ; as the window places it
  (define hb (box 0.0))
  (send b get-extent #f hb)
  (define total (inexact->exact (ceiling (unbox hb))))
  (define n (min max-tiles (max 1 (ceiling (/ (+ total prose-inset-y) tile-height)))))
  (define paper (color-token 'surface))
  (begin0
    (for/list ([k (in-range n)])
      (define bm (make-bitmap tile-width tile-height #f #:backing-scale 2))
      (send dc set-bitmap bm)
      (send dc set-smoothing 'smoothed)
      (send dc set-background paper)
      (send dc clear)
      (set! top (- (* k tile-height) prose-inset-y))
      (send dc set-origin left 0)
      (send b refresh 0 (max 0 top) tile-width tile-height 'no-caret paper)
      (send dc set-origin 0 0)
      (send dc set-bitmap #f)
      bm)
    (send b set-admin #f)
    (kill-buffer! b)))

(define (own-home!)
  (void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-render~a" 'directory)))))

(module+ main
  (define out (current-directory))
  (define theme 'light)
  (define view 'reading)
  (define tiles 6)
  (define files
    (command-line
     #:once-each
     [("--out") dir "Where the PNG tiles go (default: the current folder)" (set! out dir)]
     [("--theme") t "light or dark" (set! theme (string->symbol t))]
     [("--view") v "reading or structure" (set! view (string->symbol v))]
     [("--tiles") n "At most this many tiles per file (default 6)" (set! tiles (string->number n))]
     #:args files files))
  (own-home!)
  (make-directory* out)
  (for ([f (in-list files)])
    (define stem (path->string (path-replace-extension (file-name-from-path f) #"")))
    (define bms (render-docling-tiles (path->complete-path f) #:theme theme #:view view #:max-tiles tiles))
    (for ([bm (in-list bms)] [k (in-naturals)])
      (define p (build-path out (format "~a-~a-~a~a.png" stem theme view k)))
      (send bm save-file p 'png)
      (printf "~a\n" p))))
