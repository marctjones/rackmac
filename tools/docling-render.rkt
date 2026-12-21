#lang racket/base
;; Draws Docling documents as the page shows them, without a window, into PNG tiles: the before and
;; after images of a change to the Docling view (docs/DOCLING-MODE-DESIGN.md §11.1, #508).
;;
;;   racket tools/docling-render.rkt [--out DIR] [--theme light|dark] [--view reading|structure]
;;                                   [--tiles N] FILE.json ...
;;
;; Each file is opened as the app opens it (`open-file!`), in a process that never brings Rackmac to
;; the front, and drawn by the text engine's view of its page (F5+F5b), headless at the tile's size in a
;; hidden frame: the same drawing as on screen, at the prose measure, each tile the next stretch.
;; Tiles are 980 × 1400 at 2×, named <file>-<theme>-<view><n>.png.

;; First, before racket/gui loads: never take keyboard focus (rackmac/no-front.rkt).
(module no-front racket/base
  (require "../rackmac/no-front.rkt")
  (void (enable-no-front!)))
(require "../tests/rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require 'no-front)

(require racket/class racket/draw racket/path racket/list racket/file racket/cmdline
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/theme.rkt" "../rackmac/modes.rkt"
         "../rackmac/ext/docling/lang-docling.rkt"
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of engine-view-font)
         (only-in "../rackmac/text-engine/view-rally.rkt" text-view-rally%)
         (rename-in "../rackmac/ui/tokens.rkt" [token color-token]))
(provide render-docling-tiles tile-width tile-height)

(define tile-width 980)
(define tile-height 1400)

;; The tiles of `path` as bitmaps, at most `max-tiles`, in `theme` ('light or 'dark) and `view`
;; ('reading or 'structure). The theme and view are set for the whole process, as a person would.
(define (render-docling-tiles path #:theme [theme 'light] #:view [view 'reading] #:max-tiles [max-tiles 6])
  ;; the view is a setting, which persists: never into the person's own settings
  (unless (getenv "RACKMAC_HOME") (own-home!))
  (set-theme! theme)
  (setting-set! 'docling-show-labels (eq? view 'structure))
  (define b (open-file! path))
  (define d (engine-document-of b))
  (define hidden #f)
  (define v (new text-view-rally% [parent hidden] [doc (send d get-shared-doc)] [font (engine-view-font)]
                 [decorated? #t] [fixed-size (cons tile-width tile-height)]))
  (begin0
    (let loop ([k 0] [acc '()])
      (define frame (send v render-frame tile-width tile-height 2))
      (define bm (make-bitmap tile-width tile-height #f #:backing-scale 2))
      (define dc (new bitmap-dc% [bitmap bm]))
      (send dc draw-bitmap-section frame 0 0 0 0 tile-width tile-height)
      (send dc set-bitmap #f)
      (define before (list (send v get-top) (send v get-top-px)))
      (send v scroll-by! tile-height)
      (define moved? (not (equal? before (list (send v get-top) (send v get-top-px)))))
      (if (and moved? (< (add1 k) max-tiles))
          (loop (add1 k) (cons bm acc))
          (reverse (cons bm acc))))
    (send v detach!)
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
