#lang racket/base
;; tools/docling-render.rkt (#508): a Docling page drawn without a window, into tiles, in both themes.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads settings
(require rackunit racket/file racket/class  racket/runtime-path
         "../tools/docling-render.rkt" "../rackmac/theme.rkt" "docling-build.rkt"
         (rename-in "../rackmac/ui/tokens.rkt" [token color-token]))

(define dir (make-temporary-file "rackmac-docling-render~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define-runtime-path fixtures "data/docling")
(define (fixture name)
  (define p (build-path dir name))
  (unless (file-exists? p) (copy-file (build-path fixtures name) p))
  p)

;; Pixels that are not the paper, sampled on a grid.
(define (inked bm theme)
  (define paper (begin (set-theme! theme) (color-token 'surface)))
  (define px (make-bytes 4))
  (for*/sum ([x (in-range 0 tile-width 7)] [y (in-range 0 tile-height 7)])
    (send bm get-argb-pixels x y 1 1 px)
    (if (and (= (bytes-ref px 1) (send paper red)) (= (bytes-ref px 2) (send paper green)) (= (bytes-ref px 3) (send paper blue)))
        0 1)))

(test-case "a page draws into a tile in both themes, never blank"
  (for ([theme '(light dark)])
    (define bms (render-docling-tiles (fixture "unit_test_formatting.docx.json") #:theme theme #:max-tiles 1))
    (check-equal? (length bms) 1)
    (check-equal? (send (car bms) get-width) tile-width)
    (check-true (> (inked (car bms) theme) 100) (format "text was drawn (~a)" theme)))
  (set-theme! 'light))

(test-case "each tile shows the next stretch of the page"
  (define long (docling-doc->string
                (for/list ([k (in-range 120)]) (txt "#/body" "text" (format "Paragraph ~a of a long document." k)))
                #:body (for/list ([k (in-range 120)]) (format "#/texts/~a" k))))
  (define bms (render-docling-tiles (write-docling-file dir long) #:max-tiles 3))
  (check-true (>= (length bms) 2) "a long page needs more than one tile")
  (check-true (> (inked (cadr bms) 'light) 100) "the second tile is not blank"))
