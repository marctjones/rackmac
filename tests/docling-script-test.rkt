#lang racket/base
;; #578: superscript and subscript on a Docling page are raised and lowered off the baseline, as a word
;; processor draws them: the engine's style gives a shifted font (view-kinds.rkt `shifted-style`), the layout
;; measures it with the shift, so the seg is drawn above or below the baseline and the row's band holds it.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class
         "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/ext/docling/docling-view.rkt"
         "docling-page-util.rkt" "docling-build.rkt"
         (only-in "../rackmac/text-engine/document.rkt" engine-view-font)
         (only-in "../rackmac/text-engine/view-kinds.rkt" style-font text-style font-shift
                  shifted-style? text-style-merge shifted-style)
         (only-in "../rackmac/text-engine/layout.rkt" row-segs row-containing row-base seg-ascent seg-font seg-kind
                  seg-from seg-to lay-font-metrics))

(define dir (make-temporary-file "rackmac-docling-script~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define doc (docling-doc->string (list (txt "#/body" "text" "Footnote marker here and water H2O formula."))
                                 #:body '("#/texts/0")))
(define b (open-file! (write-docling-file dir doc)))
(set-current-buffer! b)
(define (pos-of str) (car (car (regexp-match-positions (regexp-quote str) (page-chars b)))))
(define (run! cmd s e) (send (pg b) set-position s e) (run-command cmd))
(run! 'docling-superscript (pos-of "marker") (+ (pos-of "marker") 6))
(run! 'docling-subscript (pos-of "2O") (add1 (pos-of "2O")))

(define L (send (page-view b) current-layout))
(define (seg-at pos)
  (for/first ([s (in-list (row-segs (row-containing L pos)))]
              #:when (and (eq? (seg-kind s) 'text) (<= (seg-from s) pos) (< pos (seg-to s))))
    s))
;; how far above the baseline a seg's own text sits: its drawn ascent less the same font's natural one
(define (rise s)
  (define f (seg-font s))
  (define base (engine-view-font))
  (define plain (style-font base (text-style (/ (send f get-size) (send base get-size)) #f #f #f #f)))
  (- (seg-ascent L s) (vector-ref (lay-font-metrics L plain) 2)))

(test-case "a superscript's text rides above the baseline, a subscript's below, plain text on it"
  (define sup (seg-at (pos-of "marker")))
  (define sub (seg-at (pos-of "2O")))
  (define plain (seg-at (pos-of "water")))
  (check-true (> (font-shift (seg-font sup)) 0))
  (check-true (< (font-shift (seg-font sub)) 0))
  (check-true (> (rise sup) 0) "superscript raised")
  (check-true (< (rise sub) 0) "subscript lowered")
  (check-= (rise plain) 0 1e-9 "plain text on the baseline")
  (check-true (< (send (seg-font sup) get-size) (send (seg-font plain) get-size)) "and smaller"))

(test-case "the row's band holds the raised and lowered text"
  (define r (row-containing L (pos-of "marker")))
  (define baseline (row-base r))
  (for ([s (in-list (row-segs r))] #:when (eq? (seg-kind s) 'text))
    (check-true (>= baseline (seg-ascent L s)) "no seg is drawn above the row's top")))

(test-case "a shifted style keeps its shift when styles merge"
  (check-true (shifted-style? (text-style-merge (shifted-style 0.75 #f #f #f #f 0.5) (text-style 1.0 #t #f #f #f)))))
