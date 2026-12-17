#lang racket/base
;; G1 (docs/TEXT-ENGINE-DESIGN.md §8, Wave G map; PLAN-2026-12-13 "Priority path"): print, zoom and
;; Export as PDF on a tab in the new text engine. Zoom In, Out and Actual Size are enabled by the
;; document's `zoom` capability and change the font the engine's view draws in, Markdown's heading
;; sizes with it; Export as PDF draws the engine's own state on the pages (no hidden canvas), in dark
;; ink whatever the screen's appearance, paginated, the page count read back from the file; Print
;; draws the same pages on the printer's dc (a recording one here: the real one shows the panel).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/string racket/port racket/list racket/gui/base file/gunzip
         (only-in "../rackmac/editor.rkt" current-buffer set-current-buffer! kill-buffer! open-file! message)
         (only-in "../rackmac/commands.rkt")
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/document-view.rkt" buffer-document)
         (only-in "../rackmac/command.rkt" run-command find-command command-enabled?)
         (only-in "../rackmac/document-kind.rkt" zoomable-document?)
         (only-in "../rackmac/theme.rkt" font-size set-font-size! default-font-size)
         (only-in "../rackmac/ui/tokens.rkt" token current-appearance set-appearance!)
         "../rackmac/pdf-export.rkt" (only-in "../rackmac/office.rkt" reveal-after-export)
         "../rackmac/lang-plain-text.rkt" "../rackmac/lang-markdown-engine.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt"
         "../rackmac/text-engine/layout.rkt" "../rackmac/text-engine/view-kinds.rkt"
         "../rackmac-text/main.rkt")

(define f (make-main-frame))                ; hidden: show is never called
(define dir (make-temporary-file "te-print-~a" 'directory))
(define counter 0)

;; A tab holding s in the engine, current: plain text (a .txt), or Markdown (a .md) with
;; Settings > Experimental's text-engine-markdown on.
(define (tab s #:md? [md? #f])
  (set! counter (add1 counter))
  (define p (build-path dir (format "print-~a.~a" counter (if md? "md" "txt"))))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  (setting-set! 'text-engine-plain-text #t #:save? #f)
  (setting-set! 'text-engine-markdown md? #:save? #f)
  (define b (open-file! p))
  (set-current-buffer! b)
  (setting-set! 'text-engine-plain-text #f #:save? #f)
  (setting-set! 'text-engine-markdown #f #:save? #f)
  (check-true (and (engine-document-of b) #t) "the tab is in the engine")
  b)
(define (close! b) (send (buffer-document b) set-modified #f) (kill-buffer! b))
(define (enabled? name) (command-enabled? (find-command name)))
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define (paragraphs n)
  (string-join (for/list ([i n]) (format "Paragraph ~a of the matter: the lease runs to the end of the year, and the tenant keeps the keys until the landlord has them back." i))
               "\n\n"))

;; ---- reading a PDF back (as pdf-export-test.rkt) ------------------------------------------------
(define (pdf-texts file)
  (define bs (file->bytes file))
  (cons bs
        (for/list ([m (in-list (regexp-match-positions* #rx#"(?<!end)stream\r?\n" bs))]
                   #:when (and (< (+ (cdr m) 2) (bytes-length bs)) (= (bytes-ref bs (cdr m)) #x78)))
          (with-handlers ([exn:fail? (lambda (e) #"")])
            (define in (open-input-bytes bs))
            (file-position in (+ 2 (cdr m)))
            (with-output-to-bytes (lambda () (inflate in (current-output-port))))))))
(define (pdf-page-count file)
  (for/sum ([t (in-list (pdf-texts file))]) (length (regexp-match* #rx#"/Type */Page[^s]" t))))
(define (pdf-text-streams file)
  (for/sum ([t (in-list (cdr (pdf-texts file)))]) (if (regexp-match? #rx#"T[Jj]" t) 1 0)))

;; ---- zoom ---------------------------------------------------------------------------------------

(test-case "zoom is enabled on an engine tab and changes the font its view draws in"
  (define b (tab "Plain text, zoomed.\nA second line.\n"))
  (pump)
  (define d (engine-document-of b))
  (check-true (zoomable-document?))
  (for ([c '(zoom-in zoom-out zoom-reset print-document export-pdf)]) (check-true (enabled? c) (format "~a" c)))
  (define v (send d current-view))
  (check-true (is-a? v text-view%) "the tab has its view")
  (define size0 (send (send v get-font) get-size))
  (check-= size0 (+ font-size 1) 0 "Prose's point over the editor's size")
  (define rows0 (length (send v visible-rows 400)))
  (define lh0 (lay-line-h (send v current-layout)))
  (run-command 'zoom-in) (run-command 'zoom-in)
  (check-= (send (send v get-font) get-size) (+ size0 2) 0 "two steps larger")
  (check-true (> (lay-line-h (send v current-layout)) lh0) "rows are taller")
  (run-command 'zoom-out)
  (check-= (send (send v get-font) get-size) (+ size0 1) 0)
  (run-command 'zoom-reset)
  (check-= (send (send v get-font) get-size) (+ (default-font-size) 1) 0 "Actual Size")
  (check-equal? (lay-line-h (send v current-layout)) lh0 "back to the rows it had")
  (check-equal? (length (send v visible-rows 400)) rows0)
  (close! b))

(test-case "zoom keeps the top on its text and the frame is drawn whole in the new size"
  (define hidden (new frame% [label "zoom"]))
  (define d (make-shared-doc (make-engine-state (paragraphs 40))))
  (define v (new text-view% [parent hidden] [doc d] [font (engine-view-font #:size 15)] [fixed-size (cons 600 400)]))
  (send v scroll-by! 300)
  (define top (send v get-top))
  (define img0 (send v render-frame 600 400 1.0))
  (define px0 (let ([b (make-bytes (* 4 600 400))]) (send img0 get-argb-pixels 0 0 600 400 b) b))
  (send v set-font! (engine-view-font #:size 20))
  (check-true (<= (send v get-top) top) "the top row holds the text that was at the top")
  (check-true (> (row-next (layout-row (send v current-layout) (send v get-top))) top) "...the row holding it")
  (define img1 (send v render-frame 600 400 1.0))
  (check-equal? (send v last-frame-kind) 'whole)
  (define px1 (let ([b (make-bytes (* 4 600 400))]) (send img1 get-argb-pixels 0 0 600 400 b) b))
  (check-false (equal? px0 px1) "the frame changed")
  ;; the same font again is nothing to do: the next frame may be made from the last
  (send v set-font! (engine-view-font #:size 20))
  (send v render-frame 600 400 1.0)
  (check-not-eq? (send v last-frame-kind) 'whole "nothing changed: the last frame is reused"))

(test-case "Markdown's headings scale with the zoom"
  (define hidden (new frame% [label "zoom-md"]))
  (define d (make-shared-doc (make-engine-state "# Title\n\nBody text.\n" #:kind 'markdown)))
  (define v (new text-view% [parent hidden] [doc d] [font (engine-view-font #:size 15)] [decorated? #t] [fixed-size (cons 600 400)]))
  (define (row-h-at pos) (row-text-h (layout-row (send v current-layout) pos)))
  (define (heading-font) (for/first ([s (in-list (row-segs (layout-row (send v current-layout) 0)))] #:when (eq? (seg-kind s) 'text)) (seg-font s)))
  (define h0 (row-h-at 0)) (define body0 (row-h-at 9)) (define hs0 (send (heading-font) get-size))
  (send v set-font! (engine-view-font #:size 30))
  (check-true (> (row-h-at 0) (* 1.8 h0)) "the heading's row doubles with the body")
  (check-true (> (row-h-at 9) (* 1.8 body0)))
  (check-= (send (heading-font) get-size) (* 2 hs0) 0.01 "the heading's size is the same multiple of the body's"))

;; ---- Export as PDF --------------------------------------------------------------------------------

(test-case "Export as PDF from a plain-text engine tab: the engine's pages, read back"
  (define b (tab (paragraphs 120)))
  (define out (build-path dir "plain.pdf"))
  (define pages (export-document-pdf! b out #:paper 'letter))
  (check-true (> pages 3) (format "~a pages" pages))
  (check-equal? (pdf-page-count out) pages "the file has the pages drawn")
  (check-true (>= (pdf-text-streams out) pages) "every page has text on it")
  ;; A4 is taller: fewer pages, still read back exactly
  (define a4 (build-path dir "plain-a4.pdf"))
  (define a4-pages (export-document-pdf! b a4 #:paper 'a4))
  (check-equal? (pdf-page-count a4) a4-pages)
  (define short (tab "One line.\n"))
  (check-equal? (export-document-pdf! short (build-path dir "short.pdf") #:paper 'letter) 1)
  (define empty (tab ""))
  (check-equal? (export-document-pdf! empty (build-path dir "empty.pdf") #:paper 'letter) 1 "an empty page")
  (for-each close! (list b short empty)))

(test-case "the export's page count follows the rows: a row never splits, every page holds what fits"
  (define st (make-engine-state (paragraphs 60)))
  (define (count-pages h)
    (define bm (make-bitmap 10 10))
    (define dc (new bitmap-dc% [bitmap bm]))
    (paint-state-pages! st dc #:font (engine-print-font) #:width 612 #:height h #:margin 72))
  (define L (make-lay (editor-state-text st) (vector) (engine-print-font) #:wrap (- 612 144)))
  (define rows (let loop ([p 0] [n 0]) (if p (loop (row-next (layout-row L p)) (add1 n)) n)))
  (define per (quotient (- 792 144) (lay-line-h L)))
  (check-equal? (count-pages 792) (quotient (+ rows per -1) per))
  ;; a page shorter than a row still makes progress: one row a page
  (check-equal? (count-pages 150) rows))

(test-case "the pages are dark ink whatever the screen's appearance, and the screen's is put back"
  (define was current-appearance)
  (set-appearance! 'dark)
  (define b (tab "Ink on paper.\n"))
  (define d (engine-document-of b))
  (define bm (make-bitmap 612 792))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send d paint-pages! dc 612 792)
  (check-eq? current-appearance 'dark "the screen keeps its appearance")
  (define ink (begin (set-appearance! 'light) (begin0 (token 'text) (set-appearance! 'dark))))
  (define px (make-bytes (* 4 612 792))) (send bm get-argb-pixels 0 0 612 792 px)
  (check-true (for/or ([i (in-range 0 (bytes-length px) 4)])
                (and (= (bytes-ref px (+ i 1)) (send ink red)) (= (bytes-ref px (+ i 2)) (send ink green))
                     (= (bytes-ref px (+ i 3)) (send ink blue))))
              "the light appearance's ink")
  (set-appearance! was)
  (close! b))

(test-case "a Markdown engine tab exports its headings larger than its body"
  (define b (tab "# The lease\n\nBody text of the note.\n" #:md? #t))
  (define out (build-path dir "md.pdf"))
  (check-equal? (export-document-pdf! b out #:paper 'letter) 1)
  (check-equal? (pdf-page-count out) 1)
  ;; the text's sizes, as cairo writes them (each run's text matrix): the body at 12 pt, the
  ;; heading larger, the page number smaller
  (define sizes (for*/list ([t (in-list (cdr (pdf-texts out)))]
                            [m (in-list (regexp-match* #rx#"([0-9.]+) 0 0 -[0-9.]+ [0-9.]+ [0-9.]+ Tm" t #:match-select cadr))])
                  (string->number (bytes->string/utf-8 m))))
  (check-not-false (member 12 sizes =) (format "the body at 12 pt: ~a" sizes))
  (check-true (> (apply max sizes) 17) (format "a heading larger: ~a" sizes))
  (close! b))

(test-case "Export as PDF, the command, on an engine tab"
  (define b (tab (paragraphs 3)))
  (define out (build-path dir "Engine note.pdf"))
  (parameterize ([ask-pdf-path (lambda (suggested d) out)]
                 [reveal-after-export void])
    (run-command 'export-pdf))
  (check-true (file-exists? out))
  (check-equal? (pdf-page-count out) 1)
  (close! b))

;; ---- Print --------------------------------------------------------------------------------------

;; A printer's dc that records: a pdf-dc% that counts the pages and the documents.
(define recording-dc%
  (class pdf-dc%
    (define pages 0) (define docs 0)
    (define/public (page-count) pages)
    (define/public (doc-count) docs)
    (define/override (start-page) (super start-page) (set! pages (add1 pages)))
    (define/override (end-doc) (super end-doc) (set! docs (add1 docs)))
    (super-new)))

(test-case "Print on an engine tab draws its pages on the printer's dc"
  (define b (tab (paragraphs 120)))
  (define out (build-path dir "printed.pdf"))
  (define dc #f)
  (parameterize ([engine-printer-dc
                  (lambda ()
                    ;; made at 100% (racket/gui's default page setup prints at 80%), the scale a float
                    (define-values (sx sy) (let ([x (box 0)] [y (box 0)]) (send (current-ps-setup) get-scaling x y) (values (unbox x) (unbox y))))
                    (check-equal? (list sx sy) '(1.0 1.0))
                    (set! dc (new recording-dc% [interactive #f] [parent #f] [use-paper-bbox #f] [as-eps #f]
                                  [width 540] [height 720] [output out]))
                    dc)])
    (run-command 'print-document))
  (check-true (and dc #t) "the printer's dc was made")
  (check-equal? (send dc doc-count) 1)
  (check-true (> (send dc page-count) 3) (format "~a pages" (send dc page-count)))
  (check-equal? (pdf-page-count out) (send dc page-count))
  (close! b))
