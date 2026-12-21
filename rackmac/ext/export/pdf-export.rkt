#lang racket/base
;; Export as PDF (#279, the old re-plan E18.M1 `export-pdf-native`): File > Export as PDF… draws
;; the note as the Formatted view shows it onto Letter or A4 paper with Racket's own `pdf-dc%`;
;; no pandoc. Print… (⌘P) keeps the native print dialog, whose "Save as PDF" also works.
;;
;; How. A tab's engine document draws its own state on a `pdf-dc%`, a page at a time inside 1 in
;; margins, as its view shows it, in the print font and dark ink (text-engine/document.rkt's
;; paint-pages!; G1); the dc's `end-page` adds the page number in the bottom margin. Text with no
;; engine document of its own (a .docx's, a grid's) goes into a hidden engine tab of its Language,
;; which draws it the same way and is closed after.
;;
;; Not done: pdf-dc% writes no /Title, and its cairo surface is private, so the note's title is
;; not in the PDF's metadata (the file name carries it).
(require racket/class racket/draw (only-in "../../host.rkt" choose-file/modal) racket/port racket/system racket/string (only-in "../../buffer-caret.rkt" buffer-text)
         "../../command.rkt" "../../editor.rkt" "../../settings.rkt" "../../platform.rkt" "../../theme.rkt"
         "../../ui/tokens.rkt" "../../document-kind.rkt"
         (only-in "office.rkt" reveal-after-export)
         (only-in "../../text-engine/document.rkt" engine-document-of))
(provide export-pdf! export-document-pdf! export-engine-pdf! ask-pdf-path
         paper-for-locale system-paper export-paper paper-size page-margin draw-footer)

;; ---- paper ----------------------------------------------------------------------------------

;; Points (1/72 in). pdf-dc% rounds the page up to whole points, so A4 is 595 x 842.
(define paper-sizes '((letter 612 792) (a4 595 842)))
(define (paper-size paper) (apply values (cdr (assq paper paper-sizes))))
(define page-margin 72)                         ; 1 in on every side

;; Regions that use US Letter; everywhere else uses A4 (ISO 216).
(define letter-regions '("US" "CA" "MX" "PR" "PH" "CL" "CO" "VE" "CR" "GT" "PA" "SV" "DO" "NI" "BZ"))

;; A locale string ("en_US", "en_GB.UTF-8", "fr-CA", or macOS's "en_GB@rg=uszzzz", where the
;; region override after @rg= wins) -> 'letter or 'a4. Unknown regions get A4.
(define (paper-for-locale s)
  (define region
    (cond [(and s (regexp-match #px"@rg=([a-zA-Z]{2})" s)) => (lambda (m) (string-upcase (cadr m)))]
          [(and s (regexp-match #px"^[a-zA-Z]{2,3}[_-]([A-Z]{2})(?:[._@]|$)" s)) => cadr]
          [else #f]))
  (if (and region (member region letter-regions)) 'letter 'a4))

;; The locale's paper, read once: macOS's AppleLocale (an app bundle has no LANG), else the
;; environment's LC_PAPER, LC_ALL or LANG.
(define (read-system-locale)
  (define (env) (for/or ([v '("LC_PAPER" "LC_ALL" "LANG")])
                  (let ([s (getenv v)]) (and s (regexp-match? #px"^[a-zA-Z]{2,3}[_-]" s) s))))
  (or (and (mac?)
           (with-handlers ([exn:fail? (lambda (e) #f)])
             (let ([s (string-trim
                       (with-output-to-string
                         (lambda () (parameterize ([current-error-port (open-output-nowhere)])
                                      (system* "/usr/bin/defaults" "read" "-g" "AppleLocale")))))])
               (and (not (string=? s "")) s))))
      (env)))
(define system-paper
  (let ([cache #f]) (lambda () (or cache (begin (set! cache (paper-for-locale (read-system-locale))) cache)))))

(define-setting pdf-paper-size
  #:contract (lambda (v) (and (memq v '(automatic letter a4)) #t))
  #:default 'automatic
  #:category "Word and PDF"
  #:choices '((automatic . "From the Region Setting") (letter . "US Letter") (a4 . "A4"))
  #:doc "Paper size for Export as PDF: Letter or A4 as your region uses, or always one of them.")

(define (export-paper)
  (define v (setting-ref 'pdf-paper-size))
  (if (eq? v 'automatic) (system-paper) v))

;; ---- drawing --------------------------------------------------------------------------------

;; The page number, centered in the bottom margin, small and quiet.
(define (draw-footer dc page w h)
  (send dc set-origin 0 0)
  (send dc set-scale 1 1)
  (send dc set-clipping-region #f)
  (send dc set-font (make-font #:face prose-face #:family 'roman #:size 9 #:size-in-pixels? #t))
  (send dc set-text-foreground (token 'text-2))
  (define label (number->string page))
  (define-values (tw th _d _a) (send dc get-text-extent label))
  (send dc draw-text label (/ (- w tw) 2) (- h (/ page-margin 2) (/ th 2))))

;; A pdf-dc% that counts its pages and draws the footer on each before it ends.
(define footed-pdf-dc%
  (class pdf-dc%
    (init-field page-w page-h)
    (define pages 0)
    (define/public (page-count) pages)
    (define/override (start-page) (super start-page) (set! pages (add1 pages)))
    (define/override (end-page) (draw-footer this pages page-w page-h) (super end-page))
    (super-new)))

;; The setup a pdf-dc% writing `out` is made under: unscaled (the default scales by 0.8), no margin
;; of its own.
(define (pdf-ps-setup out)
  (define ps (new ps-setup%))
  (send ps set-mode 'file)
  (send ps set-file out)
  (send ps set-orientation 'portrait)
  (send ps set-margin 0 0)
  (send ps set-translation 0 0)
  (send ps set-scaling 1 1)
  (send ps set-editor-margin page-margin page-margin)
  ps)

;; Runs (proc dc w h) with a footed pdf-dc% writing `out` on `paper`, between start-doc and
;; end-doc; returns the number of pages it drew.
(define (call-with-pdf-dc out paper proc)
  (define-values (w h) (paper-size paper))
  (parameterize ([current-ps-setup (pdf-ps-setup out)])
    (define dc (new footed-pdf-dc% [interactive #f] [parent #f] [use-paper-bbox #f] [as-eps #f]
                    [width w] [height h] [output out] [page-w w] [page-h h]))
    (send dc start-doc "Export as PDF")
    (proc dc w h)
    (send dc end-doc)
    (send dc page-count)))

;; An engine tab's document d (text-engine/document.rkt) to the PDF `out`: its own state drawn on
;; the pages, 1 in margins, the page number in the footer. Returns the number of pages.
(define (export-engine-pdf! d out #:paper [paper (export-paper)])
  (call-with-pdf-dc out paper (lambda (dc w h) (send d paint-pages! dc w h #:margin page-margin))))

;; Writes `text` (Language `mode`) to the PDF `out` through a hidden engine tab of that Language, closed
;; after; returns the number of pages.
(define (export-pdf! text mode out #:paper [paper (export-paper)])
  (define b (new-buffer! "PDF export" #:mode mode #:text text #:shown? #f))
  (dynamic-wind void
                (lambda () (export-engine-pdf! (engine-document-of b) out #:paper paper))
                (lambda () (kill-buffer! b))))

;; A buffer's text, as its Language shows it: an engine tab's from its own document.
(define (export-document-pdf! b out #:paper [paper (export-paper)])
  (define d (engine-document-of b))
  (if d
      (export-engine-pdf! d out #:paper paper)
      (export-pdf! (buffer-text b) (send b get-mode) out #:paper paper)))

;; ---- the command ----------------------------------------------------------------------------

(define ask-pdf-path
  (make-parameter (lambda (suggested dir)
                    (define ps (choose-file/modal 'save #:title "Export as PDF" #:directory dir #:name (path->string suggested)
                                                  #:filters (list (list "PDF" (list "*.pdf")))))
                    (and ps (car ps)))))

(define (docs-dir-of b)
  (define p (send b get-path))
  (and p (let-values ([(dir name _) (split-path p)]) dir)))

(define-command (export-pdf)
  #:when text-document?
  #:icon "save-as"
  #:aliases ("pdf" "save as pdf" "export pdf" "print to pdf")
  #:help "Save a copy of this note as a PDF, formatted as it looks here, on Letter or A4 paper."
  #:title "Export as PDF…" #:menu "File" #:menu-order 26
  (define b (current-buffer))
  (define out ((ask-pdf-path) (path-replace-extension (string->path (send b get-name)) #".pdf") (docs-dir-of b)))
  (when out
    (with-handlers ([exn:fail? (lambda (e) (message "PDF export failed: ~a" (exn-message e)))])
      (define pages (export-document-pdf! b out))
      (message "Exported to ~a (~a ~a)" (path->string out) pages (if (= pages 1) "page" "pages"))
      ((reveal-after-export) out))))
