#lang racket/base
;; The Word document view (docs/RICH-DOCUMENTS-DESIGN.md §8: rd-view-read, rd-banner, rd-open's
;; plumbing): a .docx opened through open-file! in the real, hidden main window shows a native
;; NSTextView whose storage is the document's text, attributed from the model; labels are drawn,
;; never stored; the selection is the document's both ways; Copy, Find and Select All reach it;
;; closing the tab frees the view. Nothing is judged by looking: text and attributes come from
;; the text storage, drawing from the view's own cached display, releases from a counting -dealloc.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/math racket/class racket/gui/base racket/list racket/string racket/file racket/runtime-path
         ffi/unsafe ffi/unsafe/objc ffi/unsafe/atomic
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/ext/find/find-bar.rkt"
         (only-in "../rackmac/window-bars.rkt" set-current-bars-window! make-bars-window) "../rackmac/command.rkt"
         "../rackmac/mode.rkt" "../rackmac/document-view.rkt" "../rackmac/ext/word/docx-document.rkt" (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         "../rackmac/ext/word/docx-view.rkt" "../rackmac/ext/word/docx-banner.rkt" "../rackmac/ext/word/docx-render.rkt"
         "../rackmac/ext/word/lang-docx.rkt" "../rackmac/ext/base/status-defaults.rkt" "../rackmac/headings.rkt"
         "../rackmac/ext/library/outline.rkt" (only-in "../rackmac/ext/library/rows.rkt" empty-outline-row)
         (only-in "../rackmac/ext/word/docx-lib.rkt" content-item open-docx docx-projection docx-page-geometry
                  page-geometry-width page-geometry-left page-geometry-right page-geometry-text-width)
         (only-in "../rackmac/ui/tokens.rkt" set-appearance! token-hex)
         (only-in "../rackmac/ext/word/docx-theme.rkt" docx-palette)
         (only-in "../rackmac/hook.rkt" run-hook error-reporter)
         (only-in "../rackmac/settings.rkt" setting-set!))

(define-runtime-path corpus "../rackmac-docx/tests/corpus")
(define redline (build-path corpus "pandoc-redline.docx"))
(define contract (build-path corpus "pandoc-contract.docx"))

(define f (make-main-frame))                ; hidden: show is never called
;; the find bar lives in the window bars (window-bars.rkt), drawn on Rally; here only its state (#831)
(set-current-bars-window! (make-bars-window))
(set-appearance! 'light)                    ; attribute values below are the file's own, not adapted for dark
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define copied '())
(docx-clipboard-writer (lambda (s time) (set! copied (cons s copied))))

(define (open! p)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  b)

(test-case "a .docx is claimed by its bytes and opens as a Word document, refusing only typing"
  (define head (call-with-input-file redline (lambda (i) (read-bytes sniff-size i))))
  (check-true (docx-sniff head))
  (check-false (docx-sniff #"PK\3\4[Content_Types].xml xl/workbook.xml") "a spreadsheet is not a Word document")
  (check-false (docx-sniff #"plain text"))
  (define b (parameterize ([docx-editing-enabled #f]) (open! redline)))
  (check-eq? (send b get-mode) 'docx-mode)
  (define d (current-document))
  (check-true (is-a? d docx-document%))
  (check-eq? (docx-document-of b) d)
  (check-false (send b read-only-reason) "not read-only: reviewing works (#526)")
  (check-equal? (send d typing-refusal) docx-typing-refusal "typing is refused, with why")
  (check-false (command-enabled? (find-command 'paste)) "Paste is off")
  (check-false (command-enabled? (find-command 'undo)) "nothing to undo yet")
  (check-equal? (buffer-text b) (send d document-text) "buffer-text is the document's text")
  (check-regexp-match #rx"^Settlement Term Sheet\n" (send d document-text))
  (check-false (send b is-modified?))
  (check-true (> (word-count b) 20) "word count reads the document's words")
  (kill-buffer! b))

(test-case "the window shows the native view; its storage is the document's text, attributed"
  (define b (open! redline))
  (define d (current-document))
  (define v (main-document-view))
  (check-true (is-a? v docx-view%))
  (check-equal? (send (main-tabs) get-children) (list v))
  (check-equal? (storage-string v) (send d document-text))
  (define text (send d document-text))
  ;; the heading: 20 pt, the theme colour
  (check-equal? (storage-attribute v 'font-size 0) 20.0)
  (check-equal? (storage-attribute v 'color 0) "156082")
  ;; tracked changes, coloured by author: an insertion underlined, a deletion struck through
  (define ins (car (regexp-match-positions #rx"one hundred thousand" text)))
  (define del (car (regexp-match-positions #rx"fifty thousand" text)))
  (check-equal? (storage-attribute v 'underline (car ins)) 1)
  (check-equal? (storage-attribute v 'underline-color (car ins)) (car author-palette) "the first author's colour")
  (check-equal? (storage-attribute v 'color (car ins)) (car author-palette))
  (check-equal? (storage-attribute v 'strike (car del)) 1)
  (check-equal? (storage-attribute v 'strike-color (car del)) (car author-palette))
  ;; numbering labels are drawn in the margin, never stored
  (check-false (regexp-match? #rx"(^|\n)1[.]" (storage-string v)))
  (check-equal? (map cadr (send v get-labels)) '("1." "2." "3."))
  (kill-buffer! b))

(test-case "labels are drawn by the view's own drawing"
  (define b (open! redline))
  (define v (main-document-view))
  (define tv (send v get-text-view))
  (send v reset-labels-drawn!)
  (start-atomic)
  (define pool (tell (tell (objc_lookUpClass "NSAutoreleasePool") alloc) init))
  (define-cstruct _P ([x _double] [y _double]))
  (define-cstruct _S ([w _double] [h _double]))
  (define-cstruct _R ([o _P] [s _S]))
  (tellv tv setFrame: #:type _R (make-R (make-P 0.0 0.0) (make-S 600.0 800.0)))
  (tellv (tell tv layoutManager) ensureLayoutForTextContainer: (tell tv textContainer))
  (tellv tv sizeToFit)                         ; the whole document, however tall
  (define r (tell #:type _R tv bounds))
  (define rep (tell tv bitmapImageRepForCachingDisplayInRect: #:type _R r))
  (tellv tv cacheDisplayInRect: #:type _R r toBitmapImageRep: rep)
  (tellv pool release)
  (end-atomic)
  (check-equal? (send v labels-drawn) 3)
  (kill-buffer! b))

(test-case "the page: paper of the page's width, centred on the desk; narrower windows narrow the text"
  ;; across a view 1000 wide, a Letter page (612) sits in the middle with its margins
  (define-values (px pw tx tw) (page-layout 1000.0 612.0 72.0 72.0))
  (check-equal? (list px pw tx tw) '(194.0 612.0 266.0 468.0))
  ;; 500 wide: paper fills the view less the desk, margins kept, the text column narrows
  (define-values (nx nw ntx ntw) (page-layout 500.0 612.0 72.0 72.0))
  (check-equal? (list nx nw ntx ntw) (list desk-margin (- 500.0 (* 2 desk-margin)) (+ desk-margin 72.0) (- 500.0 (* 2 desk-margin) 144.0)))
  ;; never a text column narrower than a few words
  (define-values (sx sw stx stw) (page-layout 200.0 612.0 72.0 72.0))
  (check-true (>= stw 160.0)))

(test-case "the view lays the document's text at its page's text width, on white paper, on the desk"
  (define b (open! contract))
  (define v (main-document-view))
  (define g (docx-page-geometry (open-docx contract)))
  (send v layout-page! 1000.0)
  (define-values (x w) (send v text-column))
  (check-= w (page-geometry-text-width g) 0.01)
  (check-= x (+ (/ (- 1000.0 (page-geometry-width g)) 2) (page-geometry-left g)) 0.01)
  ;; drawn: the desk left of the paper is not white, the paper is, in either appearance. The view is
  ;; held at 800 tall the way a window 800 tall holds it: through its minimum size (layout-page! sets
  ;; that from the scroll view's height, which in this hidden window is about 0). A bare setFrame: is
  ;; not enough: the text view sizes itself to its text whenever layout finishes, and this document is
  ;; shorter than 800, so whether the bottom of the view got paper depended on when that happened.
  (define tv (send v get-text-view))
  (define-cstruct _P ([x _double] [y _double]))
  (define-cstruct _S ([w _double] [h _double]))
  (define-cstruct _R ([o _P] [s _S]))
  (define paper-left (+ (/ (- 1000.0 (page-geometry-width g)) 2) 10))
  (define (draw-and-sample appearance-name)
    (start-atomic)
    (define pool (tell (tell (objc_lookUpClass "NSAutoreleasePool") alloc) init))
    (tellv tv setAppearance: (tell (objc_lookUpClass "NSAppearance") appearanceNamed: (tell (objc_lookUpClass "NSString") stringWithUTF8String: #:type _string appearance-name)))
    (tellv tv setMinSize: #:type _S (make-S 0.0 800.0))
    (tellv tv setFrame: #:type _R (make-R (make-P 0.0 0.0) (make-S 1000.0 800.0)))
    ;; lay out now, so the view has sized itself before drawing: the order that used to leave it short
    (tellv (tell tv layoutManager) ensureLayoutForTextContainer: (tell tv textContainer))
    (define r (make-R (make-P 0.0 0.0) (make-S 1000.0 800.0)))
    (define rep (tell tv bitmapImageRepForCachingDisplayInRect: #:type _R r))
    (tellv tv cacheDisplayInRect: #:type _R r toBitmapImageRep: rep)
    (define scale (/ (tell #:type _long rep pixelsWide) 1000.0))
    (define (white-at? x y)
      (define c (tell (tell rep colorAtX: #:type _long (exact-round (* scale x)) y: #:type _long (exact-round (* scale y)))
                      colorUsingColorSpace: (tell (objc_lookUpClass "NSColorSpace") sRGBColorSpace)))
      (for/and ([sel (list (lambda () (tell #:type _double c redComponent)) (lambda () (tell #:type _double c greenComponent))
                           (lambda () (tell #:type _double c blueComponent)))])
        (> (sel) 0.99)))
    (define result (list (S-h (R-s (tell #:type _R tv frame))) (not (white-at? 10 300)) (white-at? paper-left 790)))
    (tellv tv setAppearance: #f)
    (tellv pool release)
    (end-atomic)
    result)
  (for ([a (list "NSAppearanceNameAqua" "NSAppearanceNameDarkAqua")])
    (define-values (frame-h desk? paper?) (apply values (draw-and-sample a)))
    (check-= frame-h 800.0 0.01 (format "~a: the view keeps the window's height once laid out" a))
    (check-true desk? (format "~a: the desk shows beside the paper" a))
    (check-true paper? (format "~a: the paper is white, to the bottom of the view" a)))
  (kill-buffer! b))

(test-case "the Outline lists a Word document's headings, and choosing one selects it in the view"
  (define b (open! contract))
  (define hs (buffer-headings b))
  (check-equal? (map (lambda (h) (list (doc-heading-level h) (doc-heading-text h))) hs)
                '((1 "Article I Definitions") (1 "Article II Term") (2 "Section 2.01 Commencement") (2 "Section 2.02 Renewal")))
  (define d (current-document))
  (jump-to-heading! b (caddr hs))
  (check-equal? (send d get-start-position) (doc-heading-start (caddr hs)))
  (check-equal? (send d document-text (doc-heading-start (caddr hs)) (doc-heading-end (caddr hs))) "Section 2.01 Commencement")
  (kill-buffer! b)
  ;; a letter without heading styles is not told to type "#"
  (define l (open! (build-path corpus "textutil-letter.docx")))
  (check-equal? (buffer-headings l) '())
  (check-not-equal? (outline-rows-for l) (list (empty-outline-row empty-outline-text)))
  (kill-buffer! l))

(test-case "the selection is the document's, both ways"
  (define b (open! redline))
  (define d (current-document))
  (define v (main-document-view))
  (define tv (send v get-text-view))
  (define-cstruct _Rg ([loc _ulong] [len _ulong]))
  (send d set-position 4 10)
  (define r (tell #:type _Rg tv selectedRange))
  (check-equal? (list (Rg-loc r) (Rg-len r)) '(4 6))
  (tellv tv setSelectedRange: #:type _Rg (make-Rg 22 3))     ; as a click or an arrow key would
  (pump)
  (check-equal? (list (send d get-start-position) (send d get-end-position)) '(22 25))
  (check-equal? (send d selection-locator) '(("rd2" . 0) . ("rd2" . 3)))
  (kill-buffer! b))

(test-case "Copy, Select All and Find act on the Word document"
  (define b (parameterize ([docx-editing-enabled #f]) (open! redline)))
  (define d (current-document))
  (send d set-position 0 10)
  (run-command 'copy)
  (check-equal? (car copied) "Settlement")
  (run-command 'select-all)
  (check-equal? (send d get-end-position) (send d last-position))
  (send d set-position 0)
  (set-find-options! "Defendant")
  (find! 'forward)
  (define s (send d get-start-position))
  (check-equal? (send d document-text s (send d get-end-position)) "Defendant")
  (check-false (command-enabled? (find-command 'undo)) "read-only: nothing to undo")
  (check-false (command-enabled? (find-command 'paste)))
  (check-false (memq 'select-line (map caddr (palette-items))) "the palette lists what applies")
  (hide-find-bar!)
  (kill-buffer! b))

(test-case "a command key in the view runs Rackmac's command"
  (define b (open! redline))
  (define d (current-document))
  (define v (main-document-view))
  (send d set-position 0)
  (define-cstruct _P ([x _double] [y _double]))
  (define (ns str) (tell (objc_lookUpClass "NSString") stringWithUTF8String: #:type _string str))
  (define (key chars code flags)
    (tell (objc_lookUpClass "NSEvent")
          keyEventWithType: #:type _ulong 10 location: #:type _P (make-P 0.0 0.0)
          modifierFlags: #:type _ulong flags timestamp: #:type _double 0.0 windowNumber: #:type _long 0
          context: #f characters: (ns chars) charactersIgnoringModifiers: (ns chars)
          isARepeat: #:type _BOOL #f keyCode: #:type _ushort code))
  (check-true (send v key-down! (key "a" 0 (arithmetic-shift 1 20))) "⌘A is Rackmac's Select All")
  (pump)
  (check-equal? (send d get-end-position) (send d last-position))
  (check-false (send v key-down! (key "a" 0 0)) "a plain key stays with the view")
  (check-true (send v key-down! (key "z" 6 (arithmetic-shift 1 20))) "⌘Z is bound: taken")
  (pump)
  (check-equal? (send d document-text) (buffer-text b) "and does nothing, since Undo does not apply")
  (check-false (send v key-down! (key "y" 16 (arithmetic-shift 1 20))) "an unbound command key stays with the view (⌘J is Justify since #449)")
  (kill-buffer! b))

;; CONTEXT: a key's command is queued and runs after the key handler returns; it runs in the tab that got the
;; key, so moving the focus to another tab in between does not send it there.
(test-case "a key queued for one Word tab runs there after the focus moves to another"
  (define a (open! redline))
  (define da (current-document))
  (define va (main-document-view))
  (define b (open! contract))
  (define db (current-document))
  (set-current-buffer! a)
  (pump)
  (send da set-position 0)
  (send db set-position 0)
  (define-cstruct _P ([x _double] [y _double]))
  (define (key chars code flags)
    (tell (objc_lookUpClass "NSEvent")
          keyEventWithType: #:type _ulong 10 location: #:type _P (make-P 0.0 0.0)
          modifierFlags: #:type _ulong flags timestamp: #:type _double 0.0 windowNumber: #:type _long 0
          context: #f characters: (tell (objc_lookUpClass "NSString") stringWithUTF8String: #:type _string chars)
          charactersIgnoringModifiers: (tell (objc_lookUpClass "NSString") stringWithUTF8String: #:type _string chars)
          isARepeat: #:type _BOOL #f keyCode: #:type _ushort code))
  (check-true (send va key-down! (key "a" 0 (arithmetic-shift 1 20))) "⌘A queued")
  (set-current-buffer! b)                 ; focus moves before the queued key runs
  (pump)
  (check-equal? (send da get-end-position) (send da last-position) "the tab that got ⌘A selected all")
  (check-equal? (send db get-end-position) 0 "the focused tab is untouched")
  (kill-buffer! a)
  (kill-buffer! b))

;; Pump and collect until the count of freed text views reaches `target` (or, with none, stops moving),
;; for at most ten rounds: a view released through an autorelease pool or a late layout deallocs a
;; round or two after the rest, so one fixed pump-collect-pump was early about one run in ten.
(define (settled-freed [target #f])
  (let loop ([last -1] [rounds 0])
    (pump 20) (collect-garbage) (pump 20)
    (define now (view-text-views-freed))
    (if (or (>= rounds 10) (if target (>= now target) (= now last)))
        now
        (loop now (add1 rounds)))))

(test-case "closing the tab frees the native view"
  (define before (settled-freed))              ; views closed by earlier tests, freed first
  (define b (open! contract))
  (check-true (is-a? (main-document-view) docx-view%))
  (kill-buffer! b)
  (check-equal? (settled-freed (add1 before)) (add1 before))
  (for ([i 5]) (kill-buffer! (open! contract)))
  (check-equal? (settled-freed (+ before 6)) (+ before 6) "five more opens and closes free five more views"))

(test-case "a .docx that cannot be read opens read-only, saying why, and Save keeps its bytes"
  (define p (make-temporary-file "rackmac-bad~a.docx"))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-bytes #"PK\3\4word/ not really a zip" o)))
  (define b (open! p))
  (check-eq? (send b get-mode) 'docx-mode)
  (check-false (docx-document-of b))
  (check-regexp-match #rx"^This Word document could not be read" (send b read-only-reason))
  (check-equal? (send (main-tabs) get-children) (list (main-canvas)))
  (check-equal? (send b file-bytes) #"PK\3\4word/ not really a zip")
  ;; the tab has no document: commands ask the tab why it is read-only, nothing is raised (#832)
  (define reported '())
  (parameterize ([error-reporter (lambda (who e) (set! reported (cons who reported)))])
    (for ([c (in-list (all-commands))]) (command-enabled? c)))
  (check-equal? reported '() "no command's state raised")
  (check-false (command-enabled? (find-command 'toggle-bold)) "read-only: Bold is off")
  (kill-buffer! b)
  (delete-file p))

(test-case "Save As writes the document back"
  (define b (open! contract))
  (define d (current-document))
  (define out (make-temporary-file "rackmac-copy~a.docx"))
  (send b save-to! out)
  (check-equal? (send (new docx-document% [tab b] [model (open-docx out)]) document-text) (send d document-text))
  (kill-buffer! b)
  (delete-file out))

;; ---- the banner ------------------------------------------------------------------------------

(test-case "the banner: why it is read-only, and what is not shown as editable text"
  (define chart (content-item 'chart "Chart" 'placeholder 2 (list (cons '("rd3" . 4) "Sales") (cons '("rd5" . 0) ""))))
  (define eq (content-item 'equation "Equation" 'placeholder 1 '()))
  (check-equal? (banner-text #f '()) #f)
  (check-equal? (banner-text "Read-only." '()) "Read-only.")
  (check-regexp-match #rx"^Read-only[.] .+" (banner-text "Read-only." (list chart)))
  (check-equal? (banner-text #f (list chart eq)) "2 things in this document are not shown as editable text.")
  (define rows (banner-detail-items (list chart eq)))
  (check-equal? (length rows) 3)
  (check-equal? (map caddr rows) (list '("rd3" . 4) '("rd5" . 0) #f))
  (check-equal? (cadr (car rows)) "Sales")
  (define b (parameterize ([docx-editing-enabled #f]) (open! redline)))
  (define v (main-document-view))
  (define banner (send v get-banner))
  (check-true (send banner shown?))
  (check-regexp-match (regexp (regexp-quote docx-typing-refusal)) (send banner banner-label))
  (define asked #f)
  (parameterize ([open-in-word (lambda (p) (set! asked p) #t)])
    (send banner open-word!))
  (check-equal? asked (simplify-path redline))
  (kill-buffer! b))

;; ---- caps and small caps, synthesized as Word does -----------------------------------------------

(require "../rackmac-docx/tests/build.rkt")
(test-case "small caps and caps: capital glyphs (smaller for small caps), the characters unchanged"
  (define (r props text) (format "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\"/>~a</w:rPr><w:t xml:space=\"preserve\">~a</w:t></w:r>" props text))
  (define body (string-append "<w:p>" (r "<w:smallCaps/>" "ab") (r "" " AB ") (r "<w:caps/>" "ab") "</w:p>"))
  (define p (make-temporary-file "rackmac-caps~a.docx"))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-bytes (docx-bytes body) o)))
  (define b (open! p))
  (define v (main-document-view))
  (check-equal? (storage-string v) "ab AB ab" "the storage keeps the document's characters")
  (define-cstruct _Pt ([x _double] [y _double]))
  (define-cstruct _Sz ([w _double] [h _double]))
  (define-cstruct _Rc ([o _Pt] [s _Sz]))
  (define-cstruct _Rg ([loc _ulong] [len _ulong]))
  (define-values (glyphs widths)
    (let ()
      (start-atomic)
      (define pool (tell (tell (objc_lookUpClass "NSAutoreleasePool") alloc) init))
      (define tv (send v get-text-view))
      (define lm (tell tv layoutManager))
      (define tc (tell tv textContainer))
      (tellv lm ensureLayoutForTextContainer: tc)
      (define gs (for/list ([i (in-range 8)]) (tell #:type _ushort lm CGGlyphAtIndex: #:type _ulong i)))
      (define ws (for/list ([i (in-range 8)])
                   (Sz-w (Rc-s (tell #:type _Rc lm boundingRectForGlyphRange: #:type _Rg (make-Rg i 1) inTextContainer: tc)))))
      (tellv pool release)
      (end-atomic)
      (values gs ws)))
  (check-equal? (list-ref glyphs 0) (list-ref glyphs 3) "small-caps a is A's glyph")
  (check-equal? (list-ref glyphs 1) (list-ref glyphs 4))
  (check-equal? (list-ref glyphs 6) (list-ref glyphs 3) "caps a is A's glyph")
  (check-true (< (list-ref widths 0) (list-ref widths 3)) "small caps are smaller than capitals")
  (check-true (< (abs (- (list-ref widths 6) (list-ref widths 3))) 0.01) "caps are full size")
  (kill-buffer! b)
  (delete-file p))

(test-case "the text a search index holds: tracked changes accepted, deletions left out"
  (define t (docx-search-text (file->bytes redline)))
  (check-regexp-match #rx"one hundred thousand dollars" t)
  (check-false (regexp-match? #rx"fifty thousand" t) "deleted text is not found")
  (check-false (docx-search-text #"not a zip")))

;; rd-view-budget: the budget follows the machine's speed in this run. The same bytes are read into
;; the model and projected three times (pure Racket, CPU-bound like the open) and timed first; the
;; open must take under `budget-factor` times that, and never needs to beat 2 s. On a quiet Mac the
;; open takes about 1.45 s against a calibration of about 730 ms, so the budget is 2 s there; under
;; load both slow down together and the budget grows with them, while a regression that doubles
;; the open's own work (drawing every label, laying out the whole document) still fails.
(define budget-factor 2.75)
(test-case "a 200-page document opens in its view within its budget (2 s on a quiet Mac)"
  (define para (string-append
                "<w:p><w:pPr><w:jc w:val=\"both\"/><w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/></w:numPr></w:pPr>"
                "<w:r><w:rPr><w:b/></w:rPr><w:t>Indemnity.</w:t></w:r>"
                "<w:r><w:t xml:space=\"preserve\"> The Company shall indemnify and hold harmless each </w:t></w:r>"
                "<w:ins w:id=\"7\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"><w:r><w:t xml:space=\"preserve\">present and future </w:t></w:r></w:ins>"
                "<w:del w:id=\"8\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"><w:r><w:delText>former </w:delText></w:r></w:del>"
                "<w:r><w:t>Affiliate, its officers, directors, employees and agents against every loss, claim and expense arising from the matters described here.</w:t></w:r></w:p>"))
  (define numbering
    (string-append "<?xml version=\"1.0\"?><w:numbering " wml-namespaces "><w:abstractNum w:abstractNumId=\"0\">"
                   "<w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"decimal\"/><w:lvlText w:val=\"Section %1.\"/></w:lvl>"
                   "</w:abstractNum><w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))
  (define p (make-temporary-file "rackmac-200pages~a.docx"))
  (call-with-output-file p #:exists 'truncate
    (lambda (o) (write-bytes (docx-bytes (string-append (apply string-append (for/list ([i 4000]) para)) "<w:sectPr/>")
                                         #:parts (list (cons "word/numbering.xml" numbering)))
                             o)))
  (define bs (file->bytes p))
  (collect-garbage)
  (define c0 (current-inexact-milliseconds))
  (for ([i 3]) (void (docx-projection (open-docx bs))))
  (define calibration (- (current-inexact-milliseconds) c0))
  (collect-garbage)
  (define t0 (current-inexact-milliseconds))
  (define b (open! p))
  (define v (main-document-view))
  (define tv (send v get-text-view))
  (start-atomic)
  (define pool (tell (tell (objc_lookUpClass "NSAutoreleasePool") alloc) init))
  (define-cstruct _P ([x _double] [y _double]))
  (define-cstruct _S ([w _double] [h _double]))
  (define-cstruct _R ([o _P] [s _S]))
  (define r (make-R (make-P 0.0 0.0) (make-S 800.0 700.0)))
  (tellv tv cacheDisplayInRect: #:type _R r toBitmapImageRep: (tell tv bitmapImageRepForCachingDisplayInRect: #:type _R r))
  (tellv pool release)
  (end-atomic)
  (define elapsed (- (current-inexact-milliseconds) t0))
  (define budget (max 2000 (* budget-factor calibration)))
  (printf "docx view: 4,000 paragraphs (~a characters) open and first drawn in ~a ms; calibration ~a ms, budget ~a ms\n"
          (send (current-document) last-position) (round elapsed) (round calibration) (round budget))
  (check-true (< elapsed budget))
  (kill-buffer! b)
  (delete-file p))

;; The page in dark: its paper, caret and selection come from the tokens, the file's colors are adapted
;; and nothing is lost, and the switch back restores the file's own colors (docx-theme.rkt).
(define (view-color v which)      ; "RRGGBB" of the text view's 'page or 'caret color
  (define tv (send v get-text-view))
  (define raw (case which [(page) (tell tv backgroundColor)] [else (tell tv insertionPointColor)]))
  (define c (tell raw colorUsingColorSpace: (tell (objc_lookUpClass "NSColorSpace") sRGBColorSpace)))
  (define (hex x) (let ([h (number->string (inexact->exact (round (* 255 x))) 16)]) (if (= 1 (string-length h)) (string-append "0" h) h)))
  (string-upcase (string-append (hex (tell #:type _double c redComponent)) (hex (tell #:type _double c greenComponent))
                                (hex (tell #:type _double c blueComponent)))))

(test-case "dark appearance, default: the .docx page stays white and the file's own colors are untouched"
  (define b (open! redline))
  (define v (main-document-view))
  (define own (storage-attribute v 'color 0))
  (set-appearance! 'dark)
  (run-hook 'theme-changed)
  (pump)
  (check-equal? (view-color v 'caret) (hash-ref (docx-palette 'light) 'caret) "the light palette's caret on the white page")
  (check-equal? (storage-attribute v 'color 0) own "no adaptation")
  (check-equal? (send v paper-hex) "FFFFFF")
  (set-appearance! 'light)
  (kill-buffer! b))

(test-case "Dark Word pages on: dark paper, caret and adapted text in Dark Mode; the setting re-themes the open tab live"
  (define b (open! redline))
  (define v (main-document-view))
  (define light-color (storage-attribute v 'color 0))
  (set-appearance! 'dark)
  (run-hook 'theme-changed)
  (pump)
  (check-equal? (storage-attribute v 'color 0) light-color "setting off: nothing changes")
  (setting-set! 'docx-page-follows-theme #t)          ; fires 'setting-changed: the open tab re-themes
  (pump)
  (define dp (docx-palette 'dark))
  (check-equal? (send v paper-hex) (hash-ref dp 'page) "dark paper")
  (check-equal? (view-color v 'caret) (hash-ref dp 'caret) "caret")
  (check-not-equal? (storage-attribute v 'color 0) "000000" "no black text on the dark page")
  (when (equal? light-color "000000") (check-equal? (storage-attribute v 'color 0) (hash-ref dp 'text)))
  (setting-set! 'docx-page-follows-theme #f)
  (pump)
  (check-equal? (send v paper-hex) "FFFFFF")
  (check-equal? (storage-attribute v 'color 0) light-color "the file's own color is back")
  (set-appearance! 'light)
  (kill-buffer! b))
