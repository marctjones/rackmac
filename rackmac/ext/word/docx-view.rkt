#lang racket/base
;; The Word document view (docs/RICH-DOCUMENTS-DESIGN.md §4.2, rd-view-read): an NSTextView in a
;; panel%, hosted the way spike rd-spike-view proved (docs/spikes/docx-view.md), showing a
;; docx-document%'s lines with the attributes docx-render.rkt describes. Read-only: the view is
;; selectable, not editable; the model stays the truth and the storage is its projection, index
;; for index (labels are drawn, not stored), so the view's selection is the document's.
;;
;; The rules the spike found, kept here:
;; - Cocoa work runs atomically in an autorelease pool of its own (`cocoa`), and what is kept is
;;   retained: racket/gui's event pump replaces its root pool, and an autoreleased object used
;;   across a Racket thread switch can be freed under the code using it (the spike's two crashes).
;; - TextKit 1, built explicitly (storage, layout manager, container): tables need it.
;; - Callbacks from Cocoa do only quick work; anything that runs hooks or commands is queued.
;; - Command keys that reach the view (racket/gui's menus carry no shortcuts here, frame.rkt) go
;;   to Rackmac's keymaps, as the canvas's keys do.
;; - Closing releases everything natively: hiding frees nothing.
;;
;; - Caps and small caps are synthesized, as Word does, without changing the storage's characters:
;;   the layout manager's delegate swaps each lowercase letter's glyph for its capital's, at the
;;   run's size for caps and smaller for small caps (Times New Roman has no small-caps feature).
;;
;; - The page: the text is laid out at the width Word wraps it (the last section's page less its margins,
;;   docx-page-geometry), on a sheet of white paper that width plus its margins, centred on the
;;   window's own background (the desk), as Word's and Pages' page views are. In Dark Mode the desk goes
;;   dark and the paper stays white (doc-style.rkt `page-paper`, decision R5). In a window narrower
;;   than the page, the paper fills it and the text column narrows, keeping the margins.
;;
;; Not built yet: tables as NSTextTable blocks (rd-tabs-view); markup choices other than All Markup.
(require racket/class racket/gui/base racket/list racket/string
         ffi/unsafe ffi/unsafe/atomic
         (only-in ffi/unsafe/objc tell tellv define-objc-class objc_lookUpClass objc_getProtocol
                  _id _BOOL super-tell self)
         "docx-document.rkt" "docx-render.rkt" "../../platform.rkt" "../../hook.rkt" "../../command.rkt" "../../keymap.rkt"
         "../../input.rkt" "docx-banner.rkt" "../../doc-style.rkt" "docx-theme.rkt" (only-in "../../ui/tokens.rkt" current-appearance set-appearance!)
         (only-in "docx-lib.rkt" para-view-spans span-start span-end projection-comments
                  docx-page-geometry page-geometry-width page-geometry-left page-geometry-right
                  page-geometry-text-width))
(provide docx-view% docx-view-available? view-text-views-freed storage-string storage-attribute
         storage-length label-draws page-layout desk-margin)

(define docx-view-available? (mac?))

;; ---- Cocoa ---------------------------------------------------------------------------------
;; Everything below is bound only on macOS; elsewhere docx-document.rkt shows a sentence instead.
(define-syntax-rule (when-mac body ...) (when docx-view-available? body ...))

(define-cstruct _NSPoint ([x _double] [y _double]))
(define-cstruct _NSSize ([width _double] [height _double]))
(define-cstruct _NSRect ([origin _NSPoint] [size _NSSize]))
(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define (rect x y w h) (make-NSRect (make-NSPoint x y) (make-NSSize w h)))
(define (rect-w r) (NSSize-width (NSRect-size r)))
(define (rect-h r) (NSSize-height (NSRect-size r)))

(define-syntax-rule (cocoa body ...)
  (call-cocoa (lambda () body ...)))
(define (call-cocoa thunk)
  (start-atomic)
  (define pool (tell (tell (cls "NSAutoreleasePool") alloc) init))
  (dynamic-wind void thunk (lambda () (tellv pool release) (end-atomic))))

(define (cls name) (objc_lookUpClass name))
(define (ns s) (tell (cls "NSString") stringWithUTF8String: #:type _string s))
(define (from-ns o) (and o (tell #:type _string o UTF8String)))
(define (appkit name) (get-ffi-obj name #f _id))
(define (num n) (tell (cls "NSNumber") numberWithDouble: #:type _double (exact->inexact n)))
(define (int-num n) (tell (cls "NSNumber") numberWithLong: #:type _long n))

;; Attribute names, read once (AppKit's globals).
(define-values (A-font A-para A-color A-strike A-strike-color A-under A-under-color A-baseline A-back A-tooltip)
  (if docx-view-available?
      (apply values (map appkit '("NSFontAttributeName" "NSParagraphStyleAttributeName"
                                  "NSForegroundColorAttributeName" "NSStrikethroughStyleAttributeName"
                                  "NSStrikethroughColorAttributeName" "NSUnderlineStyleAttributeName"
                                  "NSUnderlineColorAttributeName" "NSBaselineOffsetAttributeName"
                                  "NSBackgroundColorAttributeName" "NSToolTipAttributeName")))
      (values #f #f #f #f #f #f #f #f #f #f)))
(define underline-single 1)
(define underline-double 9)

;; NSTextAlignment: Apple silicon uses the iOS values (center 1, right 2), Intel the old AppKit
;; ones (right 1, center 2); left and justified are 0 and 3 on both.
(define ios-alignment? (eq? (system-type 'arch) 'aarch64))
(define (alignment a)
  (case a
    [(center) (if ios-alignment? 1 2)]
    [(right) (if ios-alignment? 2 1)]
    [(justified) 3]
    [else 0]))

;; The page: white paper in a light appearance, the dark surface in a dark one (doc-style.rkt `page-paper`, the
;; colors in docx-theme.rkt). Labels this view adds (a placeholder's name) take the palette's quiet text.
(define (palette-color role)
  (hex->color (hash-ref (docx-palette (docx-page-appearance)) role)))
(define (page-color)
  (case (page-paper 'docx)
    [(white) (tell (cls "NSColor") whiteColor)]
    [else (palette-color 'page)]))
(define (text-hex) (hash-ref (docx-palette (docx-page-appearance)) 'text))
(define (placeholder-hex) (hash-ref (docx-palette (docx-page-appearance)) 'placeholder))

(define (hex->color hex)
  (define n (or (string->number hex 16) 0))
  (define (part shift) (exact->inexact (/ (bitwise-and (arithmetic-shift n (- shift)) 255) 255)))   ; (/ 0 255.0) is exact 0
  (tell (cls "NSColor") colorWithSRGBRed: #:type _double (part 16) green: #:type _double (part 8)
        blue: #:type _double (part 0) alpha: #:type _double 1.0))

;; A font by family name, bold and italic through the font manager; the system font when the
;; family is not installed (Aptos, Calibri on a Mac without Office).
(define (font-for family size bold? italic?)
  (define base (or (and family (tell (cls "NSFont") fontWithName: (ns family) size: #:type _double size))
                   (tell (cls "NSFont") systemFontOfSize: #:type _double size)))
  (define fm (tell (cls "NSFontManager") sharedFontManager))
  (define traits (bitwise-ior (if bold? 2 0) (if italic? 1 0)))  ; NSBoldFontMask 2, NSItalicFontMask 1
  (if (zero? traits) base (or (tell fm convertFont: base toHaveTrait: #:type _ulong traits) base)))

;; ---- the subclasses --------------------------------------------------------------------------
;; Each text view finds its Racket side through this table, keyed by its address.
(define views (make-hash))                 ; address -> docx-view%
(define (view-of tv) (hash-ref views (cast tv _pointer _intptr) #f))
(define freed 0)
(define (view-text-views-freed) freed)

(define sel_getName (and docx-view-available? (get-ffi-obj "sel_getName" #f (_fun _pointer -> _string))))

(define RackmacDocxDelegate #f)
(define RackmacDocxTextView #f)

(define (eval-objc-classes!)
  (define-objc-class RackmacDocxDelegate* (cls "NSObject")
    #:protocols ((objc_getProtocol "NSTextViewDelegate"))
    []
    ;; The text system never edits the storage: the edit goes to the document as an operation and the
    ;; storage is the projection of what it did (refuse and re-project, docs/spikes/docx-view.md), except
    ;; while an input method composes, when the marked text lives in the storage alone until it commits.
    (-a _BOOL (textView: [_id tv] shouldChangeTextInRange: [_NSRange r] replacementString: [_id s])
       (define v (view-of tv))
       (and v (send v text-edit! (NSRange-location r) (NSRange-length r) (if s (from-ns s) ""))))
    ;; NSLayoutManagerDelegate: caps and small caps (see the header).
    (-a _ulong (layoutManager: [_id lm] shouldGenerateGlyphs: [_pointer glyphs] properties: [_pointer props]
                characterIndexes: [_pointer idxs] font: [_id font] forGlyphRange: [_NSRange gr])
        (synthesize-caps! lm glyphs props idxs font gr))
    (-a _void (textViewDidChangeSelection: [_id note])
       (define tv (tell note object))
       (define v (view-of tv))
       (when v
         (define r (tell #:type _NSRange tv selectedRange))
         (send v selection-moved! (NSRange-location r) (+ (NSRange-location r) (NSRange-length r))))))
  (define-objc-class RackmacDocxTextView* (cls "NSTextView")
    []
    (-a _void (dealloc) (set! freed (add1 freed)))      ; define-objc-class calls super's dealloc itself
    ;; The desk and the paper under the text; then the text; then numbering and placeholder labels,
    ;; drawn in the text's margin.
    (-a _void (drawRect: [_NSRect dirty])
       (define v (view-of self))
       (when v (send v draw-page! self dirty))
       (super-tell #:type _void drawRect: #:type _NSRect dirty)
       (when v (send v draw-labels! self dirty)))
    ;; Input methods: composing is shown from the storage and the model hears nothing; the commit, by
    ;; insertText: or unmarkText, is one edit.
    (-a _void (setMarkedText: [_id s] selectedRange: [_NSRange sel] replacementRange: [_NSRange rep])
       (define v (view-of self))
       (when v (send v marking! #t self rep))
       (super-tell #:type _void setMarkedText: s selectedRange: #:type _NSRange sel replacementRange: #:type _NSRange rep)
       (when v (send v marking! #f self rep)))
    (-a _void (insertText: [_id s] replacementRange: [_NSRange rep])
       (define v (view-of self))
       (define composing? (and v (tell #:type _BOOL self hasMarkedText)))
       (define start (and composing? (NSRange-location (tell #:type _NSRange self markedRange))))
       (when composing? (send v committing! #t))
       (super-tell #:type _void insertText: s replacementRange: #:type _NSRange rep)
       (when composing?
         (send v committing! #f)
         (send v commit-marked! start (from-ns (if (tell #:type _BOOL s isKindOfClass: (cls "NSAttributedString")) (tell s string) s)))))
    (-a _void (unmarkText)
       (define v (view-of self))
       (define composing? (and v (tell #:type _BOOL self hasMarkedText)))
       (define r (and composing? (tell #:type _NSRange self markedRange)))
       (define str (and composing? (from-ns (tell (tell self textStorage) string))))
       (when composing? (send v committing! #t))
       (super-tell #:type _void unmarkText)
       (when composing?
         (send v committing! #f)
         (send v commit-marked! (NSRange-location r) (substring str (NSRange-location r) (+ (NSRange-location r) (NSRange-length r))))))
    ;; Command keys (and Control and function keys) go to Rackmac's keymaps first.
    (-a _void (keyDown: [_id ev])
       (define v (view-of self))
       (unless (and v (send v key-down! ev))
         (super-tell #:type _void keyDown: ev))))
  (set! RackmacDocxDelegate RackmacDocxDelegate*)
  (set! RackmacDocxTextView RackmacDocxTextView*))

(when-mac (eval-objc-classes!))

;; ---- reading the storage (tests, and the view itself) ----------------------------------------
(define (storage-length v) (cocoa (tell #:type _ulong (send v get-storage) length)))
(define (storage-string v) (cocoa (from-ns (tell (send v get-storage) string))))
;; The attribute at index i: name is one of 'font-name 'font-size 'bold 'italic 'color 'strike
;; 'strike-color 'underline 'underline-color 'background 'baseline 'alignment 'head-indent
;; 'first-line-indent 'before 'after 'line-multiple 'tooltip.
(define (storage-attribute v name i)
  (cocoa
   (define st (send v get-storage))
   (define (attr a) (tell st attribute: a atIndex: #:type _ulong i effectiveRange: #f))
   (define (color->hex c)
     (and c (let ([c (tell c colorUsingColorSpace: (tell (cls "NSColorSpace") sRGBColorSpace))])
              (format "~a~a~a" (hex2 (inexact->exact (round (* 255 (tell #:type _double c redComponent)))))
                      (hex2 (inexact->exact (round (* 255 (tell #:type _double c greenComponent)))))
                      (hex2 (inexact->exact (round (* 255 (tell #:type _double c blueComponent)))))))))
   (define (int-of a) (let ([o (attr a)]) (if o (tell #:type _long o integerValue) 0)))
   (define (para) (attr A-para))
   (case name
     [(font-name) (from-ns (tell (attr A-font) familyName))]
     [(font-size) (tell #:type _double (attr A-font) pointSize)]
     [(bold italic)
      (define traits (tell #:type _ulong (tell (cls "NSFontManager") sharedFontManager) traitsOfFont: (attr A-font)))
      (positive? (bitwise-and traits (if (eq? name 'bold) 2 1)))]
     [(color) (color->hex (attr A-color))]
     [(strike) (int-of A-strike)]
     [(strike-color) (color->hex (attr A-strike-color))]
     [(underline) (int-of A-under)]
     [(underline-color) (color->hex (attr A-under-color))]
     [(background) (color->hex (attr A-back))]
     [(baseline) (let ([o (attr A-baseline)]) (if o (tell #:type _double o doubleValue) 0.0))]
     [(tooltip) (let ([o (attr A-tooltip)]) (and o (from-ns o)))]
     [(alignment) (let ([p (para)]) (and p (tell #:type _long p alignment)))]
     [(head-indent) (tell #:type _double (para) headIndent)]
     [(first-line-indent) (tell #:type _double (para) firstLineHeadIndent)]
     [(before) (tell #:type _double (para) paragraphSpacingBefore)]
     [(after) (tell #:type _double (para) paragraphSpacing)]
     [(line-multiple) (tell #:type _double (para) lineHeightMultiple)]
     [else (raise-argument-error 'storage-attribute "an attribute name" name)])))
(define (hex2 n) (string-upcase (let ([s (number->string n 16)]) (if (= 1 (string-length s)) (string-append "0" s) s))))

;; How many labels the last drawing drew (tests: labels are drawn, never stored).
(define label-draws (make-parameter #f))

;; ---- the page --------------------------------------------------------------------------------
;; Where the paper and the text go across a view `view-w` points wide, for a page `page-w` wide with
;; margins `left` and `right`: (values paper-x paper-w text-x text-w). The paper is centred with at least
;; desk-margin of desk either side; in a narrower view it fills the view less that, and the text column
;; narrows (never below min-text-width), keeping the margins.
(define desk-margin 24.0)
(define min-text-width 160.0)
(define (page-layout view-w page-w left right)
  (define room (- view-w (* 2 desk-margin)))
  (cond
    [(>= room page-w)
     (define paper-x (/ (- view-w page-w) 2.0))
     (values paper-x page-w (+ paper-x left) (- page-w left right))]
    [else
     (define paper-x (min desk-margin (max 0.0 (/ (- view-w min-text-width left right) 2.0))))
     (define paper-w (max 0.0 (- view-w (* 2 paper-x))))
     (values paper-x paper-w (+ paper-x left) (max min-text-width (- paper-w left right)))]))

;; ---- the pane --------------------------------------------------------------------------------

(define docx-view%
  (class vertical-panel%
    (init-field document)
    (super-new [spacing 0] [border 0])
    (define banner (new docx-banner% [parent this] [document document]))
    (unless (send banner shown?) (send this change-children (lambda (cs) (remq banner cs))))
    (define/public (get-banner) banner)
    (define/public (paper-hex)                    ; "RRGGBB" of the paper now, for tests
      (if (eq? (page-paper 'docx) 'white) "FFFFFF" (hash-ref (docx-palette (docx-page-appearance)) 'page)))
    (define host (new host-panel% [parent this] [on-resize (lambda () (sync-frame!))]))
    (define storage #f) (define lm #f) (define tc #f) (define scroll #f) (define tv #f) (define delegate #f)
    (define labels (vector))            ; by storage index: (list index text x size font bold [placeholder])
    (define drawn (make-hasheqv))                 ; storage index -> #t, for the labels drawn since the last reset
    (define geometry (docx-page-geometry (send document get-model)))
    (define paper-x 0.0) (define paper-w 0.0)       ; across the text view, set by layout-page!
    (define/public (paper-span) (values paper-x paper-w))
    (define/public (get-storage) storage)
    (define/public (get-text-view) tv)
    (define/public (labels-drawn) (hash-count drawn)) ; distinct labels since the last reset: AppKit may draw in
                                                      ; pieces or twice (a cache-display pass), so passes are not counted
    (define/public (reset-labels-drawn!) (hash-clear! drawn))
    (define/public (get-labels) (vector->list labels))
    (define/public (get-host) host)

    (define (build!)
      (cocoa
       (define host-view (send host get-client-handle))
       (define bounds (tell #:type _NSRect host-view bounds))
       (define w (rect-w bounds))
       (define h (rect-h bounds))
       (set! storage (tell (tell (cls "NSTextStorage") alloc) init))
       (set! lm (tell (tell (cls "NSLayoutManager") alloc) init))
       (tellv storage addLayoutManager: lm)
       (set! delegate (tell (tell RackmacDocxDelegate alloc) init))
       (tellv lm setDelegate: delegate)
       (tellv lm release)                         ; the storage holds it
       (tellv lm setAllowsNonContiguousLayout: #:type _BOOL #t)
       (set! tc (tell (tell (cls "NSTextContainer") alloc) initWithSize: #:type _NSSize (make-NSSize w 1e7)))
       (tellv tc setWidthTracksTextView: #:type _BOOL #f)     ; the page's text width (layout-page!)
       (tellv tc setLineFragmentPadding: #:type _double 0.0)
       (tellv lm addTextContainer: tc)
       (tellv tc release)                         ; the layout manager holds it
       (set! scroll (tell (tell (cls "NSScrollView") alloc) initWithFrame: #:type _NSRect (rect 0.0 0.0 w h)))
       (tellv scroll setHasVerticalScroller: #:type _BOOL #t)
       (tellv scroll setAutoresizingMask: #:type _uint64 18)     ; width and height follow the panel
       (tellv scroll setDrawsBackground: #:type _BOOL #t)
       (tellv scroll setBackgroundColor: (tell (cls "NSColor") windowBackgroundColor))   ; the desk
       (set! tv (tell (tell RackmacDocxTextView alloc) initWithFrame: #:type _NSRect (rect 0.0 0.0 w h) textContainer: tc))
       (tellv tv setVerticallyResizable: #:type _BOOL #t)
       (tellv tv setHorizontallyResizable: #:type _BOOL #f)
       (tellv tv setAutoresizingMask: #:type _uint64 2)
       (tellv tv setMaxSize: #:type _NSSize (make-NSSize 1e7 1e7))
       (tellv tv setTextContainerInset: #:type _NSSize (make-NSSize page-margin (+ desk-margin page-margin)))
       (tellv tv setEditable: #:type _BOOL #f)           ; refresh-editable! turns it on once typing is allowed
       (tellv tv setSelectable: #:type _BOOL #t)
       (tellv tv setRichText: #:type _BOOL #t)
       (tellv tv setAllowsUndo: #:type _BOOL #f)
       (tellv tv setDrawsBackground: #:type _BOOL #f)          ; draw-page! paints the desk and the paper
       (apply-page-colors!)
       (tellv tv setDelegate: delegate)
       (tellv scroll setDocumentView: tv)
       (tellv tv release)                         ; the scroll view holds it
       (tellv host-view addSubview: scroll)
       (hash-set! views (cast tv _pointer _intptr) this))
      (layout-page!)
      (fill!)
      (refresh-editable!))

    ;; The page's colors that are not text: the caret and the selection. Called at build and again when
    ;; the appearance changes (retheme!); the paper itself is painted by draw-page!.
    (define (apply-page-colors!)
      (tellv tv setInsertionPointColor: (palette-color 'caret))
      (tellv tv setSelectedTextAttributes: (dict (list A-back (palette-color 'selection)))))

    ;; The appearance changed (appearance.rkt's 'theme-changed): the paper and every color drawn from
    ;; it, the file's own colors adapted again, the selection kept.
    (define (retheme!)
      (when tv
        (define sel (cocoa (tell #:type _NSRange tv selectedRange)))
        (cocoa (apply-page-colors!))
        (fill!)
        (cocoa (tellv tv setSelectedRange: #:type _NSRange sel)
               (tellv tv setNeedsDisplay: #:type _BOOL #t))))
    (add-hook! 'theme-changed retheme!)
    (define (setting-moved name . _) (when (eq? name 'docx-page-follows-theme) (retheme!)))
    (add-hook! 'setting-changed setting-moved)

    ;; Places the paper and the text column for the view's width now (or `w`, for tests): the text
    ;; container's width is the page's text width and its inset puts it on the paper.
    (define/public (layout-page! [w #f])
      (when tv
        (cocoa
         (define content (tell #:type _NSSize scroll contentSize))
         (define view-w (or w (NSSize-width content)))
         ;; a short document still has paper to the bottom of the window
         (tellv tv setMinSize: #:type _NSSize (make-NSSize 0.0 (NSSize-height content)))
         (define-values (px pw tx tw)
           (page-layout view-w (page-geometry-width geometry) (page-geometry-left geometry) (page-geometry-right geometry)))
         (set! paper-x px) (set! paper-w pw)
         (tellv tc setContainerSize: #:type _NSSize (make-NSSize tw 1e7))
         (tellv tv setTextContainerInset: #:type _NSSize (make-NSSize tx (+ desk-margin page-margin)))
         (tellv tv setNeedsDisplay: #:type _BOOL #t))))
    (define/public (text-column)                  ; (values x width) of the text in the view, for tests
      (cocoa (values (NSPoint-x (tell #:type _NSPoint tv textContainerOrigin))
                     (NSSize-width (tell #:type _NSSize tc containerSize)))))

    ;; The desk (the window's background, which follows the appearance) and the white paper on it,
    ;; from desk-margin below the top to the bottom of the view, with a hairline edge.
    (define/public (draw-page! view dirty)
      (define colors (cls "NSColor"))
      (define h (rect-h (tell #:type _NSRect view bounds)))
      (tellv (tell colors windowBackgroundColor) set)
      (tellv (cls "NSBezierPath") fillRect: #:type _NSRect dirty)
      (define paper (rect paper-x desk-margin paper-w (max 0.0 (- h desk-margin))))
      (tellv (page-color) set)
      (tellv (cls "NSBezierPath") fillRect: #:type _NSRect paper)
      (tellv (tell colors separatorColor) set)
      (tellv (cls "NSBezierPath") strokeRect: #:type _NSRect
             (rect (- paper-x 0.5) (- desk-margin 0.5) (+ paper-w 1.0) (max 0.0 (- h desk-margin)))))

;; After the document changed (an edit, accept, reject, undo): the storage again. w is the window
    ;; docx-document% found (its `project!`): only those lines are replaced when that is safe, so one edit
    ;; costs the paragraphs it touched, not the page; #f, a change in who is colored what, in what the
    ;; comments highlight beyond the window, or a storage that is not the document's (marked text under
    ;; way) fills it all.
    (define/public (refill! [w #f])
      (when tv
        (refresh-editable!)
        (cond
          [(composing?) (set! stale? #t)]
          [else
           (unless (and w (not stale?) (patch! w)) (fill!))
           (set! stale? #f)
           (cocoa (tellv tv setNeedsDisplay: #:type _BOOL #t))])))
    (define stale? #f)                  ; the storage fell behind the document while text was being composed
    (define colors (hash))              ; author -> color, as the storage was last drawn
    (define comment-list '())           ; the comments' ranges as last drawn
    (define stored-length 0)            ; the storage's length when it last matched the document
    (define (composing?) (and tv (cocoa (tell #:type _BOOL tv hasMarkedText))))

    ;; Whether typing reaches the document: the text view takes the caret and input methods only then.
    (define/public (refresh-editable!)
      (when tv
        (define yes (not (send document typing-refusal)))
        (cocoa (unless (eq? yes (tell #:type _BOOL tv isEditable))
                 (tellv tv setEditable: #:type _BOOL yes)))))

    (define (all-colors lines)
      (author-colors (append* (for/list ([l (in-vector lines)] #:when (line-pv l)) (para-view-spans (line-pv l))))))
    (define (comment-list-now)
      (comment-ranges (send document get-projection) (lambda (loc) (send document locator->position loc))))

    ;; One line of the storage, as an attributed string the caller releases: its text and a newline unless
    ;; it is the document's last, a paragraph style, and one attributed run per span. The same builder
    ;; serves the whole document and a window of it, so the colors adapted to the page, the revisions and
    ;; the small caps are the same either way (and `retheme!` finds them all).
    (define (line-astring l last?)
      (define pv (line-pv l))
      (define spec (and pv (paragraph-spec pv)))
      (define pstyle (paragraph-style spec))
      (define fallback-font (font-for #f default-font-size #f #f))
      (define text (string-append (line-text l) (if last? "" "\n")))
      (define base-attrs (list A-para pstyle A-font fallback-font A-color (hex->color (text-hex))))
      (define a (tell (tell (cls "NSMutableAttributedString") alloc)
                      initWithString: (ns text) attributes: (dict base-attrs)))
      (when pv
        (for ([s (in-list (para-view-spans pv))])
          (define r (adapt-run-colors (run-spec s colors) (docx-page-appearance)))
          (define attrs (run-attributes r))
          (tellv a addAttributes: (dict attrs)
                 range: #:type _NSRange (make-NSRange (span-start s) (- (span-end s) (span-start s))))
          ;; small caps: the lowercase letters at the smaller size (their glyphs become capitals)
          (when (and (hash-ref r 'small-caps) (not (hash-ref r 'caps)))
            (define small (scaled-font (cadr attrs) small-caps-scale))
            (for ([rg (in-list (lowercase-stretches (line-text l) (span-start s) (span-end s)))])
              (tellv a addAttribute: A-font value: small
                     range: #:type _NSRange (make-NSRange (car rg) (- (cdr rg) (car rg))))))))
      (when (line-island l)
        (tellv a addAttributes: (dict (list A-color (hex->color (placeholder-hex))))
               range: #:type _NSRange (make-NSRange 0 (string-length (line-text l)))))
      a)

    ;; The labels drawn in the margin: numbering labels and the placeholders of empty islands, by storage
    ;; index. Derived from the lines alone, so a renumbering that moved no text still moves them.
    (define (labels-of lines)
      (list->vector
       (append*
        (for/list ([l (in-vector lines)])
          (define pv (line-pv l))
          (define spec (and pv (paragraph-spec pv)))
          (define lbl (and spec (hash-ref spec 'label)))
          (append
           (if lbl
               (let ([first-run (let ([ss (para-view-spans pv)]) (and (pair? ss) (adapt-run-colors (run-spec (car ss) colors) (docx-page-appearance))))])
                 (list (list (line-start l) (car lbl) (caddr lbl)
                             (if first-run (hash-ref first-run 'size) default-font-size)
                             (and first-run (hash-ref first-run 'font))
                             (and first-run (hash-ref first-run 'bold)))))
               '())
           (if (and (line-island l) (string=? (line-text l) ""))
               (list (list (line-start l) (island-label (line-island l)) 0.0 default-font-size #f #f 'placeholder))
               '()))))))

    (define (shade-comments! out ranges from)
      (for ([c (in-list ranges)])
        (define s (max (car c) from))
        (define e (min (cdr c) (+ from (cocoa (tell #:type _ulong out length)))))
        (when (< s e)
          (tellv out addAttribute: A-back value: (hex->color (docx-comment-fill (docx-page-appearance)))
                 range: #:type _NSRange (make-NSRange (- s from) (- e s))))))

    ;; The storage, from all of the document's lines.
    (define (fill!)
      (define lines (send document get-line-vector))
      (set! colors (all-colors lines))
      (set! comment-list (comment-list-now))
      (set! labels (labels-of lines))
      (cocoa
       (define out (tell (tell (cls "NSMutableAttributedString") alloc) init))
       (define last-k (sub1 (vector-length lines)))
       (for ([l (in-vector lines)] [k (in-naturals)])
         (define a (line-astring l (= k last-k)))
         (tellv out appendAttributedString: a)
         (tellv a release))
       (shade-comments! out comment-list 0)
       (tellv storage beginEditing)
       (tellv storage setAttributedString: out)
       (tellv storage endEditing)
       (set! stored-length (tell #:type _ulong storage length))
       (tellv out release)))

    ;; The window's lines, in place of the old ones. #f when a full fill is needed instead.
    (define (patch! w)
      (define lines (send document get-line-vector))
      (define os (vector-ref w 0)) (define oe (vector-ref w 1)) (define ne (vector-ref w 2))
      (define new-colors (all-colors lines))
      (define new-comments (comment-list-now))
      (define delta (- ne oe))
      (cond
        [(not (= (cocoa (tell #:type _ulong storage length)) stored-length)) #f]
        [(not (equal? new-colors colors)) #f]
        [(not (equal? (outside-parts comment-list os oe delta) (outside-parts new-comments os ne 0))) #f]
        [else
         (set! comment-list new-comments)
         (set! labels (labels-of lines))
         (when (or (< os oe) (< os ne))
           (cocoa
            (define out (tell (tell (cls "NSMutableAttributedString") alloc) init))
            (define last-k (sub1 (vector-length lines)))
            (for ([k (in-range (vector-ref w 3) (vector-ref w 5))])
              (define a (line-astring (vector-ref lines k) (= k last-k)))
              (tellv out appendAttributedString: a)
              (tellv a release))
            (shade-comments! out new-comments os)
            (tellv storage beginEditing)
            (tellv storage replaceCharactersInRange: #:type _NSRange (make-NSRange os (- oe os)) withAttributedString: out)
            (tellv storage endEditing)
            (set! stored-length (tell #:type _ulong storage length))
            (tellv out release)))
         #t]))

    ;; The scroll view fills the host: autoresizing keeps it so once the host has a size, and
    ;; this sets it whenever racket/gui lays the host out (a hidden window's host starts at 0 x 0).
    (define (sync-frame!)
      (when scroll
        (cocoa (tellv scroll setFrame: #:type _NSRect (tell #:type _NSRect (send host get-client-handle) bounds)))
        (layout-page!)))

    ;; ---- callbacks (from the subclasses; quick, nothing that runs hooks synchronously) ----
    (define/public (selection-moved! s e)
      (queue-callback (lambda () (send document note-selection! s e))))

    ;; ---- typing (rd-view-edit, #448) ----
    ;; The text system asks to change [loc, loc+len) to str. Answer #t only while composing (marked
    ;; text edits the storage on its own); otherwise the document does it as one operation, here and
    ;; now (the storage and the caret are right when this returns; what may wait is queued), and the
    ;; text system's own edit is refused.
    (define composing-now? #f)
    (define committing-now? #f)
    (define compose-origin #f)            ; (start . length) of the text the composition replaces
    (define/public (marking! on? tv-obj rep)
      (when (and on? (not (tell #:type _BOOL tv-obj hasMarkedText)))      ; the first mark of a composition
        (define r (if (= (NSRange-location rep) NSNotFound)
                      (tell #:type _NSRange tv-obj selectedRange)
                      rep))
        (set! compose-origin (cons (NSRange-location r) (NSRange-length r))))
      (set! composing-now? on?))
    (define/public (committing! on?) (set! committing-now? on?))
    (define/public (text-edit! loc len str)
      (cond
        [(or composing-now? committing-now?) #t]
        [else
         (define sel (tell #:type _NSRange tv selectedRange))
         (send document replace-text! loc len str
               (cons (NSRange-location sel) (+ (NSRange-location sel) (NSRange-length sel)))
               #:defer? #t)
         #f]))
    ;; The composition ended with `str` at `start` in the storage. The model has not heard of it: put the
    ;; storage back as the document has it over the lines the composition touched (all of it if the
    ;; document moved meanwhile), then make the edit through the document, which draws the result.
    (define/public (commit-marked! start str)
      (define from (if compose-origin (car compose-origin) start))
      (define replaced (if compose-origin (cdr compose-origin) 0))
      (set! compose-origin #f)
      (cond
        [stale? (fill!) (set! stale? #f)]
        [else (restore-lines! from replaced (string-length str))])
      (define sel (cocoa (tell #:type _NSRange tv selectedRange)))
      (send document replace-text! from replaced str
            (cons (NSRange-location sel) (+ (NSRange-location sel) (NSRange-length sel)))
            #:defer? #t))
    ;; The storage over the document's lines that cover [from, from+replaced), which holds `now` characters
    ;; there instead (the composed text), as the document says it should be.
    (define (restore-lines! from replaced now)
      (define lines (send document get-line-vector))
      (define n (vector-length lines))
      (define i0 (send document line-index-at from))
      (define i1 (send document line-index-at (+ from replaced)))
      (define ls (line-start (vector-ref lines i0)))
      (define last-l (vector-ref lines i1))
      (define le (+ (line-start last-l) (string-length (line-text last-l)) (if (= i1 (sub1 n)) 0 1)))
      (cocoa
       (define out (tell (tell (cls "NSMutableAttributedString") alloc) init))
       (for ([k (in-range i0 (add1 i1))])
         (define a (line-astring (vector-ref lines k) (= k (sub1 n))))
         (tellv out appendAttributedString: a)
         (tellv a release))
       (shade-comments! out comment-list ls)
       (tellv storage beginEditing)
       (tellv storage replaceCharactersInRange: #:type _NSRange (make-NSRange ls (+ (- le ls) (- now replaced))) withAttributedString: out)
       (tellv storage endEditing)
       (set! stored-length (tell #:type _ulong storage length))
       (tellv out release)))

    ;; Labels: each drawn at its paragraph's first line, at its x, on the text's baseline; only the
    ;; ones whose paragraph starts in the rectangle being drawn, so scrolling a long document does
    ;; not lay out all of it.
    (define/public (draw-labels! view dirty)
      (define origin (tell #:type _NSPoint view textContainerOrigin))
      (define len (tell #:type _ulong storage length))
      (define local (make-NSRect (make-NSPoint (- (NSPoint-x (NSRect-origin dirty)) (NSPoint-x origin))
                                               (- (NSPoint-y (NSRect-origin dirty)) (NSPoint-y origin)))
                                 (NSRect-size dirty)))
      (define glyphs (tell #:type _NSRange lm glyphRangeForBoundingRect: #:type _NSRect local inTextContainer: tc))
      (define chars (tell #:type _NSRange lm characterRangeForGlyphRange: #:type _NSRange glyphs actualGlyphRange: #f))
      (define from (NSRange-location chars))
      (define to (+ from (NSRange-length chars)))
      (for ([lb (in-vector labels (first-label-at from))])
        #:break (> (car lb) to)
        (define idx (car lb))
        (when (< idx len)
          (define g (tell #:type _ulong lm glyphIndexForCharacterAtIndex: #:type _ulong idx))
          (define frag (tell #:type _NSRect lm lineFragmentRectForGlyphAtIndex: #:type _ulong g effectiveRange: #f))
          (define loc (tell #:type _NSPoint lm locationForGlyphAtIndex: #:type _ulong g))
          (define placeholder? (and (> (length lb) 6) (eq? (list-ref lb 6) 'placeholder)))
          (define font (font-for (list-ref lb 4) (list-ref lb 3) (list-ref lb 5) placeholder?))
          (define attrs (dict (list A-font font A-color (hex->color (if placeholder? (placeholder-hex) (text-hex))))))
          (define ascender (tell #:type _double font ascender))
          (define x (+ (NSPoint-x origin) (list-ref lb 2)))
          (define y (+ (NSPoint-y origin) (NSPoint-y (NSRect-origin frag)) (NSPoint-y loc) (- ascender)))
          (tellv (ns (list-ref lb 1)) drawAtPoint: #:type _NSPoint (make-NSPoint x y) withAttributes: attrs)
          (hash-set! drawn idx #t))))

    ;; The first label at or after storage index i (labels are in index order).
    (define (first-label-at i)
      (let loop ([lo 0] [hi (vector-length labels)])
        (if (>= lo hi) lo
            (let ([mid (quotient (+ lo hi) 2)])
              (if (< (car (vector-ref labels mid)) i) (loop (add1 mid) hi) (loop lo mid))))))

    ;; A key with Command, Control or a function key: Rackmac's command for it, if one is bound,
    ;; queued to run after this callback returns. #t when the key was taken.
    (define/public (key-down! ev)
      (define flags (tell #:type _uint64 ev modifierFlags))
      (define (bit n) (positive? (bitwise-and flags (arithmetic-shift 1 n))))
      (define cmd? (bit 20)) (define ctrl? (bit 18)) (define alt? (bit 19)) (define shift? (bit 17))
      (define code (key-code-of ev))
      (define k (and code (or cmd? ctrl? (symbol? code))
                     (event->key (new key-event% [key-code code] [shift-down shift?] [control-down ctrl?]
                                      [meta-down (if (mac?) cmd? alt?)] [alt-down alt?]))))
      (define tab (send document get-tab))
      (define-values (kind name) (if k (lookup-key (send tab get-keymaps) (list k)) (values #f #f)))
      ;; Bound: taken, and run later if its #:when allows (an arbitrary thunk, never evaluated here
      ;; in atomic mode); as on the canvas, a bound key that does not apply does nothing.
      (cond
        [(eq? kind 'command)
         ;; the tab that got the key runs it, even if the focus moves before the callback (buffer.rkt's
         ;; run-key-command binds the command context to it)
         (queue-callback (lambda () (send tab run-key-command name k)))
         #t]
        [else #f]))

    ;; ---- for docx-document% ----
    (define/public (show-selection! s e)
      (when tv
        (cocoa (tellv tv setSelectedRange: #:type _NSRange (make-NSRange s (- e s)))
               (tellv tv scrollRangeToVisible: #:type _NSRange (make-NSRange s (- e s))))))
    (define/public (focus-text!)
      (when tv
        (cocoa (define w (tell tv window))
               (when w (tellv w makeFirstResponder: tv)))))
    ;; Paper is white: a dark page prints in the light palette, then the screen goes back (as pdf-export.rkt does).
    (define/public (print!)
      (when tv
        (define was current-appearance)
        (unless (eq? was 'light) (set-appearance! 'light) (retheme!))
        (dynamic-wind
         void
         (lambda () (cocoa (tellv (tell (cls "NSPrintOperation") printOperationWithView: tv) runOperation)))
         (lambda () (unless (eq? was 'light) (set-appearance! was) (retheme!))))))
    (define/public (release!)
      (remove-hook! 'theme-changed retheme!)
      (remove-hook! 'setting-changed setting-moved)
      (when tv
        (hash-remove! views (cast tv _pointer _intptr))
        (cocoa
         (tellv tv setDelegate: #f)
         (tellv lm setDelegate: #f)
         (tellv scroll removeFromSuperview)
         (tellv scroll release)                   ; frees the text view
         (tellv storage release)                  ; frees the layout manager and container
         (tellv delegate release))
        (set! tv #f) (set! scroll #f) (set! storage #f) (set! delegate #f) (set! lm #f) (set! tc #f)))

    (build!)))

(define host-panel%
  (class panel%
    (init-field on-resize)
    (super-new)
    (define/override (on-size w h) (super on-size w h) (on-resize))))

(define page-margin 36.0)
(define NSNotFound #x7FFFFFFFFFFFFFFF)       ; the range location AppKit uses for "no range"

;; The parts of the ranges that lie outside the window [ws, we), in the coordinates after the edit
;; (shift moves what follows the window), sorted: a window patch is safe for the comment highlights
;; when these are the same before and after, since what is outside is not rewritten.
(define (outside-parts ranges ws we shift)
  (sort (append*
         (for/list ([r (in-list ranges)])
           (append (if (< (car r) ws) (list (cons (car r) (min (cdr r) ws))) '())
                   (if (> (cdr r) we) (list (cons (+ (max (car r) we) shift) (+ (cdr r) shift))) '()))))
        (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))                 ; half an inch of paper around the text

;; The key-event% code for an NSEvent: its character without modifiers (the unshifted one, so
;; ⇧⌘[ is [ with Shift), or a symbol for the keys that type nothing.
(define (key-code-of ev)
  (define kc (tell #:type _ushort ev keyCode))
  (case kc
    [(123) 'left] [(124) 'right] [(125) 'down] [(126) 'up] [(115) 'home] [(119) 'end]
    [(116) 'prior] [(121) 'next] [(117) 'delete] [(53) 'escape]
    [(122) 'f1] [(120) 'f2] [(99) 'f3] [(118) 'f4] [(96) 'f5] [(97) 'f6] [(98) 'f7] [(100) 'f8]
    [(101) 'f9] [(109) 'f10] [(103) 'f11] [(111) 'f12]
    [(36) #\return] [(48) #\tab] [(51) #\backspace]
    [else
     (define s (from-ns (tell ev charactersByApplyingModifiers: #:type _ulong 0)))
     (and s (= 1 (string-length s)) (char-downcase (string-ref s 0)))]))

;; ---- specs to Cocoa ------------------------------------------------------------------------

(define (dict kvs)
  (define d (tell (cls "NSMutableDictionary") dictionary))
  (let loop ([kvs kvs])
    (unless (null? kvs)
      (when (cadr kvs) (tellv d setObject: (cadr kvs) forKey: (car kvs)))
      (loop (cddr kvs))))
  d)

(define (paragraph-style spec)
  (define p (tell (tell (cls "NSMutableParagraphStyle") alloc) init))
  (when spec
    (tellv p setAlignment: #:type _long (alignment (hash-ref spec 'align)))
    (tellv p setHeadIndent: #:type _double (hash-ref spec 'head-indent))
    (tellv p setFirstLineHeadIndent: #:type _double (hash-ref spec 'first-line-indent))
    (tellv p setTailIndent: #:type _double (- (hash-ref spec 'tail-indent)))
    (tellv p setParagraphSpacingBefore: #:type _double (hash-ref spec 'before))
    (tellv p setParagraphSpacing: #:type _double (hash-ref spec 'after))
    (define line (hash-ref spec 'line))
    (when line
      (case (car line)
        [(multiple) (tellv p setLineHeightMultiple: #:type _double (cdr line))]
        [(exact) (tellv p setMinimumLineHeight: #:type _double (cdr line))
                 (tellv p setMaximumLineHeight: #:type _double (cdr line))]
        [(at-least) (tellv p setMinimumLineHeight: #:type _double (cdr line))]))
    (define tabs (hash-ref spec 'tabs))
    (when (pair? tabs)
      (define arr (tell (cls "NSMutableArray") array))
      (for ([t (in-list tabs)])
        (define align (case (cadr t) [(center) 'center] [(right decimal) 'right] [else 'left]))
        (define tab (tell (tell (cls "NSTextTab") alloc) initWithTextAlignment: #:type _long (alignment align)
                          location: #:type _double (car t) options: (tell (cls "NSDictionary") dictionary)))
        (tellv arr addObject: tab)
        (tellv tab release))
      (tellv p setTabStops: arr)))
  (tell p autorelease))

(define (run-attributes r)
  (define size (hash-ref r 'size))
  (define font (font-for (hash-ref r 'font) (if (hash-ref r 'baseline) (* size 0.66) size)
                         (hash-ref r 'bold) (hash-ref r 'italic)))
  (list A-font font
        A-caps (cond [(hash-ref r 'caps) (int-num 1)] [(hash-ref r 'small-caps) (int-num 2)] [else #f])
        A-color (hex->color (hash-ref r 'color))
        A-under (let ([u (hash-ref r 'underline)]) (and u (int-num (if (eq? u 'double) underline-double underline-single))))
        A-under-color (let ([c (hash-ref r 'underline-color)]) (and c (hex->color c)))
        A-strike (let ([s (hash-ref r 'strike)]) (and s (int-num (if (eq? s 'double) underline-double underline-single))))
        A-strike-color (let ([c (hash-ref r 'strike-color)]) (and c (hex->color c)))
        A-baseline (case (hash-ref r 'baseline) [(super) (num (* size 0.35))] [(sub) (num (* size -0.15))] [else #f])
        A-back (let ([b (hash-ref r 'background)]) (and b (hex->color b)))
        A-tooltip (let ([o (hash-ref r 'object)]) (and o (ns o)))))

;; ---- caps and small caps ------------------------------------------------------------------------
;; The storage marks a run with A-caps: 1 for caps, 2 for small caps, and a small-caps run's
;; lowercase letters already have the font at small-caps-scale (the layout takes metrics from the
;; storage's font). Glyph generation gives each lowercase letter of such a run its capital's glyph
;; from the font it has; the characters stay as they are, so copy, find and the model agree.
;; Returns how many glyphs it set, 0 to let the layout manager generate them itself.
(define A-caps (and docx-view-available? (tell (ns "RackmacCaps") retain)))
(define small-caps-scale 0.8)
(define CTFontGetGlyphsForCharacters
  (and docx-view-available?
       (get-ffi-obj "CTFontGetGlyphsForCharacters" (ffi-lib "/System/Library/Frameworks/CoreText.framework/CoreText")
                    (_fun _id _pointer _pointer _long -> _bool))))

(define (synthesize-caps! lm glyphs props idxs font gr)
  (define n (NSRange-length gr))
  (define st (tell lm textStorage))
  (define len (tell #:type _ulong st length))
  (define (char-index i) (ptr-ref idxs _ulong i))
  ;; the caps mode of each glyph, reading the attribute once per run
  (define modes (make-vector n 0))
  (let loop ([i 0] [run-end -1] [mode 0])
    (when (< i n)
      (define ci (char-index i))
      (cond
        [(>= ci len) (loop (add1 i) run-end mode)]
        [(< ci run-end) (vector-set! modes i mode) (loop (add1 i) run-end mode)]
        [else
         (define r (make-NSRange 0 0))
         (define v (tell st attribute: A-caps atIndex: #:type _ulong ci effectiveRange: #:type _pointer r))
         (define m (if v (tell #:type _long v integerValue) 0))
         (vector-set! modes i m)
         (loop (add1 i) (+ (NSRange-location r) (NSRange-length r)) m)])))
  (cond
    [(for/and ([m (in-vector modes)]) (zero? m)) 0]
    [else
     (define text (tell st string))
     (define out (malloc (* (max n 1) 2) 'raw))
     (memcpy out glyphs (* n 2))
     (define uc (malloc 2 'raw))
     (define g (malloc 2 'raw))
     (for ([i (in-range n)] #:unless (zero? (vector-ref modes i)))
       (define ci (char-index i))
       (define c (integer->char* (tell #:type _ushort text characterAtIndex: #:type _ulong ci)))
       (when (and c (char-lower-case? c) (< (char->integer (char-upcase c)) #x10000))
         (ptr-set! uc _uint16 (char->integer (char-upcase c)))
         (when (CTFontGetGlyphsForCharacters font uc g 1)
           (ptr-set! out _uint16 i (ptr-ref g _uint16)))))
     (tellv lm setGlyphs: #:type _pointer out properties: #:type _pointer props
            characterIndexes: #:type _pointer idxs font: font forGlyphRange: #:type _NSRange gr)
     (free out) (free uc) (free g)
     n]))

(define (scaled-font font k)
  (tell (cls "NSFont") fontWithDescriptor: (tell font fontDescriptor) size: #:type _double (* k (tell #:type _double font pointSize))))

;; The stretches [s, e) of lowercase letters in text between start and end.
(define (lowercase-stretches text start end)
  (let loop ([i start] [acc '()])
    (cond
      [(>= i end) (reverse acc)]
      [(char-lower-case? (string-ref text i))
       (define e (let f ([j i]) (if (and (< j end) (char-lower-case? (string-ref text j))) (f (add1 j)) j)))
       (loop e (cons (cons i e) acc))]
      [else (loop (add1 i) acc)])))

(define (integer->char* n) (and (or (< n #xD800) (> n #xDFFF)) (integer->char n)))
