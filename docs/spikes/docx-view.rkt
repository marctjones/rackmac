#lang racket/base
;; Spike rd-spike-view (docs/RICH-DOCUMENTS-DESIGN.md §7.1): an NSTextView hosted in a racket/gui
;; panel%, with a Racket model as the truth and the text storage as its projection. Write-up:
;; docs/spikes/docx-view.md.
;;
;;   racket docs/spikes/docx-view.rkt            ; all checks, window invisible (alpha 0)
;;   racket docs/spikes/docx-view.rkt --visible  ; same, window briefly visible (never frontmost)
;;   racket docs/spikes/docx-view.rkt --cycles 20
;;
;; Nothing is judged by looking: geometry comes from the layout manager, attributes from the text
;; storage, pixels from the view's own cached drawing, focus from [NSWindow firstResponder],
;; releases from a subclass whose -dealloc counts, and every edit is checked against the Racket
;; model. One PASS/FAIL line per check; exit 0 only when all pass. Two watchdogs end the run.
;;
;; The model here is a stand-in for rackmac-docx's (a paragraph of tracked segments, a table of
;; cell strings): the spike asks whether the view can follow a model, not how the model works.

(module no-front racket/base
  (require ffi/unsafe/global)
  (void (register-process-global #"Racket-GUI-no-front" #"yes")))
(require 'no-front
         racket/class racket/gui/base racket/list racket/string racket/system racket/math racket/vector
         (only-in racket/os getpid)
         ffi/unsafe ffi/unsafe/objc ffi/unsafe/atomic)

(define args (vector->list (current-command-line-arguments)))
(define visible? (member "--visible" args))
(define cycles (let ([l (member "--cycles" args)]) (if (and l (pair? (cdr l))) (string->number (cadr l)) 20)))

;; ---------------------------------------------------------------- results
(define failures 0)
(define (check name ok? [detail ""])
  (unless ok? (set! failures (add1 failures)))
  (printf "~a  ~a~a\n" (if ok? "PASS" "FAIL") name (if (equal? detail "") "" (format "  [~a]" detail)))
  (flush-output))
(define (note fmt . xs) (printf "      ~a\n" (apply format fmt xs)) (flush-output))
(define (live what) (printf "LIVE  ~a\n" what) (flush-output))

(uncaught-exception-handler
 (lambda (e) (eprintf "ERROR ~a\n" (if (exn? e) (exn-message e) e)) (exit 2)))
(void (thread (lambda () (sleep 150) (printf "FAIL  watchdog: spike did not finish in 150 s\n") (exit 3))))
(void ((get-ffi-obj "alarm" #f (_fun _uint -> _uint)) 180))

(unless (eq? (system-type 'os) 'macosx)
  (printf "SKIP  not macOS: no native .docx view\n")
  (exit 0))

;; ---------------------------------------------------------------- Cocoa basics
(define-cstruct _NSPoint ([x _double] [y _double]))
(define-cstruct _NSSize ([width _double] [height _double]))
(define-cstruct _NSRect ([origin _NSPoint] [size _NSSize]))
(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define NSNotFound (sub1 (expt 2 63)))
(define (rect x y w h) (make-NSRect (make-NSPoint x y) (make-NSSize w h)))
(define (rx r) (NSPoint-x (NSRect-origin r))) (define (ry r) (NSPoint-y (NSRect-origin r)))
(define (rw r) (NSSize-width (NSRect-size r))) (define (rh r) (NSSize-height (NSRect-size r)))
(define (rect->list r) (list (rx r) (ry r) (rw r) (rh r)))

(import-class NSAutoreleasePool NSObject NSString NSNumber NSArray NSMutableArray NSMutableDictionary NSColor NSFont
              NSFontDescriptor NSMutableParagraphStyle NSTextStorage NSLayoutManager NSTextContainer
              NSTextView NSScrollView NSMutableAttributedString NSTextTable NSTextTableBlock NSEvent
              NSApplication NSColorSpace NSThread NSFontManager)

(define (ns s) (tell NSString stringWithUTF8String: #:type _string s))
(define (from-ns o) (and o (tell #:type _string o UTF8String)))
(define (class-name o) (and o (from-ns (tell (tell o class) description))))
(define (kind-of? o cls) (and o (tell #:type _BOOL o isKindOfClass: (objc_lookUpClass cls))))
(define (num n) (tell NSNumber numberWithDouble: #:type _double (exact->inexact n)))
(define (int-num n) (tell NSNumber numberWithLong: #:type _long n))
(define (appkit name) (get-ffi-obj name #f _id))
(define (main-thread?) (tell #:type _BOOL NSThread isMainThread))
(define sel_getName (get-ffi-obj "sel_getName" #f (_fun _pointer -> _string)))

(define A-font (appkit "NSFontAttributeName"))
(define A-para (appkit "NSParagraphStyleAttributeName"))
(define A-color (appkit "NSForegroundColorAttributeName"))
(define A-strike (appkit "NSStrikethroughStyleAttributeName"))
(define A-strike-color (appkit "NSStrikethroughColorAttributeName"))
(define A-under (appkit "NSUnderlineStyleAttributeName"))
(define A-under-color (appkit "NSUnderlineColorAttributeName"))
(define A-super (appkit "NSSuperscriptAttributeName"))
(define A-back (appkit "NSBackgroundColorAttributeName"))
(define F-features (appkit "NSFontFeatureSettingsAttribute"))
(define F-type (appkit "NSFontFeatureTypeIdentifierKey"))
(define F-selector (appkit "NSFontFeatureSelectorIdentifierKey"))
(define justified 3)                      ; NSTextAlignmentJustified, the same on both ABIs
(define underline-single 1)
(define underline-double 9)

;; Autoreleased objects and Racket threads. Racket's green threads share the main OS thread with
;; racket/gui's event pump, whose root autorelease pool is "periodically destroyed and replaced"
;; (gui-lib/mred/private/wx/cocoa/README.txt): an autoreleased object used across a Racket thread
;; switch can be freed under us. This spike found it twice as an "invalid memory reference"
;; (a bitmap half read; a 5,000-paragraph projection half built). The rule racket/gui follows:
;; work with autoreleased objects in atomic mode, inside a pool of one's own, and retain what is
;; kept beyond that.
(define (call-cocoa thunk)
  (start-atomic)
  (define pool (tell (tell NSAutoreleasePool alloc) init))
  (dynamic-wind void thunk (lambda () (tellv pool release) (end-atomic))))
(define-syntax-rule (cocoa body ...) (call-cocoa (lambda () body ...)))
(define (keep o) (tell o retain))
(define (drop o) (tellv o release))

(define (dict . kvs)
  (define d (tell NSMutableDictionary dictionary))
  (let loop ([kvs kvs]) (unless (null? kvs) (tellv d setObject: (cadr kvs) forKey: (car kvs)) (loop (cddr kvs))))
  d)
(define (array . xs)
  (define a (tell NSMutableArray array))
  (for ([x xs]) (tellv a addObject: x))
  a)
(define (font name size) (or (tell NSFont fontWithName: (ns name) size: #:type _double size)
                             (tell NSFont systemFontOfSize: #:type _double size)))
(define body-font (keep (font "Times New Roman" 12.0)))
(define red (keep (tell NSColor colorWithSRGBRed: #:type _double 0.85 green: #:type _double 0.0 blue: #:type _double 0.0 alpha: #:type _double 1.0)))
(define blue (keep (tell NSColor colorWithSRGBRed: #:type _double 0.0 green: #:type _double 0.2 blue: #:type _double 0.9 alpha: #:type _double 1.0)))
(define black (tell NSColor blackColor))

(define (para-style #:align [align 0] #:multiple [mult 1.0] #:before [before 0.0] #:after [after 0.0] #:blocks [blocks #f])
  (define p (tell (tell NSMutableParagraphStyle alloc) init))
  (tellv p setAlignment: #:type _long align)
  (tellv p setLineHeightMultiple: #:type _double mult)
  (tellv p setParagraphSpacingBefore: #:type _double before)
  (tellv p setParagraphSpacing: #:type _double after)
  (when blocks (tellv p setTextBlocks: blocks))
  (tell p autorelease))
(define (astring text attrs) (tell (tell (tell NSMutableAttributedString alloc) initWithString: (ns text) attributes: attrs) autorelease))
(define (append-astring! dst a) (tellv dst appendAttributedString: a))
(define (storage-string st) (from-ns (tell st string)))
(define (attr st name i) (tell st attribute: name atIndex: #:type _ulong i effectiveRange: #f))
(define (attr-int st name i) (let ([v (attr st name i)]) (if v (tell #:type _long v integerValue) 0)))

(define (wait-until pred [timeout 3.0])
  (define end (+ (current-inexact-milliseconds) (* 1000 timeout)))
  (let loop () (cond [(pred) #t] [(> (current-inexact-milliseconds) end) #f] [else (sleep/yield 0.02) (loop)])))
(define (ms thunk) (define t0 (current-inexact-milliseconds)) (thunk) (- (current-inexact-milliseconds) t0))
(define (run-now thunk) (thunk))

;; ---------------------------------------------------------------- the view classes
;; Each text view gets a handler, a hash of procedures the delegate and subclass call:
;; 'change (range string -> boolean), 'command (selector-name -> boolean), 'commit (string ->
;; void), 'key-equivalent (event -> boolean).
(define handlers (make-hash))            ; text view pointer address -> handler hash
(define (handler-of tv) (hash-ref handlers (cast tv _pointer _intptr) #f))
(define (handler-call tv key . xs)
  (define h (handler-of tv))
  (define f (and h (hash-ref h key #f)))
  (and f (cocoa (apply f xs))))
(define marking (box #f))                 ; inside setMarkedText: -- let the text system edit
(define committing (box #f))              ; inside a commit of marked text -- likewise
(define callback-threads '())

(define-objc-class RackmacDocxDelegate NSObject
  #:protocols ((objc_getProtocol "NSTextViewDelegate"))
  []
  (-a #:async-apply run-now _BOOL (textView: [_id tv] shouldChangeTextInRange: [_NSRange r] replacementString: [_id s])
      (set! callback-threads (cons (main-thread?) callback-threads))
      (cond
        [(or (unbox marking) (unbox committing)) #t]
        [else (let ([v (handler-call tv 'change (NSRange-location r) (NSRange-length r) (if s (from-ns s) ""))])
                (if (eq? v 'allow) #t #f))]))
  (-a #:async-apply run-now _BOOL (textView: [_id tv] doCommandBySelector: [_SEL sel])
      (set! callback-threads (cons (main-thread?) callback-threads))
      (and (handler-call tv 'command (sel_getName sel)) #t)))

(define tv-deallocs 0)
(define-objc-class RackmacTextView NSTextView
  []
  (-a #:async-apply run-now _void (dealloc) (set! tv-deallocs (add1 tv-deallocs)))
  (-a #:async-apply run-now _void (setMarkedText: [_id s] selectedRange: [_NSRange sel] replacementRange: [_NSRange rep])
      (set-box! marking #t)
      (super-tell setMarkedText: s selectedRange: #:type _NSRange sel replacementRange: #:type _NSRange rep)
      (set-box! marking #f))
  (-a #:async-apply run-now _void (insertText: [_id s] replacementRange: [_NSRange rep])
      (define composing? (tell #:type _BOOL self hasMarkedText))
      (define start (and composing? (NSRange-location (tell #:type _NSRange self markedRange))))
      (when composing? (set-box! committing #t))
      (super-tell insertText: s replacementRange: #:type _NSRange rep)
      (when composing?
        (set-box! committing #f)
        (handler-call self 'commit start (from-ns (if (kind-of? s "NSAttributedString") (tell s string) s)))))
  ;; Command keys: in the app, the menu bar takes its shortcuts first (NSApp's key-equivalent
  ;; pass); one that reaches the view arrives as a keyDown: and goes to the Racket side here.
  (-a #:async-apply run-now _void (keyDown: [_id ev])
      (define cmd? (positive? (bitwise-and (tell #:type _uint64 ev modifierFlags) (arithmetic-shift 1 20))))
      (unless (and cmd? (handler-call self 'key-equivalent ev))
        (super-tell #:type _void keyDown: ev)))
  (-a #:async-apply run-now _BOOL (performKeyEquivalent: [_id ev])
      (or (and (handler-call self 'key-equivalent ev) #t)
          (super-tell #:type _BOOL performKeyEquivalent: ev))))

;; ---------------------------------------------------------------- the pane
;; Frame: an editor-canvas% (text%) on the left, a panel% on the right whose client NSView hosts
;; an NSScrollView with a RackmacTextView over an explicit TextKit 1 stack (NSTextTable needs
;; TextKit 1, so the spike measures that configuration).
(define (open-pane #:width [width 1000] #:height [height 700])
  (define frame (new frame% [label "docx view spike"] [width width] [height height]))
  (define win (send frame get-handle))
  (unless visible?
    (tellv win setAlphaValue: #:type _double 0.0)
    (tellv win setIgnoresMouseEvents: #:type _BOOL #t))
  (define split (new horizontal-panel% [parent frame]))
  (define text (new text%))
  (define editor (new editor-canvas% [parent split] [editor text] [min-width 250] [stretchable-width #f]))
  (define host (new panel% [parent split]))
  (send frame show #t)
  (define host-view (send host get-client-handle))
  (define bounds (tell #:type _NSRect host-view bounds))
  (define storage (tell (tell NSTextStorage alloc) init))
  (define lm (tell (tell NSLayoutManager alloc) init))
  (tellv storage addLayoutManager: lm)
  (tellv lm release)
  (define tc (tell (tell NSTextContainer alloc) initWithSize: #:type _NSSize (make-NSSize (rw bounds) 1e7)))
  (tellv tc setWidthTracksTextView: #:type _BOOL #t)
  (tellv tc setLineFragmentPadding: #:type _double 0.0)
  (tellv lm addTextContainer: tc)
  (tellv tc release)
  (define scroll (tell (tell NSScrollView alloc) initWithFrame: #:type _NSRect bounds))
  (tellv scroll setHasVerticalScroller: #:type _BOOL #t)
  (tellv scroll setAutoresizingMask: #:type _uint64 18)
  (define tv (tell (tell RackmacTextView alloc) initWithFrame: #:type _NSRect (rect 0.0 0.0 (rw bounds) (rh bounds)) textContainer: tc))
  (tellv tv setVerticallyResizable: #:type _BOOL #t)
  (tellv tv setHorizontallyResizable: #:type _BOOL #f)
  (tellv tv setAutoresizingMask: #:type _uint64 2)
  (tellv tv setMaxSize: #:type _NSSize (make-NSSize 1e7 1e7))
  (tellv tv setTextContainerInset: #:type _NSSize (make-NSSize 0.0 0.0))
  (tellv tv setAllowsUndo: #:type _BOOL #f)
  (tellv tv setRichText: #:type _BOOL #t)
  (tellv tv setAutomaticQuoteSubstitutionEnabled: #:type _BOOL #f)
  (tellv tv setAutomaticSpellingCorrectionEnabled: #:type _BOOL #f)
  (define delegate (tell (tell RackmacDocxDelegate alloc) init))
  (tellv tv setDelegate: delegate)
  (tellv scroll setDocumentView: tv)
  (tellv tv release)                       ; the scroll view holds it now
  (tellv host-view addSubview: scroll)
  (define (close!)
    (hash-remove! handlers (cast tv _pointer _intptr))
    (send frame show #f)
    (tellv tv setDelegate: #f)
    (tellv scroll removeFromSuperview)
    (tellv scroll release)
    (tellv storage release)
    (tellv delegate release))
  (hash 'frame frame 'win win 'editor editor 'text text 'host host 'host-view host-view
        'scroll scroll 'tv tv 'storage storage 'lm lm 'tc tc 'close! close!))

(define (set-handler! p h) (hash-set! handlers (cast (hash-ref p 'tv) _pointer _intptr) h))
;; Both take ownership of `a`, a projection made with alloc/init, and release it.
(define (set-storage! p a) (cocoa (set-storage!* p a)))
(define (set-storage!* p a)
  (define st (hash-ref p 'storage))
  (tellv st beginEditing)
  (tellv st setAttributedString: a)
  (tellv st endEditing)
  (drop a))
(define (replace-range! p loc len a) (cocoa (replace-range!* p loc len a)))
(define (replace-range!* p loc len a)
  (define st (hash-ref p 'storage))
  (tellv st beginEditing)
  (tellv st replaceCharactersInRange: #:type _NSRange (make-NSRange loc len) withAttributedString: a)
  (tellv st endEditing)
  (drop a))
(define (select! p loc [len 0]) (tellv (hash-ref p 'tv) setSelectedRange: #:type _NSRange (make-NSRange loc len)))
(define (selection p) (let ([r (tell #:type _NSRange (hash-ref p 'tv) selectedRange)]) (list (NSRange-location r) (NSRange-length r))))
(define (layout! p) (cocoa (tellv (hash-ref p 'lm) ensureLayoutForTextContainer: (hash-ref p 'tc))))

;; Line fragments of a character range: (list fragment-rect used-rect) per line.
(define (line-fragments p loc len) (cocoa (line-fragments* p loc len)))
(define (line-fragments* p loc len)
  (define lm (hash-ref p 'lm))
  (define g (tell #:type _NSRange lm glyphRangeForCharacterRange: #:type _NSRange (make-NSRange loc len) actualCharacterRange: #f))
  (define eff (malloc _NSRange))
  (let loop ([i (NSRange-location g)] [acc '()])
    (cond
      [(>= i (+ (NSRange-location g) (NSRange-length g))) (reverse acc)]
      [else
       (define frag (tell #:type _NSRect lm lineFragmentRectForGlyphAtIndex: #:type _ulong i effectiveRange: #:type _pointer eff))
       (define used (tell #:type _NSRect lm lineFragmentUsedRectForGlyphAtIndex: #:type _ulong i effectiveRange: #f))
       (define r (ptr-ref eff _NSRange))
       (loop (+ (NSRange-location r) (max 1 (NSRange-length r))) (cons (list frag used) acc))])))
(define (glyph-rect p loc len) (cocoa (glyph-rect* p loc len)))
(define (glyph-rect* p loc len)
  (define lm (hash-ref p 'lm))
  (define g (tell #:type _NSRange lm glyphRangeForCharacterRange: #:type _NSRange (make-NSRange loc len) actualCharacterRange: #f))
  (tell #:type _NSRect lm boundingRectForGlyphRange: #:type _NSRange g inTextContainer: (hash-ref p 'tc)))

;; The view's own drawing of a rect, as pixels: a procedure (x y) -> (list r g b) in view points,
;; and the scale. Read straight from the bitmap's bytes (8 bits per sample, RGB first), which is
;; enough to tell red from blue from black on white.
(define (view-pixels p r) (cocoa (view-pixels* p r)))
(define (view-pixels* p r)
  (define tv (hash-ref p 'tv))
  (define rep (keep (tell tv bitmapImageRepForCachingDisplayInRect: #:type _NSRect r)))
  (tellv tv cacheDisplayInRect: #:type _NSRect r toBitmapImageRep: rep)
  (define wide (tell #:type _long rep pixelsWide))
  (define high (tell #:type _long rep pixelsHigh))
  (define row-bytes (tell #:type _long rep bytesPerRow))
  (define spp (tell #:type _long rep samplesPerPixel))
  (define bps (tell #:type _long rep bitsPerSample))
  (define data (tell #:type _pointer rep bitmapData))
  (define scale (/ wide (max 1.0 (rw r))))
  (note "cached drawing: ~ax~a px, ~a samples of ~a bits, ~a bytes per row" wide high spp bps row-bytes)
  (values (lambda (x y)
            (define px (exact-round (* scale (- x (rx r)))))
            (define py (exact-round (* scale (- y (ry r)))))
            (if (and data (= bps 8) (< -1 px wide) (< -1 py high))
                (for/list ([k (in-range 3)]) (ptr-ref data _uint8 (+ (* py row-bytes) (* px spp) k)))
                '(255 255 255)))
          scale
          (lambda () (drop rep))))

(define (type! tv text)
  (cocoa (tellv tv insertText: (ns text) replacementRange: #:type _NSRange (make-NSRange NSNotFound 0))))
(define (key-event win chars code #:command? [cmd? #f])
  (tell NSEvent keyEventWithType: #:type _uint64 10 location: #:type _NSPoint (make-NSPoint 0.0 0.0)
        modifierFlags: #:type _uint64 (if cmd? (arithmetic-shift 1 20) 0) timestamp: #:type _double 0.0
        windowNumber: #:type _long (tell #:type _long win windowNumber) context: #f
        characters: (ns chars) charactersIgnoringModifiers: (ns chars)
        isARepeat: #:type _BOOL #f keyCode: #:type _uint16 code))

;; ================================================================ (1) hosting and focus
(define app (tell NSApplication sharedApplication))
(define p (open-pane))
(define tv (hash-ref p 'tv))
(define win (hash-ref p 'win))
(sleep/yield 0.2)
(define (fits?) (equal? (map round (rect->list (tell #:type _NSRect (hash-ref p 'scroll) frame)))
                        (map round (rect->list (tell #:type _NSRect (hash-ref p 'host-view) bounds)))))
(check "(1) the text view sits in the panel's own NSView" (and (kind-of? (hash-ref p 'host-view) "NSView") (fits?))
       (format "host ~a, scroll view ~a" (class-name (hash-ref p 'host-view)) (rect->list (tell #:type _NSRect (hash-ref p 'scroll) frame))))
(define w0 (rw (tell #:type _NSRect (hash-ref p 'scroll) frame)))
(send (hash-ref p 'frame) resize 1200 800)
(sleep/yield 0.3)
(define w1 (rw (tell #:type _NSRect (hash-ref p 'scroll) frame)))
(check "(1) it follows a window resize" (and (fits?) (> w1 w0)) (format "width ~a -> ~a" w0 w1))
(send (hash-ref p 'editor) min-width 500)
(sleep/yield 0.3)
(define w2 (rw (tell #:type _NSRect (hash-ref p 'scroll) frame)))
(check "(1) it follows a split resize, and the text container follows the view" (and (fits?) (< w2 w1)
                                                                                     (< (abs (- (NSSize-width (tell #:type _NSSize (hash-ref p 'tc) size)) (rw (tell #:type _NSRect tv frame)))) 1.0))
       (format "width ~a -> ~a; container ~a" w1 w2 (NSSize-width (tell #:type _NSSize (hash-ref p 'tc) size))))
(define (responder-in? view) (let ([r (tell win firstResponder)]) (and (kind-of? r "NSView") (tell #:type _BOOL r isDescendantOf: view))))
(send (hash-ref p 'editor) focus)
(sleep/yield 0.1)
(tellv win makeFirstResponder: tv)
(check "(1) focus moves into the text view" (eq? (cast (tell win firstResponder) _pointer _intptr) (cast tv _pointer _intptr)))
(send (hash-ref p 'editor) focus)
(sleep/yield 0.1)
(check "(1) (send editor focus) takes it back" (responder-in? (send (hash-ref p 'editor) get-handle))
       (class-name (tell win firstResponder)))

;; ================================================================ (2) justify, line spacing
(define long-sentence "The Receiving Party shall hold the Confidential Information in strict confidence and shall not disclose it to any third party without the prior written consent of the Disclosing Party, except as this Agreement permits. ")
(define p1 (string-append (string-append* (make-list 2 long-sentence)) "\n"))
(define p2 (string-append (string-append* (make-list 2 long-sentence)) "\n"))
(define p3 (string-append (string-append* (make-list 3 long-sentence)) "\n"))
(define doc2 (tell (tell NSMutableAttributedString alloc) init))
(cocoa
 (append-astring! doc2 (astring p1 (dict A-font body-font A-para (para-style #:align justified #:multiple 1.0))))
 (append-astring! doc2 (astring p2 (dict A-font body-font A-para (para-style #:align justified #:multiple 2.0))))
 (append-astring! doc2 (astring p3 (dict A-font body-font A-para (para-style #:align 0 #:multiple 1.5 #:before 12.0 #:after 6.0)))))
(set-storage! p doc2)
(layout! p)
(define width (NSSize-width (tell #:type _NSSize (hash-ref p 'tc) size)))
(define L1 (line-fragments p 0 (string-length p1)))
(define L2 (line-fragments p (string-length p1) (string-length p2)))
(define L3 (line-fragments p (+ (string-length p1) (string-length p2)) (string-length p3)))
(define (used-right l) (+ (rx (cadr l)) (rw (cadr l))))
(define (justified-ok? ls) (and (> (length ls) 1) (for/and ([l (drop-right ls 1)]) (< (abs (- (used-right l) width)) 0.5))))
(check "(2) every line of a justified paragraph but the last ends at the container width"
       (and (justified-ok? L1) (justified-ok? L2))
       (format "width ~a; right edges ~a" (exact-round width) (map (lambda (l) (/ (round (* 10 (used-right l))) 10.0)) (append L1 L2))))
(check "(2) ... and the last line does not" (and (< (used-right (last L1)) (- width 1.0)) (< (used-right (last L2)) (- width 1.0))))
(define (median xs) (let ([s (sort xs <)]) (list-ref s (quotient (length s) 2))))
(define h1 (median (map (lambda (l) (rh (car l))) L1)))
(define h2 (median (map (lambda (l) (rh (car l))) L2)))
(define h3 (median (map (lambda (l) (rh (car l))) (drop-right (cdr L3) 1))))
(check "(2) line heights follow each paragraph's own spacing: double is 2x, 1.5 lines is 1.5x"
       (and (< (abs (- (/ h2 h1) 2.0)) 0.1) (< (abs (- (/ h3 h1) 1.5)) 0.1))
       (format "single ~a, double ~a, 1.5 ~a" h1 h2 h3))
(define first3 (car L3)) (define last3 (last L3))
(check "(2) 12 pt before and 6 pt after the third paragraph"
       (and (< (abs (- (- (rh (car first3)) h3) 12.0)) 1.0) (< (abs (- (- (rh (car last3)) h3) 6.0)) 1.0))
       (format "first line ~a, last line ~a, typical ~a" (rh (car first3)) (rh (car last3)) h3))

;; ================================================================ (3) colored strike, double underline
(define doc3 (tell (tell NSMutableAttributedString alloc) init))
(cocoa
 (define plain3 (dict A-font (font "Times New Roman" 24.0) A-color black))
 (append-astring! doc3 (astring "Keep " plain3))
 (append-astring! doc3 (astring "deleted" (dict A-font (font "Times New Roman" 24.0) A-color red A-strike (int-num 1) A-strike-color red)))
 (append-astring! doc3 (astring " and " plain3))
 (append-astring! doc3 (astring "inserted" (dict A-font (font "Times New Roman" 24.0) A-color blue A-under (int-num underline-double) A-under-color blue)))
 (append-astring! doc3 (astring "\n" plain3)))
(set-storage! p doc3)
(layout! p)
(define st (hash-ref p 'storage))
(check "(3) strikethrough and its color read back from the storage"
       (and (= (attr-int st A-strike 6) 1) (tell #:type _BOOL (attr st A-strike-color 6) isEqual: red)))
(check "(3) double underline and its color read back" (and (= (attr-int st A-under 18) underline-double) (tell #:type _BOOL (attr st A-under-color 18) isEqual: blue)))
(define del-rect (glyph-rect p 5 7))
(define ins-rect (glyph-rect p 17 8))
(define-values (px3 scale3 release3) (view-pixels p (rect 0.0 0.0 (+ (rx ins-rect) (rw ins-rect) 4) (+ (ry ins-rect) (rh ins-rect) 8))))
(define (reddish? c) (and (> (car c) 150) (< (cadr c) 90) (< (caddr c) 90)))
(define (bluish? c) (and (> (caddr c) 150) (< (car c) 90)))
;; The strike line crosses the word's middle third; look for a red run along one row there.
(define strike-rows
  (for/list ([y (in-range (ry del-rect) (+ (ry del-rect) (rh del-rect)) (/ 1.0 scale3))]
             #:when (>= (for/sum ([x (in-range (+ (rx del-rect) 2) (- (+ (rx del-rect) (rw del-rect)) 2) 1.0)]) (if (reddish? (px3 x y)) 1 0))
                        (* 0.9 (- (rw del-rect) 4))))
    y))
(check "(3) pixels: a red line runs across the deleted word" (pair? strike-rows) (format "~a full red rows (scale ~a)" (length strike-rows) scale3))
;; Below the inserted word's baseline: two separate blue rows.
(define under-rows
  (for/list ([y (in-range (+ (ry ins-rect) (* 0.6 (rh ins-rect))) (+ (ry ins-rect) (rh ins-rect) 6) (/ 1.0 scale3))]
             #:when (>= (for/sum ([x (in-range (+ (rx ins-rect) 2) (- (+ (rx ins-rect) (rw ins-rect)) 2) 1.0)]) (if (bluish? (px3 x y)) 1 0))
                        (* 0.9 (- (rw ins-rect) 4))))
    y))
(define (bands ys) (let loop ([ys ys] [prev #f] [n 0]) (cond [(null? ys) n] [(and prev (< (- (car ys) prev) (/ 1.5 scale3))) (loop (cdr ys) (car ys) n)] [else (loop (cdr ys) (car ys) (add1 n))])))
(release3)
(check "(3) pixels: two separate blue lines under the inserted word" (= (bands under-rows) 2)
       (format "full blue rows at ~a" (map (lambda (y) (/ (round (* 10 y)) 10.0)) under-rows)))

;; ================================================================ (4) small caps
(define (small-caps-font name size)
  (define base (font name size))
  (define desc (tell (tell base fontDescriptor) fontDescriptorByAddingAttributes:
                     (dict F-features (array (dict F-type (int-num 37) F-selector (int-num 1))))))  ; kLowerCaseType, kLowerCaseSmallCapsSelector
  (tell NSFont fontWithDescriptor: desc size: #:type _double size))
(define (text-width s f) (NSSize-width (tell #:type _NSSize (astring s (dict A-font f)) size)))
(define (small-caps-report name) (cocoa (small-caps-report* name)))
(define (small-caps-report* name)
  (define f (font name 24.0))
  (define sc (small-caps-font name 24.0))
  (list (text-width "confidential" f) (text-width "confidential" sc) (text-width "CONFIDENTIAL" f)))
(define sc-results (for/list ([n '("Hoefler Text" "Baskerville" "Times New Roman" ".AppleSystemUIFont" "Courier")]) (cons n (small-caps-report n))))
(define (true-small-caps? r) (match-small (cdr r)))
(define (match-small ws) (let ([lower (car ws)] [sc (cadr ws)] [upper (caddr ws)]) (and (> (abs (- sc lower)) 1.0) (> (abs (- sc upper)) 1.0))))
(for ([r sc-results]) (note "small caps ~a: lowercase ~a, small caps ~a, capitals ~a -> ~a" (car r)
                            (exact-round (cadr r)) (exact-round (caddr r)) (exact-round (cadddr r))
                            (if (match-small (cdr r)) "true small caps" "no change (font lacks them)")))
(check "(4) the font feature gives true small caps (wider than lowercase, narrower than capitals)"
       (for/or ([r sc-results]) (match-small (cdr r)))
       (string-join (for/list ([r sc-results] #:when (match-small (cdr r))) (car r)) ", "))

;; ================================================================ (5) a 3x3 editable table
;; The model: rows of cell strings. The projection: one paragraph per cell, each with its
;; NSTextTableBlock; the map from storage offset to (row, col, offset) is rebuilt per projection.
(define table-model (box (vector (vector "Party" "Role" "Notice") (vector "Acme" "Buyer" "90 days") (vector "Beta" "Seller" "60 days"))))
(define cell-spans (box '()))             ; (list row col start len) per cell paragraph
(define (project-table) (cocoa (project-table*)))
(define (project-table*)
  (define rows (unbox table-model))
  (define table (tell (tell NSTextTable alloc) init))
  (tellv table setNumberOfColumns: #:type _ulong 3)
  (define out (tell (tell NSMutableAttributedString alloc) init))   ; owned: callers release it
  (define spans '())
  (for* ([(row r) (in-parallel (in-vector rows) (in-naturals))] [(text c) (in-parallel (in-vector row) (in-naturals))])
    (define block (tell (tell (tell NSTextTableBlock alloc) initWithTable: table startingRow: #:type _long r rowSpan: #:type _long 1
                              startingColumn: #:type _long c columnSpan: #:type _long 1) autorelease))
    (tellv block setWidth: #:type _double 0.5 type: #:type _long 0 forLayer: #:type _long 0)   ; absolute, border
    (tellv block setBorderColor: black)
    (define start (tell #:type _ulong out length))
    (append-astring! out (astring (string-append text "\n") (dict A-font body-font A-para (para-style #:blocks (array block)))))
    (set! spans (cons (list r c start (string-length text)) spans)))
  (set-box! cell-spans (reverse spans))
  (drop table)
  out)
(define (cell-at loc)
  (for/first ([s (unbox cell-spans)] #:when (<= (caddr s) loc (+ (caddr s) (cadddr s)))) s))
(define (table-handler p)
  (hash 'change (lambda (loc len text)
                  (define c (cell-at loc))
                  (cond
                    [(and c (<= (+ loc len) (+ (caddr c) (cadddr c))) (not (regexp-match? #rx"\n" text)))
                     (define rows (unbox table-model))
                     (define old (vector-ref (vector-ref rows (car c)) (cadr c)))
                     (define off (- loc (caddr c)))
                     (define new (string-append (substring old 0 off) text (substring old (+ off len))))
                     (vector-set! (vector-ref rows (car c)) (cadr c) new)
                     (set-storage! p (project-table))
                     (select! p (+ (caddr (cell-at* (car c) (cadr c))) off (string-length text)))
                     #f]
                    [else #f]))
        'command (lambda (sel)
                   (cond
                     [(equal? sel "insertTab:")
                      (define c (cell-at (car (selection p))))
                      (define spans (unbox cell-spans))
                      (define next (and c (let ([i (index-of spans c)]) (and i (< (add1 i) (length spans)) (list-ref spans (add1 i))))))
                      (when next (select! p (+ (caddr next) (cadddr next))))
                      #t]
                     [else #f]))))
(define (cell-at* r c) (for/first ([s (unbox cell-spans)] #:when (and (= (car s) r) (= (cadr s) c))) s))
(set-handler! p (table-handler p))
(set-storage! p (project-table))
(layout! p)
(check "(5) the table projects nine cell paragraphs, each in its own block"
       (and (= (length (unbox cell-spans)) 9)
            (let ([ps (attr st A-para (caddr (cell-at* 1 1)))]) (and ps (= (tell #:type _ulong (tell ps textBlocks) count) 1)))))
(define r11 (glyph-rect p (caddr (cell-at* 1 1)) 3))
(define r10 (glyph-rect p (caddr (cell-at* 1 0)) 3))
(define r01 (glyph-rect p (caddr (cell-at* 0 1)) 3))
(check "(5) cells lay out as a grid (middle cell right of its row's first, below its column's first)"
       (and (> (rx r11) (+ (rx r10) 10)) (> (ry r11) (+ (ry r01) 5)))
       (format "(1,0) at ~a, (0,1) at ~a, (1,1) at ~a" (rect->list r10) (rect->list r01) (rect->list r11)))
(tellv win makeFirstResponder: tv)
(select! p (+ (caddr (cell-at* 1 1)) (cadddr (cell-at* 1 1))))
(type! tv " Purchaser")
(check "(5) typing in the middle cell lands in that cell of the model, and the storage shows it"
       (and (equal? (vector-ref (vector-ref (unbox table-model) 1) 1) "Buyer Purchaser")
            (string-contains? (storage-string st) "Buyer Purchaser\n"))
       (format "model ~s" (vector-ref (vector-ref (unbox table-model) 1) 1)))
(cocoa (tellv win sendEvent: (key-event win "\t" 48)))
(check "(5) Tab, as a key event, moves to the end of the next cell" (= (car (selection p)) (+ (caddr (cell-at* 1 2)) (cadddr (cell-at* 1 2))))
       (format "selection ~a, next cell ~a" (selection p) (cell-at* 1 2)))
(set-box! table-model (vector-append (unbox table-model) (vector (vector "Gamma" "Agent" "30 days"))))
(set-storage! p (project-table))
(layout! p)
(check "(5) a row added by the core is projected" (and (= (length (unbox cell-spans)) 12) (string-contains? (storage-string st) "Gamma\nAgent\n30 days\n")))

;; ================================================================ (6)-(8) track mode, undo, IME
;; The model: one paragraph of segments (status . text), status 'orig, 'ins or 'del. The
;; projection shows deletions struck in red and insertions double-underlined in blue. The
;; storage index of a character equals its index in the concatenated segments.
(define track (box (list (cons 'orig "The Company shall pay the fee within thirty days."))))
(define undo-log '())                    ; previous models, newest first
(define typing-run #f)                    ; the storage offset where the current typing burst ends
(define (seg-attrs status)
  (case status
    [(ins) (dict A-font body-font A-color blue A-under (int-num underline-double) A-under-color blue)]
    [(del) (dict A-font body-font A-color red A-strike (int-num 1) A-strike-color red)]
    [else (dict A-font body-font A-color black)]))
(define (project-track) (cocoa (project-track*)))
(define (project-track*)
  (define out (tell (tell NSMutableAttributedString alloc) init))   ; owned: callers release it
  (for ([s (unbox track)] #:unless (string=? (cdr s) "")) (append-astring! out (astring (cdr s) (seg-attrs (car s)))))
  (append-astring! out (astring "\n" (seg-attrs 'orig)))
  out)
(define (model-text) (string-append* (map cdr (unbox track))))
(define (normalize segs)                  ; merge neighbours with one status, drop empties
  (let loop ([ss segs] [acc '()])
    (cond [(null? ss) (reverse acc)]
          [(string=? (cdr (car ss)) "") (loop (cdr ss) acc)]
          [(and (pair? acc) (eq? (car (car acc)) (car (car ss)))) (loop (cdr ss) (cons (cons (car (car acc)) (string-append (cdr (car acc)) (cdr (car ss)))) (cdr acc)))]
          [else (loop (cdr ss) (cons (car ss) acc))])))
;; Split the segments at offset o: (values before after).
(define (split-at* segs o)
  (let loop ([ss segs] [o o] [before '()])
    (cond [(null? ss) (values (reverse before) '())]
          [(<= o (string-length (cdr (car ss))))
           (define s (car ss))
           (values (reverse (if (zero? o) before (cons (cons (car s) (substring (cdr s) 0 o)) before)))
                   (if (= o (string-length (cdr s))) (cdr ss) (cons (cons (car s) (substring (cdr s) o)) (cdr ss))))]
          [else (loop (cdr ss) (- o (string-length (cdr (car ss)))) (cons (car ss) before))])))
(define (model-insert! o text)
  ;; Rule 7: no typing inside deleted text -- move past it.
  (define-values (b a) (split-at* (unbox track) o))
  (define-values (b2 a2) (let loop ([b b] [a a]) (if (and (pair? a) (eq? (car (car a)) 'del)) (loop (append b (list (car a))) (cdr a)) (values b a))))
  (set-box! track (normalize (append b2 (list (cons 'ins text)) a2)))
  (+ (string-length (string-append* (map cdr b2))) (string-length text)))
(define (model-delete! o len)
  ;; Rules 2-3: original text becomes deleted; one's own insertion goes outright.
  (define-values (b rest) (split-at* (unbox track) o))
  (define-values (mid a) (split-at* rest len))
  (set-box! track (normalize (append b (for/list ([s mid] #:unless (eq? (car s) 'ins)) (cons 'del (cdr s))) a)))
  o)
(define (reproject! p caret)
  (define st (hash-ref p 'storage))
  (replace-range! p 0 (tell #:type _ulong st length) (project-track))
  (select! p caret))
(define (track-handler p)
  (hash 'change (lambda (loc len text)
                  (define typing? (and (= len 0) (= (string-length text) 1) (eqv? typing-run loc)))
                  (unless typing? (set! undo-log (cons (unbox track) undo-log)))
                  (define caret
                    (cond
                      [(and (= len 0) (string=? text "")) loc]
                      [else (let ([c (if (> len 0) (model-delete! loc len) loc)])
                              (if (string=? text "") c (model-insert! c text)))]))
                  (set! typing-run (and (= len 0) (= (string-length text) 1) caret))
                  (reproject! p caret)
                  #f)
        'commit (lambda (start text)
                  ;; The text system put the composed text in the storage; the model takes it as one insert.
                  (set! undo-log (cons (unbox track) undo-log))
                  (define caret (model-insert! start text))
                  (set! typing-run #f)
                  (reproject! p caret))
        'key-equivalent (lambda (ev)
                          (cond
                            [(and (equal? (from-ns (tell ev charactersIgnoringModifiers)) "z")
                                  (positive? (bitwise-and (tell #:type _uint64 ev modifierFlags) (arithmetic-shift 1 20))))
                             (when (pair? undo-log) (set-box! track (car undo-log)) (set! undo-log (cdr undo-log)))
                             (set! typing-run #f)
                             (reproject! p (min (car (selection p)) (string-length (model-text))))
                             #t]
                            [else #f]))))
(set-handler! p (track-handler p))
(reproject! p 0)
(define stored-before (storage-string st))
(define (status-at i) (let loop ([ss (unbox track)] [i i]) (cond [(null? ss) #f] [(< i (string-length (cdr (car ss)))) (car (car ss))] [else (loop (cdr ss) (- i (string-length (cdr (car ss)))))])))
(select! p 22)                            ; after "pay "
(tellv win makeFirstResponder: tv)
(for ([c '("a" "l" "l" " ")]) (type! tv c))
(check "(6) typing goes through the model: one insertion holds the four characters"
       (equal? (filter (lambda (s) (eq? (car s) 'ins)) (unbox track)) '((ins . "all ")))
       (format "model ~s" (unbox track)))
(check "(6) the storage is the projection: same text, the insertion double-underlined in blue"
       (and (equal? (storage-string st) (string-append (model-text) "\n")) (= (attr-int st A-under 23) underline-double)))
(define fee (car (regexp-match-positions #rx"fee" (model-text))))
(define len-before (tell #:type _ulong st length))
(select! p (car fee) 3)
(tellv tv deleteBackward: #f)
(check "(6) deleting original text marks it deleted: still there, struck through, same length"
       (and (eq? (status-at (car fee)) 'del) (= (tell #:type _ulong st length) len-before) (= (attr-int st A-strike (car fee)) 1)
            (string-contains? (storage-string st) "fee"))
       (format "model ~s" (unbox track)))
(select! p 25 0)                          ; inside the insertion "all ", after "al"
(tellv tv deleteBackward: #f)
(check "(6) deleting one's own insertion removes it outright" (member '(ins . "al ") (unbox track)) (format "model ~s" (unbox track)))
;; (7) one ⌘Z per action, as a key event through the window
(define (cmd-z!) (cocoa (tellv win sendEvent: (key-event win "z" 6 #:command? #t))))
(define m-before-undo (unbox track))
(cmd-z!)
(check "(7) ⌘Z undoes the last action (the backspace) in one step" (member '(ins . "all ") (unbox track)) (format "model ~s" (unbox track)))
(cmd-z!)
(check "(7) ⌘Z again undoes the tracked deletion" (not (memq 'del (map car (unbox track)))))
(cmd-z!)
(check "(7) ⌘Z again undoes the whole typed word, and the storage is as it started"
       (and (equal? (unbox track) '((orig . "The Company shall pay the fee within thirty days."))) (equal? (storage-string st) stored-before)))
(select! p 4)
(type! tv "pasted words ")
(cmd-z!)
(check "(7) a paste is one step too" (equal? (unbox track) '((orig . "The Company shall pay the fee within thirty days."))))
(check "(7) NSTextView's own undo is off" (not (tell #:type _BOOL tv allowsUndo)))
;; (8) marked text: composing lives in the storage only; the commit is one model insert.
(select! p 4)
(define model-before-ime (unbox track))
(cocoa (tellv tv setMarkedText: (ns "k") selectedRange: #:type _NSRange (make-NSRange 1 0) replacementRange: #:type _NSRange (make-NSRange NSNotFound 0)))
(define composing-1 (and (tell #:type _BOOL tv hasMarkedText) (string-contains? (storage-string st) "The kCompany")))
(define ka (string (integer->char #x304B)))   ; ka
(define kan (string (integer->char #x6F22)))  ; kan (Han character)
(cocoa (tellv tv setMarkedText: (ns ka) selectedRange: #:type _NSRange (make-NSRange 1 0) replacementRange: #:type _NSRange (make-NSRange NSNotFound 0)))
(define composing-2 (string-contains? (storage-string st) (string-append "The " ka "Company")))
(check "(8) marked text is shown while composing, and the model is untouched"
       (and composing-1 composing-2 (eq? (unbox track) model-before-ime)))
(type! tv kan)
(check "(8) the commit is one insertion in the model, and composing has ended"
       (and (member (cons 'ins kan) (unbox track)) (not (tell #:type _BOOL tv hasMarkedText))
            (equal? (storage-string st) (string-append (model-text) "\n")) (= (attr-int st A-under 4) underline-double))
       (format "model ~s" (unbox track)))
(cmd-z!)
(check "(8) ⌘Z undoes the composed text in one step" (equal? (unbox track) model-before-ime))
(live "Japanese and Chinese input, the accent popup, dictation, autocorrect and smart quotes, with the owner at the keyboard")
(live "a real click into the text view and back, and ⌘S/⌘W reaching racket/gui's menus while it has focus")
(check "(6-8) every delegate callback ran on the main thread" (and (pair? callback-threads) (andmap values callback-threads))
       (format "~a callbacks" (length callback-threads)))

;; ================================================================ (9) latency on 200 pages
(define words '("the" "Party" "shall" "pay" "fee" "within" "thirty" "days" "notice" "of" "Agreement" "Company"
                "terminate" "breach" "cure" "Section" "Affiliate" "means" "and" "or" "not" "any" "such"))
(define big-paras
  (for/vector ([i (in-range 5000)])
    (string-append (string-join (for/list ([k (in-range 20)]) (list-ref words (modulo (+ (* i 7) (* k 13)) (length words)))) " ") ".\n")))
(define (project-big) (cocoa (project-big*)))
(define (project-big*)
  (define out (tell (tell NSMutableAttributedString alloc) init))   ; owned: callers release it
  (define styles (vector (keep (dict A-font body-font A-para (para-style #:align justified)))
                         (keep (dict A-font body-font A-para (para-style #:align 0 #:multiple 2.0)))
                         (keep (dict A-font (font "Times New Roman" 14.0) A-para (para-style #:before 12.0 #:after 6.0)))))
  (tellv out beginEditing)
  (for ([t (in-vector big-paras)] [i (in-naturals)])
    (append-astring! out (astring t (vector-ref styles (modulo i 3)))))
  ;; 500 revisions and 100 comment highlights as attribute runs.
  (define total (tell #:type _ulong out length))
  (for ([k (in-range 500)])
    (define at (modulo (* k 1997) (- total 10)))
    (tellv out addAttributes: (if (even? k) (dict A-strike (int-num 1) A-strike-color red A-color red) (dict A-under (int-num underline-double) A-color blue))
           range: #:type _NSRange (make-NSRange at 6)))
  (for ([k (in-range 100)])
    (tellv out addAttribute: A-back value: (tell NSColor yellowColor) range: #:type _NSRange (make-NSRange (modulo (* k 7919) (- total 20)) 12)))
  (tellv out endEditing)
  (for ([d styles]) (drop d))
  out)
(define q (open-pane))
(tellv (hash-ref q 'lm) setAllowsNonContiguousLayout: #:type _BOOL #t)
(define t-project #f)
(define t-open (ms (lambda ()
                     (define a #f)
                     (set! t-project (ms (lambda () (set! a (project-big)))))
                     (set-storage! q a)
                     (cocoa (tellv (hash-ref q 'lm) ensureLayoutForBoundingRect: #:type _NSRect (tell #:type _NSRect (hash-ref q 'tv) visibleRect)
                                   inTextContainer: (hash-ref q 'tc))))))
(define chars (tell #:type _ulong (hash-ref q 'storage) length))
(note "200-page document: ~a paragraphs, ~a characters (~a words)" (vector-length big-paras) chars (* 20 (vector-length big-paras)))
(check "(9) open: projection and first layout under 2 s" (< t-open 2000) (format "~a ms (projection ~a ms)" (exact-round t-open) (exact-round t-project)))
;; A keystroke in the middle: the model changes one paragraph, the view replaces that paragraph.
(define para-starts (let loop ([i 0] [pos 0] [acc '()]) (if (= i (vector-length big-paras)) (list->vector (reverse acc)) (loop (add1 i) (+ pos (string-length (vector-ref big-paras i))) (cons pos acc)))))
(define (big-handler p)
  (hash 'change (lambda (loc len text)
                  (define i (let loop ([lo 0] [hi (sub1 (vector-length para-starts))])
                              (if (>= lo hi) lo (let ([mid (quotient (+ lo hi 1) 2)]) (if (<= (vector-ref para-starts mid) loc) (loop mid hi) (loop lo (sub1 mid)))))))
                  (define start (vector-ref para-starts i))
                  (define old (vector-ref big-paras i))
                  (define off (- loc start))
                  (define new (string-append (substring old 0 off) text (substring old (+ off len))))
                  (vector-set! big-paras i new)
                  (define attrs (tell (hash-ref p 'storage) attributesAtIndex: #:type _ulong start effectiveRange: #f))
                  (replace-range! p start (string-length old) (keep (astring new attrs)))
                  (for ([k (in-range (add1 i) (vector-length para-starts))]) (vector-set! para-starts k (+ (vector-ref para-starts k) (- (string-length new) (string-length old)))))
                  (select! p (+ loc (string-length text)))
                  #f)))
(set-handler! q (big-handler q))
(define mid (vector-ref para-starts 2500))
(tellv (hash-ref q 'tv) scrollRangeToVisible: #:type _NSRange (make-NSRange mid 0))
(select! q (+ mid 10))
(define key-times
  (for/list ([c (in-string "indemnify")])
    (ms (lambda ()
          (type! (hash-ref q 'tv) (string c))
          (cocoa (tellv (hash-ref q 'lm) ensureLayoutForBoundingRect: #:type _NSRect (tell #:type _NSRect (hash-ref q 'tv) visibleRect)
                        inTextContainer: (hash-ref q 'tc)))))))
(check "(9) a keystroke mid-document: model, paragraph re-projection and visible layout under 16 ms"
       (< (median key-times) 16.0) (format "median ~a ms, max ~a ms" (/ (round (* 10 (median key-times))) 10.0) (/ (round (* 10 (apply max key-times))) 10.0)))
(check "(9) ... and the model and storage still agree" (string-contains? (storage-string (hash-ref q 'storage)) (vector-ref big-paras 2500)))
(define t-scroll (ms (lambda ()
                       (cocoa
                        (tellv (hash-ref q 'tv) scrollRangeToVisible: #:type _NSRange (make-NSRange (sub1 chars) 0))
                        (tellv (hash-ref q 'lm) ensureLayoutForBoundingRect: #:type _NSRect (tell #:type _NSRect (hash-ref q 'tv) visibleRect)
                               inTextContainer: (hash-ref q 'tc))))))
(check "(9) jumping to the end lays out without a stall (under 500 ms)" (< t-scroll 500) (format "~a ms" (exact-round t-scroll)))
(define t-full (ms (lambda () (layout! q))))
(note "full layout of all 200 pages, for the record: ~a ms" (exact-round t-full))
((hash-ref q 'close!))

;; ================================================================ (10) release on close
((hash-ref p 'close!))
(check "(10) closing releases the text view" (wait-until (lambda () (collect-garbage 'minor) (>= tv-deallocs 2)) 5.0) (format "deallocs ~a of 2" tv-deallocs))
(define (rss-kb)
  (define o (open-output-string))
  (parameterize ([current-output-port o]) (system* "/bin/ps" "-o" "rss=" "-p" (number->string (getpid))))
  (string->number (string-trim (get-output-string o))))
(define rss '())
(define before-cycles tv-deallocs)
(for ([i (in-range cycles)])
  (define r (open-pane #:width 700 #:height 500))
  (set-handler! r (table-handler r))
  (set-storage! r (project-table))
  (layout! r)
  (sleep/yield 0.01)                      ; let racket/gui process the frame's show and hide, as an app does
  ((hash-ref r 'close!))
  (sleep/yield 0.01)
  (collect-garbage 'minor)
  (when (zero? (modulo i 5)) (collect-garbage) (set! rss (cons (rss-kb) rss))))
(check (format "(10) ~a open/close cycles free every text view" cycles)
       (wait-until (lambda () (collect-garbage 'minor) (= (- tv-deallocs before-cycles) cycles)) 5.0)
       (format "~a of ~a" (- tv-deallocs before-cycles) cycles))
(define rs (reverse rss))
(note "RSS (KB) every 5 cycles: ~a; Racket heap ~a MB" rs (quotient (current-memory-use) 1048576))
(check "(10) memory shows no upward trend across the cycles" (or (< (length rs) 3) (< (last rs) (* 1.25 (cadr rs)))))

(printf "~a\n" (if (zero? failures) "ALL PASS" (format "~a FAILED" failures)))
(exit (if (zero? failures) 0 1))
