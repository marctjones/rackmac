#lang rackmac/part
;; Pictures (docs/PICTURES.md): PNG, JPEG, GIF, BMP, SVG, EMF and WMF files, to look at. PNG and JPEG can be cropped, turned and resized, and
;; what is in an SVG drawing can be changed (drawing.rkt).
;;
;; A document's data is (list bytes change): the file as it was read, and what was done to its picture since. Changing it puts another change there, or
;; in a drawing other bytes.
(require racket/list racket/string rackmac/documents rackmac/elements rackmac/pictures rackmac/shell "change.rkt" "drawing.rkt" "hold.rkt" "view.rkt")
(provide start)

(define here (in-kind 'picture))
(define (start _grants)
  (register! 'kind-words 'picture (kind-words "Picture" #f "New &Drawing" 40))
  (register! 'document-kind 'picture
             (make-document-kind 'picture #:files '("*.svg" "*.png" "*.jpg" "*.jpeg" "*.jpe" "*.gif" "*.bmp" "*.emf" "*.wmf" "*.tif" "*.tiff") #:doc "A picture: PNG, JPEG, GIF, BMP, TIFF, SVG, or Windows' EMF and WMF."
                                 #:keeps-file? #t
                                 #:empty (lambda () (list (empty-drawing) no-change))
                                 #:present (lambda (_data) "Picture")
                                 #:apply change-applied
                                 #:decode (lambda (bytes)
                                            (if (picture-format bytes)
                                                (list (bytes->immutable-bytes bytes) no-change)
                                                "This is not a PNG, JPEG, GIF, BMP, SVG, EMF or WMF picture, whatever its name says."))
                                 #:encode (lambda (data _file) (apply write-changed-picture data))))
  (register! 'change-filter 'picture-writable (lambda (e value) (and (or (writable? value) (changeable? value)) (edit-change e)))
             #:scope here #:doc "Refuses changes to a picture in a format that cannot be written.")
  (register! 'derived 'picture-shown
             (derived (lambda (value)
                        (define shown (apply read-shown-picture (kind-value-data value)))
                        (list (second (kind-value-data value)) shown (and (not (string? shown)) (shown-picture-things? shown) (drawing-things (first (kind-value-data value))))))
                      0)
             #:scope here #:doc "A picture's pixels, with the change that they show; or a drawing, with the things in it that can be changed.")
  (register! 'document-view 'picture (lambda (p) (element-view "Picture" (lambda () (picture-pane p)))) #:scope here #:doc "Shows a picture.")
  (add-view-command! 'zoom-in "Zoom &In" "Shows the picture larger." 'in 10 "Mod+=" "Mod+Plus")
  (add-view-command! 'zoom-out "Zoom &Out" "Shows the picture smaller." 'out 20 "Mod+-")
  (add-view-command! 'actual-size "&Actual Size" "Shows each of the picture's pixels as one of the window's." 1 30 "Mod+0")
  (add-view-command! 'fit-picture "&Fit to Window" "Shows the whole picture." 'fit 40)
  (register! 'menu 'picture (menu-title "&Picture" 25) #:scope here)
  (add-change! 'crop-picture "&Crop" "Puts a frame on the picture, to keep only what is inside." start-crop! 10 10)
  (add-change! 'turn-picture-left "Turn &Left" "Turns the picture a quarter to the left." (turn -1 "Turn Left") 20 10)
  (add-change! 'turn-picture-right "Turn &Right" "Turns the picture a quarter to the right." (turn 1 "Turn Right") 20 20)
  (add-change! 'resize-picture "Re&size\u2026" "Gives the picture another number of pixels, in the same shape." resize! 30 10
               (make-argument 'width number-type #:prompt "New width in pixels. The height follows." #:default current-width))
  (add-drawing-commands! here)
  (register! 'toolbar-item 'turn-picture-right (toolbar-item 'turn-picture-right 'arrow-clockwise 30 10) #:scope here))

;; ---- looking ----------------------------------------------------------------------------------------

;; A command runs on the kernel's loop, and what it does here on the window's thread, after it.
(struct showing (view crop!))     ; its element, and what puts the frame on it, given the document's number
(define views (hash))             ; the view's name -> showing; only the window's thread changes it
(define (with-view ctx do)
  (define view (context-view ctx))
  (call-soon (lambda () (let ([s (hash-ref views view #f)]) (when s (do s))))))
(define (add-view-command! name title help to order . chords)
  (register! 'command name (make-command name (lambda (ctx) (with-view ctx (lambda (s) (picture-view-zoom! (showing-view s) to)))) #:title title #:help help) #:scope here)
  (register! 'menu-item name (menu-item name 'view 6 order) #:scope here)
  (for ([chord (in-list chords)]) (register! 'key-binding (key-chord chord) (invocation-template name '()) #:scope here)))

;; ---- changing ---------------------------------------------------------------------------------------

(define (change-applied new data)
  (unless (eq? (drawing-change? new) (eq? (picture-format (first data)) 'svg)) (error "A drawing is not changed as a photo is."))
  (if (drawing-change? new)
      (apply-drawing-change new data)
      (values (list (first data) new) (second data))))
(define (writable? value) (and (kind-value? value) (picture-writable? (first (kind-value-data value)))))
(define (add-change! name title help run group order . arguments)
  (register! 'command name
             (make-command name run #:title title #:help help #:arguments arguments #:applies (lambda (ctx) (writable? (context-value ctx))))
             #:scope here)
  (register! 'menu-item name (menu-item name 'picture group order) #:scope here))

;; Whether it was done. next: from the change as it is, and the width and height of the file's picture, to another, or to #f for none.
(define (change! number label next)
  (define now (call-service 'documents 'read number))
  (define data (kind-value-data (snapshot-value now)))
  (define extent (picture-extent (first data)))
  (define new (and extent (next (second data) (car extent) (cdr extent))))
  (and new
       (or (equal? new (second data))
           (call-service 'documents 'commit-one number (snapshot-version now) (kind-change 'picture new) (hasheq 'label label)))
       #t))
(define (change-or-say! ctx label next)
  (unless (change! (context-document ctx) label next) (error "This picture cannot be changed. It may be damaged.")))

(define ((turn quarters label) ctx) (change-or-say! ctx label (lambda (c _wide _high) (turned c quarters))))

(define (current-width ctx)
  (define data (kind-value-data (context-value ctx)))
  (define extent (picture-extent (first data)))
  (and extent (let-values ([(w _h) (changed-size (second data) (car extent) (cdr extent))]) w)))
(define most-side 65535)      ; of a JPEG
(define (resize! ctx width)
  (unless (and (exact-integer? width) (<= 1 width most-side)) (error (format "A picture's width is a whole number from 1 to ~a." most-side)))
  (change-or-say! ctx "Resize"
                  (lambda (c wide high)
                    (define new (resized c wide high width))
                    (define-values (w h) (changed-size new wide high))
                    (when (or (> h most-side) (> (* w h) most-pixels))
                      (error (format "That would be ~a \u00D7 ~a pixels. Rackmac makes pictures of up to ~a million pixels." w h (quotient most-pixels 1000000))))
                    new)))

(define (start-crop! ctx)
  (define number (context-document ctx))
  (with-view ctx (lambda (s) ((showing-crop! s) number))))

;; ---- the pane ---------------------------------------------------------------------------------------

(define (picture-pane p)
  ;; While a drawing is read again after a change, the one of before stays, and so does the element that shows it.
  (define last-read #f)
  (define shown
    (signal-map (lambda (all)
                  (define now (and all (hash-ref all 'picture-shown #f)))
                  (when (or now (not (and last-read (third last-read)))) (set! last-read now))
                  last-read)
                (document-pane-derived p)))
  (define state (signal-map (lambda (now) (if (and now (third now)) 'drawing now)) shown))
  (signal-view #:grow 1 state
               (lambda (now)
                 (cond [(not now) (said-instead "Reading the picture\u2026")]
                       [(eq? now 'drawing) (let ([now (signal-peek shown)]) (shown-pane p (first now) (second now) shown))]
                       [(string? (second now)) (said-instead (second now))]
                       [else (shown-pane p (first now) (second now))]))))
(define (said-instead words) (column #:grow 1 #:padding 24 (text words #:wrap? #t #:live 'polite)))

(define (pixels w h) (format "~a \u00D7 ~a pixels" w h))
;; again: for a drawing whose things can be changed, a signal with what was read of it last.
(define (shown-pane p change shown [again #f])
  (define things (and again (signal (third (signal-peek again)))))
  (define its (and again (drawing-hearers p (lambda () view) (lambda () (signal-peek things)))))
  (define missing (shown-picture-missing shown))
  (define zoom (signal 'fit))
  (define frame (signal #f))
  (define (facts-of shown) (pixels (shown-picture-width shown) (shown-picture-height shown)))
  (define facts (facts-of shown))
  (define number #f)      ; of the document, while there is a frame
  ;; The frame is one of the picture that shows here. When the document has moved on, another is on its way.
  (define (crop!)
    (define kept (picture-view-frame view))
    (when (and kept number)
      (change! number "Crop" (lambda (c wide high) (and (equal? c change) (cropped c wide high kept))))
      (leave!)))
  (define (leave!)
    (picture-view-frame! view #f)
    (focus! view))
  (define view
    (picture-view shown #:grow 1 #:name (string-append "Picture, " facts)
                  #:on-zoom (lambda (z) (signal-set! zoom z)) #:on-frame (lambda (f) (signal-set! frame f)) #:on-accept crop!
                  #:things (and things (signal-peek things))
                  #:on-choose (and its (hearers-on-choose its)) #:on-put (and its (hearers-on-put its))
                  #:on-words (and its (hearers-on-words its)) #:on-delete (and its (hearers-on-delete its))
                  #:on-copy (and its (hash-ref (hearers-commands its) 'copy)) #:on-cut (and its (hash-ref (hearers-commands its) 'cut))))
  ((document-pane-attach! p) view)
  (define (to z) (lambda () (picture-view-zoom! view z)))
  (define (looking)
    (wrap-row #:padding 6 #:gap 6
              (text (signal-map (lambda (now) (let ([facts (facts-of (if (and now (shown-picture? (second now))) (second now) shown))]) (if (null? missing) facts (string-append facts ". Not shown: " (string-join missing ", ") "."))))
                                (or again (signal #f)))
                    #:wrap? #t)
              (text (if its (hearers-said its) "") #:live 'polite)
              (icon-button 'zoom-out #:name "Zoom Out" #:action (to 'out))
              (text (signal-map (lambda (z) (if (eq? z 'fit) "Fit" (format "~a%" (inexact->exact (round (* 100 z)))))) zoom) #:width 48 #:align 'center)
              (icon-button 'zoom-in #:name "Zoom In" #:action (to 'in))
              (button "Fit to Window" #:action (to 'fit))
              (button "Actual Size" #:action (to 1))))
  (define (cropping)
    (wrap-row #:padding 6 #:gap 6
              (text (signal-map (lambda (f) (if f (string-append "Keep " (pixels (third f) (fourth f))) "")) frame) #:live 'polite)
              (button "Crop" #:action crop!)
              (button "Cancel" #:action leave!)))
  (define pane
    (column #:grow 1 #:align 'stretch
            (signal-view (signal-map pair? frame) (lambda (framed?) (if framed? (cropping) (looking))))
            view))
  (define name (document-pane-view p))
  (define mine
    (showing view (lambda (n)
                    (set! number n)
                    (picture-view-frame! view #t)
                    (focus! view))))
  (while-attached! pane
    (lambda ()
      (set! views (hash-set views name mine))
      (define stop
        (cond [again
               ((document-pane-commands! p) (hearers-commands its))
               ((hearers-on-choose its) '())
               (signal-observe! again (lambda (now)
                                         (define old (signal-peek things))
                                         (when (and now (third now) (not (eq? (third now) old)))
                                           (signal-set! things (third now))
                                           ((hearers-read-again! its) old (second now) (third now)))))]
              [else void]))
      (lambda ()
        (when again (things-told! view))
        (stop)
        (when (eq? (hash-ref views name #f) mine) (set! views (hash-remove views name))))))
  pane)
