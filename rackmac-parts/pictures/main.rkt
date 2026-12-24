#lang rackmac/part
;; Pictures (docs/PICTURES.md): PNG, JPEG, GIF and BMP files, to look at. Nothing in them can be changed yet.
(require rackmac/elements rackmac/pictures rackmac/shell)
(provide start)

(define here (in-kind 'picture))
(define (start _grants)
  (register! 'document-kind 'picture
             (make-document-kind 'picture #:files '("*.png" "*.jpg" "*.jpeg" "*.jpe" "*.gif" "*.bmp") #:doc "A picture: PNG, JPEG, GIF or BMP."
                                 #:keeps-file? #t #:read-only? #t
                                 #:empty one-pixel
                                 #:present (lambda (_bytes) "Picture")
                                 #:apply (lambda (_change _bytes) (error "Changes to a picture cannot be saved yet."))
                                 #:decode (lambda (bytes) (if (picture-format bytes) bytes "This is not a PNG, JPEG, GIF or BMP picture, whatever its name says."))
                                 #:encode (lambda (bytes _file) bytes)))
  (register! 'change-filter 'picture-read-only (lambda (_change _value) #f) #:scope here #:doc "Refuses every change, since none could be saved yet.")
  (register! 'derived 'picture-shown (derived (lambda (value) (read-shown-picture (kind-value-data value))) 0) #:scope here #:doc "A picture's pixels.")
  (register! 'document-view 'picture (lambda (p) (element-view "Picture" (lambda () (picture-pane p)))) #:scope here #:doc "Shows a picture.")
  (add-command! 'zoom-in "Zoom &In" "Shows the picture larger." 'in 10 "Mod+=" "Mod+Plus")
  (add-command! 'zoom-out "Zoom &Out" "Shows the picture smaller." 'out 20 "Mod+-")
  (add-command! 'actual-size "&Actual Size" "Shows each of the picture's pixels as one of the window's." 1 30 "Mod+0")
  (add-command! 'fit-picture "&Fit to Window" "Shows the whole picture." 'fit 40))

;; A GIF of one pixel that can be seen through: a kind has an empty value, though nobody makes a new picture here.
(define one-pixel
  (bytes-append #"GIF89a\1\0\1\0\200\0\0\0\0\0\377\377\377" #"!\371\4\1\0\0\0\0" #",\0\0\0\0\1\0\1\0\0\2\2D\1\0;"))

;; A command runs on the kernel's loop, and what it does here on the window's thread, after it.
(define views (hash))    ; the view's name -> its picture; only the window's thread changes it
(define (add-command! name title help to order . chords)
  (define (run ctx)
    (define view (context-view ctx))
    (call-soon (lambda () (let ([v (hash-ref views view #f)]) (when v (picture-view-zoom! v to))))))
  (register! 'command name (make-command name run #:title title #:help help) #:scope here)
  (register! 'menu-item name (menu-item name 'view 6 order) #:scope here)
  (for ([chord (in-list chords)]) (register! 'key-binding (key-chord chord) (invocation-template name '()) #:scope here)))

(define (picture-pane p)
  (define shown (signal-map (lambda (all) (and all (hash-ref all 'picture-shown #f))) (document-pane-derived p)))
  (signal-view #:grow 1 shown
               (lambda (now)
                 (cond [(not now) (said-instead "Reading the picture\u2026")]
                       [(string? now) (said-instead now)]
                       [else (shown-pane p now)]))))
(define (said-instead words) (column #:grow 1 #:padding 24 (text words #:wrap? #t #:live 'polite)))

(define (shown-pane p shown)
  (define zoom (signal 'fit))
  (define facts (format "~a \u00D7 ~a pixels" (shown-picture-width shown) (shown-picture-height shown)))
  (define view (picture-view shown #:grow 1 #:name (string-append "Picture, " facts) #:on-zoom (lambda (z) (signal-set! zoom z))))
  ((document-pane-attach! p) view)
  (define (to z) (lambda () (picture-view-zoom! view z)))
  (define pane
    (column #:grow 1 #:align 'stretch
            (wrap-row #:padding 6 #:gap 6
                      (text facts)
                      (icon-button 'zoom-out #:name "Zoom Out" #:action (to 'out))
                      (text (signal-map (lambda (z) (if (eq? z 'fit) "Fit" (format "~a%" (inexact->exact (round (* 100 z)))))) zoom) #:width 48 #:align 'center)
                      (icon-button 'zoom-in #:name "Zoom In" #:action (to 'in))
                      (button "Fit to Window" #:action (to 'fit))
                      (button "Actual Size" #:action (to 1)))
            view))
  (define name (document-pane-view p))
  (while-attached! pane
    (lambda ()
      (set! views (hash-set views name view))
      (lambda () (when (eq? (hash-ref views name #f) view) (set! views (hash-remove views name))))))
  pane)
