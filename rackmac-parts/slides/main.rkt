#lang rackmac/part
;; PowerPoint files (docs/SLIDES.md), to look at. Nothing in them can be changed yet.
(require rackmac/elements rackmac/shell rackmac/slides "show.rkt")
(provide start)

(define here (in-kind 'powerpoint))
(define (start _grants)
  (register! 'document-kind 'powerpoint
             (make-document-kind 'powerpoint #:files '("*.pptx" "*.pptm" "*.ppsx" "*.ppsm" "*.potx" "*.potm") #:doc "A PowerPoint presentation: slides."
                                 #:keeps-file? #t #:read-only? #t #:round-trip 'lossy
                                 #:empty (empty-slide-file)
                                 #:present (lambda (p) (let ([n (slide-file-count p)]) (format "~a slide~a" n (if (= n 1) "" "s"))))
                                 #:apply (lambda (_change _p) (error "Changes to a PowerPoint file cannot be saved yet."))
                                 #:decode bytes->slide-file
                                 #:encode (lambda (p _file) (slide-file->bytes p))))
  (register! 'change-filter 'powerpoint-read-only (lambda (_change _value) #f) #:scope here #:doc "Refuses every change, since none could be saved yet.")
  (register! 'derived 'powerpoint-slides (derived (lambda (value) (read-shown-slides (kind-value-data value))) 0) #:scope here #:doc "The slides of a PowerPoint file.")
  (register! 'document-view 'powerpoint (lambda (p) (slides-in-pane p 'powerpoint-slides)) #:scope here #:doc "Shows a PowerPoint file as slides.")
  (add-command! 'start-slide-show "Start S&lide Show" "Shows the slides full screen from the first, with the notes on a second display where there is one." 'first 10 "Mod+Shift+Enter")
  (add-command! 'start-slide-show-here "Start Slide Show from &This Slide" "Shows the slides full screen from the one that shows now." 'here 20 "Mod+Enter"))

;; A command runs on the kernel's loop, and what it does here on the window's thread, after it.
(define (add-command! name title help from order chord)
  (define (run ctx)
    (define view (context-view ctx))
    (call-soon (lambda () (start-show! view from))))
  (register! 'command name (make-command name run #:title title #:help help) #:scope here)
  (register! 'menu-item name (menu-item name 'view 6 order) #:scope here)
  (register! 'key-binding (key-chord chord) (invocation-template name '()) #:scope here))
