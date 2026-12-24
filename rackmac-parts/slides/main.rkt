#lang rackmac/part
;; PowerPoint files (docs/SLIDES.md), to look at. Nothing in them can be changed yet.
(require rackmac/shell rackmac/slides "show.rkt")
(provide start)

(define here (in-kind 'powerpoint))
(define (start _grants)
  (register! 'document-kind 'powerpoint
             (make-document-kind 'powerpoint #:files '("*.pptx" "*.pptm" "*.ppsx" "*.ppsm" "*.potx" "*.potm") #:doc "A PowerPoint presentation: slides."
                                 #:keeps-file? #t #:read-only? #t #:round-trip 'lossy
                                 #:empty (empty-presentation)
                                 #:present (lambda (p) (let ([n (presentation-count p)]) (format "~a slide~a" n (if (= n 1) "" "s"))))
                                 #:apply (lambda (_change _p) (error "Changes to a PowerPoint file cannot be saved yet."))
                                 #:decode bytes->presentation
                                 #:encode (lambda (p _file) (presentation->bytes p))))
  (register! 'change-filter 'powerpoint-read-only (lambda (_change _value) #f) #:scope here #:doc "Refuses every change, since none could be saved yet.")
  (register! 'derived 'powerpoint-slides (derived (lambda (value) (read-shown-slides (kind-value-data value))) 0) #:scope here #:doc "The slides of a PowerPoint file.")
  (register! 'document-view 'powerpoint (lambda (p) (slides-in-pane p 'powerpoint-slides)) #:scope here #:doc "Shows a PowerPoint file as slides."))
