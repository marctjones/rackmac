#lang racket/base
;; `(require rackmac/slides)` in a part with (view elements): PowerPoint files as slides to look at, the elements that show one, large and small, and a
;; slide show full screen (docs/SLIDES.md). slide-view.rkt says what each name is; #:ground is a slide show's own.
;; (start-slide-show! shown #:index i #:on-slide (lambda (i) any)) shows the slides full screen, with the notes on a second display where there is one. A
;; part opens no windows, so this does; the person leaves it with Escape.
(require (except-in "slide-view.rkt" end-words slide-view slide-view-show! slide-view-find! slide-view-prepare! slide-thumb)
         (only-in "slide-view.rkt" slide-view slide-view-show! slide-view-find! slide-thumb) (only-in "slide-show.rkt" start-slide-show!)
         (only-in "../rackmac-elements/handed.rkt" provide-handed))
(provide slide-file? slide-file-count bytes->slide-file slide-file->bytes empty-slide-file read-shown-slides shown-slides? shown-slides-count shown-slide-title
         shown-slide-text shown-slide-notes shown-slide-hidden? shown-slide-missing shown-slide-ratio slide-selection shown-slides-search)
(provide-handed slide-view slide-view-show! slide-view-find! slide-thumb start-slide-show!)
