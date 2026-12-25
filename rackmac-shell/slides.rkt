#lang racket/base
;; `(require rackmac/slides)` in a part with (view elements): PowerPoint files as slides, the elements that show one, large and small, what changes them, and a
;; slide show full screen (docs/SLIDES.md). slide-view.rkt and slide-edit.rkt say what each name is; #:ground is a slide show's own.
;; (start-slide-show! shown #:index i #:on-slide (lambda (i) any)) shows the slides full screen, with the notes on a second display where there is one. A
;; part opens no windows, so this does; the person leaves it with Escape.
(require (only-in "slide-view.rkt" slide-file? slide-file-count bytes->slide-file slide-file->bytes empty-slide-file read-shown-slides shown-slides? shown-slides-count
                  shown-slide-title shown-slide-text shown-slide-notes shown-slide-hidden? shown-slide-missing shown-slide-ratio slide-selection slide-selection-name slide-selection-place slide-selection-words slide-selection-range
                  slide-selection-picture? slide-selection-thing slide-selection-cell? slide-selection-in shown-slide-picture? shown-slide-next-cell shown-slide-shape shown-slide-place-now shown-slide-come slide-view-choose! slide-view-chosen
                  shown-slides-search shown-slide-name shown-slide-notes-words shown-slide-words shown-slides-changed!
                  slide-view slide-view-index slide-view-show! slide-view-find! slide-thumb)
         "slide-edit.rkt" (only-in "slide-show.rkt" start-slide-show!)
         (only-in "../rackmac-elements/handed.rkt" provide-handed))
(provide slide-file? slide-file-count bytes->slide-file slide-file->bytes empty-slide-file read-shown-slides shown-slides? shown-slides-count shown-slide-title
         shown-slide-text shown-slide-notes shown-slide-hidden? shown-slide-missing shown-slide-ratio slide-selection slide-selection-name slide-selection-place slide-selection-words slide-selection-range slide-selection-picture? slide-selection-thing slide-selection-cell? slide-selection-in
         shown-slide-picture? shown-slide-next-cell shown-slide-shape shown-slide-place-now shown-slide-come shown-slides-search slide-file-with-picture slide-file-with-box slide-file-with-look slide-color-type slide-color-code slide-thing-moved slide-file-with-thing slide-file-with-picture-added slide-file-with-cut slide-file-without-thing slide-file-with-thing-order slide-copied slide-pasted slide-file-with-pasted slide-file-with-table slide-file-with-paint slide-file-with-link slide-selection-link slide-paint-type slide-paint-code slide-shape-type slide-shape-form
         shown-slide-name shown-slide-notes-words shown-slide-words
         slide-file-with-words slide-file-with-moved slide-file-with-copied slide-file-with-added slide-layout-type slide-file-without slide-file-place slide-file-names slide-file-difference slide-file-apply)
(provide-handed slide-view slide-view-choose! slide-view-chosen slide-view-index slide-view-show! slide-view-find! slide-thumb shown-slides-changed! slide-editor slide-editor-show! slide-editor-relook! slide-editor-range slide-editor-select! leaving start-slide-show!)
