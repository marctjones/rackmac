#lang racket/base
;; `(require rackmac/slides)` in a part with (view elements): .pptx files as slides, what a slide is made of, what changes them, and a
;; slide show full screen (docs/SLIDES.md). The slides part draws them. slide-view.rkt and slide-edit.rkt say what each name is.
;; (start-slide-show! shown #:index i #:on-slide (lambda (i) any)) shows the slides full screen, with the notes on a second display where there is one. A
;; part opens no windows, so this does; the person leaves it with Escape.
(require (only-in "slide-view.rkt" slide-file? slide-file-count bytes->slide-file slide-file->bytes slide-file-held empty-slide-file read-shown-slides shown-slides? shown-slides-count
                  shown-slide-title shown-slide-text shown-slide-notes shown-slide-hidden? shown-slide-missing shown-slide-ratio slide-selection slide-selection-name slide-selection-place slide-selection-words slide-selection-range
                  slide-selection-picture? slide-selection-thing slide-selection-cell? slide-selection-in shown-slide-picture? shown-slide-next-cell shown-slide-shape shown-slide-place-now shown-slide-come
                  shown-slides-search shown-slide-name shown-slide-notes-words shown-slide-words shown-slides-changed! shown-slide-movables
                  shown-slides-width shown-slides-height shown-slides-pictures shown-slides-small shown-slides-waiting set-shown-slides-waiting! shown-slides-views set-shown-slides-views!
                  slide->picture shown-slide-picture-names shown-slide-find shown-slide-place-at shown-slide-link-at shown-slide-link-place shown-slide-shape-box shown-slide-looks shown-slide-stretches shown-slide-font-size
                  movable? movable-place movable-resize? movable-ratio? movable-box-of shown-slide-movable
                  slide-grips slide-grip-under slide-box-dragged slide-keyboard-in? paint-words! end-words
                  slide-picture! slide-pictures-wanted! slide-pictures-listen!)
         "slide-edit.rkt" (only-in "slide-show.rkt" start-slide-show! use-slide-views!)
         (only-in "entries.rkt" document-link) (only-in "links.rkt" follow-target! link-place) (only-in "workspace.rkt" change-workspace! message-change) (only-in "../rackmac-kernel/main.rkt" make-message)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-elements/handed.rkt" provide-handed))
(provide slide-file? slide-file-count bytes->slide-file slide-file->bytes slide-file-held empty-slide-file read-shown-slides shown-slides? shown-slides-count shown-slide-title
         shown-slide-text shown-slide-notes shown-slide-hidden? shown-slide-missing shown-slide-ratio slide-selection slide-selection-name slide-selection-place slide-selection-words slide-selection-range slide-selection-picture? slide-selection-thing slide-selection-cell? slide-selection-in
         shown-slide-picture? shown-slide-next-cell shown-slide-shape shown-slide-place-now shown-slide-come shown-slides-search slide-file-with-picture slide-file-with-box slide-file-with-look slide-color-type slide-color-code slide-thing-moved slide-file-with-thing slide-file-with-picture-added slide-file-with-cut slide-file-without-thing slide-file-with-thing-order slide-copied slide-pasted slide-file-with-pasted slide-file-with-table slide-file-with-paint slide-file-with-link slide-selection-link slide-selection-target slide-paint-type slide-paint-code slide-shape-type slide-shape-form
         shown-slide-name shown-slide-notes-words shown-slide-words shown-slide-movables
         shown-slides-width shown-slides-height shown-slides-pictures shown-slides-small shown-slides-waiting set-shown-slides-waiting! shown-slides-views set-shown-slides-views!
         shown-slide-picture-names shown-slide-find shown-slide-place-at shown-slide-link-at shown-slide-link-place shown-slide-shape-box shown-slide-looks shown-slide-stretches shown-slide-font-size
         movable? movable-place movable-resize? movable-ratio? movable-box-of shown-slide-movable
         slide-grips slide-grip-under slide-box-dragged paint-words! end-words
         slide-picture! slide-pictures-wanted! slide-pictures-listen! slide-keyboard-in?
         slide-file-with-words slide-file-words slide-file-with-moved slide-file-with-copied slide-file-with-added slide-layout-type slide-file-without slide-file-place slide-file-names slide-file-difference slide-file-apply)
(provide slide-open-link!)
(define slide-open-link!
  (kernels-own
   (lambda (view target words)
     (if (or (not (string? target)) (eq? (car (link-place target #f)) 'heading))
         (change-workspace! (message-change (make-message "This link leads to a place in the presentation that Rackmac does not find." #:level 'warning)))
         (follow-target! view (document-link 0 0 target words))))))
;; Drawing a slide may take a while: that is not held against the part, whose own time on the window's thread is short.
(provide-handed slide->picture shown-slides-changed! start-slide-show! use-slide-views!)
