#lang racket/base
;; `(require rackmac/slides)` in a part with (view elements): what reads, changes and draws the slides of a presentation's file (docs/SLIDES.md). All of it takes bytes and
;; values and gives others; a drawing goes to the surface that the part was given. How slides show, what is chosen on them, and what a command does to them is
;; the slides part's (rackmac-parts/slides), whose code runs as that part.
(require racket/contract/base "../rackmac-pptx/table-size.rkt"
         (only-in "../rally/rally/main.rkt" menu?) (only-in "../rally/rally/element.rkt" element-descendants element-root-of element? has-state? root-focused)
         (only-in "../rackmac-elements/handed.rkt" provide-handed)
         "box-grips.rkt" "color-choice.rkt" (only-in "commands.rkt" read-only-here?) "full-screen.rkt" "late.rkt" "note-decks.rkt" "photo.rkt" (only-in "shown-picture.rkt" picture-extent) "slide-pictures.rkt" "slides-read.rkt" "typed-address.rkt")
;; What does the work is loaded when the first presentation needs it (late.rkt).
(require-late "slides-work.rkt"
              file-layout-part file-layout-name layout-after with-slide-words with-slide-notes with-slide-look with-slide-paint with-slide-link with-slide-thing
              without-slide-thing with-slide-thing-order with-table-change with-slide-copy slide-copy-possible? with-slide-added with-slide-moved with-slide-copied
              without-slide last-thing-place slide-title slide-id slide-attrs slide-frames frame-id frame-kind frame-attrs frame-content movable? movable-place
              movable-resize? movable-ratio? movable-degrees paragraph-look-stretches paragraph-look-align paint-words! slide-picture-names slide-link-at
              shape-words-extent slide-file? slide-file-count slide-file->bytes slide-file-names slide-file-layouts slide-file-difference slide-file-apply
              slide-file-frame slide-file-movable slide-file-words slide-paint-change? slide-thing-to-add? bytes->slide-file slide-file-held slide-file-restriction empty-slide-file
              read-slides or-why frame-box-list movable-box-list with-slide-box with-slide-picture table-cell-frames frame-font-size frame?
              paint-slide!)
(require-late "markdown-slides.rkt" slide-at-place slide-step-count slide-up-to)
(require-late "../rackmac-mdslides/design.rkt" deck-facts-at deck-changed deck-place place-for-new-picture
              deck-facts? deck-facts-index deck-facts-count deck-facts-made? deck-facts-layout deck-facts-layouts
              deck-facts-picture deck-facts-color deck-facts-dark? deck-facts-theme deck-facts-numbers? deck-facts-footer)
(define box/c (list/c real? real? real? real?))
(define place/c (listof exact-nonnegative-integer?))
(provide
 ;; the file (rackmac-pptx/file.rkt, edit.rkt)
 slide-file? slide-file-count slide-file->bytes slide-file-names slide-file-layouts slide-file-difference slide-file-apply slide-file-frame
 slide-file-movable slide-file-words
 file-layout-part file-layout-name layout-after
 with-slide-words with-slide-notes with-slide-look with-slide-paint with-slide-link with-slide-thing without-slide-thing with-slide-thing-order with-table-change with-slide-copy slide-copy-possible?
 with-slide-added with-slide-moved with-slide-copied without-slide last-thing-place
 slide-paint-change? slide-thing-to-add? (rename-out [most-cells most-table-cells])
 typed-address picture-upright picture-extent
 slide-color-type slide-color-code slide-paint-type slide-paint-code
 ;; what was read, and what is on a slide
 deck-facts? deck-facts-index deck-facts-count deck-facts-made? deck-facts-layout deck-facts-layouts deck-facts-picture deck-facts-color deck-facts-dark? deck-facts-theme deck-facts-numbers? deck-facts-footer
 deck-facts-at deck-changed deck-place place-for-new-picture                  ; rackmac-mdslides/design.rkt
 note-slides note-slides-file note-title read-only-here? slide-at-place deck-edit slide-step-count slide-up-to
 slides-read? slides-read-width slides-read-height slides-read-slides slides-read-texts slides-read-said slides-read-notes slides-read-missing slides-read-pictures
 slide-title slide-id slide-attrs slide-frames frame-id frame-kind frame-attrs frame-content
 movable? movable-place movable-resize? movable-ratio? movable-degrees
 paragraph-look-stretches paragraph-look-align
 ;; what draws
 paint-words! slide-picture-names slide-link-at shape-words-extent
 make-slide-pictures slide-picture! slide-pictures-wanted! slide-pictures-listen!
 frame-grips grip-under box-dragged box-around?
 ;; the window's part in a slide show
 display-count full-screen? close-full-screen!
 (contract-out
  [bytes->slide-file (->* (bytes?) ((or/c 'pptx 'odp)) (or/c string? slide-file?))]        ; quick; or why it cannot be opened
  [slide-file-restriction (-> slide-file? (or/c #f (list/c string? boolean?)))]      ; what its author asks of others, and whether that is to read it only
  [slide-file-held (-> slide-file? (or/c #f (list/c string? boolean?)))]     ; why it opens to be read, and whether it can be changed all the same
  [empty-slide-file (->* () ((or/c 'pptx 'odp)) slide-file?)]
  ;; It takes its time, on another processor: for a derived or start-work. A string says why they cannot be shown.
  [read-slides (-> slide-file? (or/c string? slides-read?))]
  ;; What change gives, or in words for the person why the file cannot be changed so.
  [or-why (-> (-> any/c) any/c)]
  [frame-box-list (-> frame? box/c)]
  [movable-box-list (-> movable? box/c)]
  [with-slide-box (-> slide-file? string? movable? box/c slide-file?)]
  [with-slide-picture (-> slide-file? string? place/c bytes? (cons/c exact-positive-integer? exact-positive-integer?) box/c slide-file?)]
  ;; Of a frame that is a table: a frame for each cell, with the cell's words and what the file says of it.
  [table-cell-frames (-> frame? (listof frame?))]
  [frame-font-size (-> frame? real?)]))                                 ; that of its first words
;; Drawing a slide may take a while: that is not held against the part, whose own time on the window's thread is short. slide-keyboard-in?: whether an element, or something
;; in it, has the keyboard. It looks at the whole window, which Rally shows to Rackmac's code alone.
(provide-handed paint-slide! open-full-screen! slide-keyboard-in?)

;; Also while a menu is open that was asked for there, or one of the menu bar's: what is chosen in it is about these words.
(define (slide-keyboard-in? el)
  (define root (element-root-of el))
  (define all (element-descendants el))
  (define focused (and root (root-focused root)))
  (or (for/or ([e (in-list (cons el all))]) (has-state? e 'menu))
      (and focused (or (eq? focused el) (memq focused all) (menu? focused)) #t)))
