#lang racket/base
;; `(require rackmac/slides)` in a part with (view elements): what reads, changes and draws the slides of a presentation's file (docs/SLIDES.md). All of it takes bytes and
;; values and gives others; a drawing goes to the surface that the part was given. How slides show, what is chosen on them, and what a command does to them is
;; the slides part's (rackmac-parts/slides), whose code runs as that part.
(require racket/contract/base racket/list (only-in racket/string string-join)
         "../rackmac-flow/main.rkt" "../rackmac-mdslides/design.rkt" "../rackmac-slides/main.rkt" (only-in "../rackmac-odf/main.rkt" empty-odf-bytes) (only-in "../rackmac-odf/slides-edit.rkt" open-odf-slides)
         "../rackmac-pptx/main.rkt" (only-in "../rackmac-pptx/file.rkt" open-presentation) (only-in "../rackmac-pptx/edit.rkt" file-layout-name file-layout-part) "../rackmac-pptx/paint.rkt" (only-in "../rackmac-pptx/things.rkt" most-cells new-thing/c)
         (only-in "../rally/rally/main.rkt" menu?) (only-in "../rally/rally/element.rkt" element-descendants element-root-of element? has-state? root-focused)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-elements/handed.rkt" provide-handed)
         "box-grips.rkt" "color-choice.rkt" (only-in "commands.rkt" read-only-here?) "elsewhere.rkt" "full-screen.rkt" "markdown-slides.rkt" "photo.rkt" (only-in "shown-picture.rkt" picture-extent) (prefix-in its: "slide-files.rkt") "slide-paint.rkt" "slide-pictures.rkt" "slide-reading.rkt" "typed-address.rkt")
(define box/c (list/c real? real? real? real?))
(define place/c (listof exact-nonnegative-integer?))
(provide
 ;; the file (rackmac-pptx/file.rkt, edit.rkt)
 (rename-out [its:slide-file? slide-file?] [its:slide-file-count slide-file-count] [its:slide-file->bytes slide-file->bytes] [its:slide-file-names slide-file-names] [its:slide-file-layouts slide-file-layouts]
             [its:slide-file-difference slide-file-difference] [its:slide-file-apply slide-file-apply] [its:slide-file-frame slide-file-frame] [its:slide-file-movable slide-file-movable]
             [its:slide-file-words slide-file-words] [its:new-layout-after layout-after]
             [its:with-words with-slide-words] [its:with-notes with-slide-notes] [its:with-look with-slide-look] [its:with-paint with-slide-paint] [its:with-link with-slide-link] [its:with-thing with-slide-thing]
             [its:without-thing without-slide-thing] [its:with-thing-order with-slide-thing-order] [its:with-table with-table-change] [its:with-copy with-slide-copy] [its:copy-possible? slide-copy-possible?]
             [its:with-added with-slide-added] [its:with-moved with-slide-moved] [its:with-copied with-slide-copied] [its:without without-slide] [its:last-place last-thing-place])
 file-layout-part file-layout-name
 (rename-out [paint/c slide-paint-change?] [new-thing/c slide-thing-to-add?] [most-cells most-table-cells])
 typed-address picture-upright picture-extent
 slide-color-type slide-color-code slide-paint-type slide-paint-code
 ;; what was read, and what is on a slide
 (struct-out deck-facts) deck-facts-at deck-changed deck-place place-for-new-picture                  ; rackmac-mdslides/design.rkt
 note-slides note-slides-file note-title read-only-here? slide-at-place deck-edit slide-step-count slide-up-to
 slides-read? slides-read-width slides-read-height slides-read-slides slides-read-texts slides-read-notes slides-read-missing slides-read-pictures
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
  [bytes->slide-file (->* (bytes?) ((or/c 'pptx 'odp)) (or/c string? its:slide-file?))]        ; quick; or why it cannot be opened
  [slide-file-restriction (-> its:slide-file? (or/c #f (list/c string? boolean?)))]      ; what its author asks of others, and whether that is to read it only
  [slide-file-held (-> its:slide-file? (or/c #f (list/c string? boolean?)))]     ; why it opens to be read, and whether it can be changed all the same
  [empty-slide-file (->* () ((or/c 'pptx 'odp)) its:slide-file?)]
  ;; It takes its time, on another processor: for a derived or start-work. A string says why they cannot be shown.
  [read-slides (-> its:slide-file? (or/c string? slides-read?))]
  ;; What change gives, or in words for the person why the file cannot be changed so.
  [or-why (-> (-> any/c) any/c)]
  [frame-box-list (-> frame? box/c)]
  [movable-box-list (-> movable? box/c)]
  [with-slide-box (-> its:slide-file? string? movable? box/c its:slide-file?)]
  [with-slide-picture (-> its:slide-file? string? place/c bytes? (cons/c exact-positive-integer? exact-positive-integer?) box/c its:slide-file?)]
  ;; Of a frame that is a table: a frame for each cell, with the cell's words and what the file says of it.
  [table-cell-frames (-> frame? (listof frame?))]
  [frame-font-size (-> frame? real?)]))                                 ; that of its first words
;; Drawing a slide may take a while: that is not held against the part, whose own time on the window's thread is short. slide-keyboard-in?: whether an element, or something
;; in it, has the keyboard. It looks at the whole window, which Rally shows to Rackmac's code alone.
(provide-handed paint-slide! open-full-screen! slide-keyboard-in?)

(define (bytes->slide-file bytes [format 'pptx])
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a presentation was not read: ~a" (exn-message e))
                               (if (eq? format 'odp) "This file cannot be read. It is damaged." "This file cannot be read. It is damaged, or it is not a .pptx file."))])
    ((if (eq? format 'odp) open-odf-slides open-presentation) bytes)))
(define (slide-file-held p) (its:slide-file-held p))
(define (slide-file-restriction p) (let ([asks (its:slide-file-asks p)]) (and (pair? asks) (list (string->immutable-string (string-join asks)) #t))))
(define (empty-slide-file [format 'pptx]) (if (eq? format 'odp) (open-odf-slides (empty-odf-bytes 'slides)) (open-presentation (empty-presentation-bytes))))
(define read-slides (kernels-own (lambda (p) (elsewhere 'read-presentation (lambda () (slides-view->read (its:slide-file-view p)))))))
(define (or-why change) (with-handlers ([exn:fail:user? exn-message]) (change)))

(define (rect->list b) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
(define (frame-box-list f) (rect->list (frame-box f)))
(define (movable-box-list m) (rect->list (movable-box m)))
(define (with-slide-box p slide thing box) (its:with-box p slide thing (apply rect box)))
(define (with-slide-picture p slide place bytes extent box) (its:with-picture p slide place bytes extent (apply rect box)))
(define (table-cell-frames f)
  (for/list ([c (in-list (table-cell-boxes f))]) (frame (frame-id f) 'shape (cdr c) (make-flow-doc (cell-children (car c))) (cell-attrs (car c)))))
(define (frame-font-size f)
  (define blocks (flow-doc-blocks (frame-content f)))
  (if (pair? blocks) (hash-ref (node-attrs (first blocks)) 'size 18.0) 18.0))

;; Also while a menu is open that was asked for there, or one of the menu bar's: what is chosen in it is about these words.
(define (slide-keyboard-in? el)
  (define root (element-root-of el))
  (define all (element-descendants el))
  (define focused (and root (root-focused root)))
  (or (for/or ([e (in-list (cons el all))]) (has-state? e 'menu))
      (and focused (or (eq? focused el) (memq focused all) (menu? focused)) #t)))
