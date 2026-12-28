#lang racket/base
;; `(require rackmac/slides)` in a part with (view elements): what reads, changes and draws the slides of a presentation's file (docs/SLIDES.md). All of it takes bytes and
;; values and gives others; a drawing goes to the surface that the part was given. How slides show, what is chosen on them, and what a command does to them is
;; the slides part's (rackmac-parts/slides), whose code runs as that part.
(require racket/contract/base racket/list
         "../rackmac-flow/main.rkt" "../rackmac-slides/main.rkt" "../rackmac-pptx/main.rkt" "../rackmac-pptx/edit.rkt" "../rackmac-pptx/file.rkt" "../rackmac-pptx/look.rkt"
         (rename-in "../rackmac-pptx/objects.rkt" [with-slide-box with-slide-rect] [with-slide-picture with-slide-picture-in]) "../rackmac-pptx/paint.rkt" "../rackmac-pptx/paste.rkt" "../rackmac-pptx/table-edit.rkt" "../rackmac-pptx/things.rkt"
         (only-in "../rally/rally/main.rkt" menu?) (only-in "../rally/rally/element.rkt" element-descendants element-root-of element? has-state? root-focused)
         (only-in "../rackmac-docx/signature.rkt" signature-lost) (only-in "../rackmac-kernel/main.rkt" make-message) (only-in "../rackmac-kernel/window.rkt" call-window kernels-own) (only-in "entries.rkt" document-link) (only-in "links.rkt" follow-target! link-place) (only-in "workspace.rkt" change-workspace! message-change) (only-in "../rackmac-elements/handed.rkt" provide-handed)
         "box-grips.rkt" "color-choice.rkt" "elsewhere.rkt" "full-screen.rkt" "photo.rkt" (only-in "shown-picture.rkt" picture-extent) "slide-paint.rkt" "slide-pictures.rkt" "slide-reading.rkt" "typed-address.rkt")
(define box/c (list/c real? real? real? real?))
(define place/c (listof exact-nonnegative-integer?))
(provide
 ;; the file (rackmac-pptx/file.rkt, edit.rkt)
 (rename-out [presentation? slide-file?] [presentation-count slide-file-count] [presentation-bytes slide-file->bytes] [presentation-slides slide-file-names] [presentation-layouts slide-file-layouts]
             [presentation-difference slide-file-difference] [presentation-apply slide-file-apply] [presentation-frame slide-file-frame] [presentation-movable slide-file-movable] [slide-words slide-file-words])
 file-layout-part file-layout-name layout-after
 with-slide-words with-slide-notes with-slide-look with-slide-paint with-slide-link with-slide-thing without-slide-thing with-slide-thing-order with-table-change with-slide-copy slide-copy-possible?
 with-slide-added with-slide-moved with-slide-copied without-slide last-thing-place
 (rename-out [paint/c slide-paint-change?] [new-thing/c slide-thing-to-add?] [most-cells most-table-cells])
 typed-address picture-upright picture-extent
 slide-color-type slide-color-code slide-paint-type slide-paint-code
 ;; what was read, and what is on a slide
 slides-read? slides-read-width slides-read-height slides-read-slides slides-read-texts slides-read-notes slides-read-missing slides-read-pictures
 slide-title slide-id slide-attrs slide-frames frame-id frame-kind frame-attrs frame-content
 movable? movable-place movable-resize? movable-ratio? movable-degrees
 paragraph-look-stretches paragraph-look-align
 ;; what draws
 paint-words! slide-picture-names slide-link-at shape-words-extent
 make-slide-pictures slide-picture! slide-pictures-wanted! slide-pictures-listen!
 frame-grips grip-under box-dragged box-around?
 ;; the window's part in a slide show, and in a link
 display-count full-screen? close-full-screen! slide-open-link!
 (contract-out
  [bytes->slide-file (-> bytes? (or/c string? presentation?))]        ; quick; or why it cannot be opened
  [slide-file-held (-> presentation? (or/c #f (list/c string? boolean?)))]     ; why it opens to be read, and whether it can be changed all the same
  [empty-slide-file (-> presentation?)]
  ;; It takes its time, on another processor: for a derived or start-work. A string says why they cannot be shown.
  [read-slides (-> presentation? (or/c string? slides-read?))]
  ;; What change gives, or in words for the person why the file cannot be changed so.
  [or-why (-> (-> any/c) any/c)]
  [frame-box-list (-> frame? box/c)]
  [movable-box-list (-> movable? box/c)]
  [with-slide-box (-> presentation? string? movable? box/c presentation?)]
  [with-slide-picture (-> presentation? string? place/c bytes? (cons/c exact-positive-integer? exact-positive-integer?) box/c presentation?)]
  ;; Of a frame that is a table: a frame for each cell, with the cell's words and what the file says of it.
  [table-cell-frames (-> frame? (listof frame?))]
  [frame-font-size (-> frame? real?)]                                   ; that of its first words
  [slide-keyboard-in? (-> element? boolean?)]))                         ; whether an element, or something in it, has the keyboard
;; Drawing a slide may take a while: that is not held against the part, whose own time on the window's thread is short.
(provide-handed paint-slide! open-full-screen!)

(define (bytes->slide-file bytes)
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a presentation was not read: ~a" (exn-message e))
                               "This file cannot be read. It is damaged, or it is not a .pptx file.")])
    (open-presentation bytes)))
(define (slide-file-held p) (and (presentation-signed? p) (list signature-lost #t)))
(define (empty-slide-file) (open-presentation (empty-presentation-bytes)))
(define read-slides (kernels-own (lambda (p) (elsewhere 'read-presentation (lambda () (slides-view->read (read-presentation p)))))))
(define (or-why change) (with-handlers ([exn:fail:user? exn-message]) (change)))

(define (rect->list b) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
(define (frame-box-list f) (rect->list (frame-box f)))
(define (movable-box-list m) (rect->list (movable-box m)))
(define (with-slide-box p slide thing box) (with-slide-rect p slide thing (apply rect box)))
(define (with-slide-picture p slide place bytes extent box) (with-slide-picture-in p slide place bytes extent (apply rect box)))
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

;; view: that of the pane, as the document-pane has it. A link out of the presentation: opened as one in any document is (links.rkt).
;; On the thread that asks, which is the window's.
(define (slide-open-link! view target words)
  (call-window
   (lambda ()
     (if (or (not (string? target)) (eq? (car (link-place target #f)) 'heading))
         (change-workspace! (message-change (make-message "This link leads to a place in the presentation that Rackmac does not find." #:level 'warning)))
         (follow-target! view (document-link 0 0 target words))))))
