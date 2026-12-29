#lang racket/base
;; What slides.rkt offers to parts, done: there are the contracts, and what is said of each. It is loaded when the first presentation needs it.
(require racket/contract/base racket/list
         "../rackmac-flow/main.rkt" "../rackmac-slides/main.rkt" "../rackmac-pptx/main.rkt" "../rackmac-pptx/edit.rkt" "../rackmac-pptx/file.rkt" "../rackmac-pptx/look.rkt"
         (rename-in "../rackmac-pptx/objects.rkt" [with-slide-box with-slide-rect] [with-slide-picture with-slide-picture-in]) "../rackmac-pptx/paint.rkt" "../rackmac-pptx/paste.rkt" "../rackmac-pptx/table-edit.rkt" "../rackmac-pptx/things.rkt"
         (only-in "../rackmac-docx/signature.rkt" signature-lost) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "elsewhere.rkt" "slide-paint.rkt" "slide-reading.rkt")
(provide file-layout-part file-layout-name layout-after with-slide-words with-slide-notes with-slide-look with-slide-paint with-slide-link with-slide-thing
         without-slide-thing with-slide-thing-order with-table-change with-slide-copy slide-copy-possible? with-slide-added with-slide-moved with-slide-copied
         without-slide last-thing-place slide-title slide-id slide-attrs slide-frames frame-id frame-kind frame-attrs frame-content movable? movable-place
         movable-resize? movable-ratio? movable-degrees paragraph-look-stretches paragraph-look-align paint-words! slide-picture-names slide-link-at
         shape-words-extent slide-paint-change? slide-thing-to-add? bytes->slide-file slide-file-held empty-slide-file read-slides or-why frame-box-list
         movable-box-list with-slide-box with-slide-picture table-cell-frames frame-font-size presentation? frame? paint-slide!
 (rename-out [presentation? slide-file?] [presentation-count slide-file-count] [presentation-bytes slide-file->bytes] [presentation-slides slide-file-names] [presentation-layouts slide-file-layouts]
             [presentation-difference slide-file-difference] [presentation-apply slide-file-apply] [presentation-frame slide-file-frame] [presentation-movable slide-file-movable] [slide-words slide-file-words]))

(define (slide-paint-change? v) (paint/c v))
(define (slide-thing-to-add? v) (new-thing/c v))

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
