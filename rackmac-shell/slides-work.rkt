#lang racket/base
;; What slides.rkt offers to parts, done: there are the contracts, and what is said of each. It is loaded when the first presentation needs it.
(require racket/contract/base racket/list (only-in racket/string string-join)
         "../rackmac-flow/main.rkt" "../rackmac-slides/main.rkt" (only-in "../rackmac-odf/main.rkt" empty-odf-bytes) (only-in "../rackmac-odf/slides-edit.rkt" open-odf-slides)
         "../rackmac-pptx/main.rkt" (only-in "../rackmac-pptx/file.rkt" open-presentation) (only-in "../rackmac-pptx/edit.rkt" file-layout-name file-layout-part) "../rackmac-pptx/paint.rkt" (only-in "../rackmac-pptx/things.rkt" new-thing/c)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt" (prefix-in its: "slide-files.rkt") "slide-paint.rkt" "slide-reading.rkt")
(provide slide-file->bytes file-layout-part file-layout-name slide-title slide-id slide-attrs slide-frames frame? frame-id frame-kind frame-attrs frame-content
         movable? movable-place movable-resize? movable-ratio? movable-degrees paragraph-look-stretches paragraph-look-align
         paint-words! paint-slide! slide-picture-names slide-link-at shape-words-extent slide-paint-change? slide-thing-to-add?
         bytes->slide-file slide-file-held slide-file-restriction empty-slide-file read-slides or-why frame-box-list movable-box-list with-slide-box with-slide-picture table-cell-frames frame-font-size
         (rename-out [its:slide-file? slide-file?] [its:slide-file-count slide-file-count] [its:slide-file-names slide-file-names] [its:slide-file-layouts slide-file-layouts]
             [its:slide-file-difference slide-file-difference] [its:slide-file-apply slide-file-apply] [its:slide-file-frame slide-file-frame] [its:slide-file-movable slide-file-movable]
             [its:slide-file-words slide-file-words] [its:new-layout-after layout-after]
             [its:with-words with-slide-words] [its:with-notes with-slide-notes] [its:with-look with-slide-look] [its:with-paint with-slide-paint] [its:with-link with-slide-link] [its:with-thing with-slide-thing]
             [its:without-thing without-slide-thing] [its:with-thing-order with-slide-thing-order] [its:with-table with-table-change] [its:with-copy with-slide-copy] [its:copy-possible? slide-copy-possible?]
             [its:with-added with-slide-added] [its:with-moved with-slide-moved] [its:with-copied with-slide-copied] [its:without without-slide] [its:last-place last-thing-place]))

(define (slide-paint-change? v) (paint/c v))
(define (slide-thing-to-add? v) (new-thing/c v))

(define (bytes->slide-file bytes [format 'pptx])
  (with-handlers ([exn:fail:user? exn-message]
                  [exn:fail? (lambda (e)
                               (log-warning "rackmac: a presentation was not read: ~a" (exn-message e))
                               (if (eq? format 'odp) "This file cannot be read. It is damaged." "This file cannot be read. It is damaged, or it is not a .pptx file."))])
    ((if (eq? format 'odp) open-odf-slides open-presentation) bytes)))
(define slide-file->bytes (kernels-own (lambda (p) (written-elsewhere 'write-presentation (lambda () (its:slide-file->bytes p))))))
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
