#lang racket/base
;; A file of slides that can be changed, for the slides part: a .pptx file (rackmac-pptx/) or an OpenDocument presentation (rackmac-odf/slides-edit.rkt). Each procedure here goes to the one
;; that is for the file it is given. What only .pptx files have done to them is refused for the other in a sentence; the part offers no command for it there.
(require racket/contract/base
         "../rackmac-odf/slides-edit.rkt" "../rackmac-pptx/main.rkt" "../rackmac-pptx/edit.rkt" "../rackmac-pptx/file.rkt" "../rackmac-pptx/look.rkt" "../rackmac-pptx/objects.rkt" "../rackmac-pptx/paint.rkt"
         "../rackmac-pptx/paste.rkt" "../rackmac-pptx/table-edit.rkt" "../rackmac-pptx/things.rkt" (only-in "../rackmac-docx/signature.rkt" signature-lost))
(provide slide-file-asks slide-file? slide-file-count slide-file->bytes slide-file-names slide-file-layouts slide-file-difference slide-file-apply slide-file-frame slide-file-movable slide-file-words slide-file-held
         slide-file-view new-layout-after with-words with-notes with-look with-paint with-link with-thing without-thing with-thing-order with-table with-copy copy-possible?
         with-added with-moved with-copied without last-place with-box with-picture)

(define (slide-file? v) (or (presentation? v) (odf-slides? v)))
(define-syntax-rule (define-either (name pptx odf) ...)
  (begin (define (name p . more) (apply (if (odf-slides? p) odf pptx) p more)) ...))
(define ((not-here . _) . _args) (raise-user-error "This cannot be changed in an OpenDocument presentation here. Rackmac changes it in .pptx files only."))
(define no (not-here))

(define-either
  (slide-file-count presentation-count (lambda (p) (length (odf-slides-names p))))
  (slide-file->bytes presentation-bytes odf-slides-bytes)
  (slide-file-names presentation-slides odf-slides-names)
  (slide-file-layouts presentation-layouts (lambda (_p) '()))
  (slide-file-difference presentation-difference odf-slides-difference)
  (slide-file-words slide-words odf-words)
  (slide-file-view read-presentation read-slides-of)
  ;; LibreOffice makes a box as high as its words when it opens the file, so nothing here goes by these.
  (slide-file-frame presentation-frame (lambda _ #f))
  (slide-file-movable presentation-movable (lambda _ #f))
  (slide-file-asks presentation-asks odf-slides-asks)
  (slide-file-held (lambda (p) (and (presentation-signed? p) (list signature-lost #t))) (lambda (p) (and (odf-slides-signed? p) (list signature-lost #t))))
  ;; an OpenDocument file has no list of layouts: a new slide is made like those that there are
  (new-layout-after layout-after (lambda (_p _slide) (file-layout "" "Like the Others" "")))
  (with-notes with-slide-notes with-odf-notes)
  (with-look with-slide-look with-odf-look)
  (with-paint with-slide-paint no)
  (with-link with-slide-link no)
  (with-thing with-slide-thing
              (lambda (p slide thing)
                (cond [(eq? thing 'text-box) (with-odf-text-box p slide)]
                      [(and (pair? thing) (eq? (car thing) 'picture)) (with-odf-picture p slide (cadr thing) (caddr thing))]
                      [else (no)])))
  (without-thing without-slide-thing without-odf-thing)
  (with-thing-order with-slide-thing-order with-odf-thing-order)
  (with-table with-table-change no)
  (copy-possible? slide-copy-possible? (lambda _ #t))
  (with-added with-slide-added (lambda (p _layout after) (with-odf-slide-added p after)))
  (with-moved with-slide-moved with-odf-slide-moved)
  (with-copied with-slide-copied with-odf-slide-copied)
  (without without-slide without-odf-slide)
  (last-place last-thing-place odf-last-place)
  (with-box with-slide-box with-odf-box)
  (with-picture with-slide-picture no))
(define (with-words p slide place old new #:above [above #f]) ((if (odf-slides? p) with-odf-words with-slide-words) p slide place old new #:above above))
(define (slide-file-apply d p) (if (odf-slides? p) (odf-slides-apply d p) (presentation-apply d p)))
(define (with-copy p slide from from-slide thing)
  (unless (eq? (odf-slides? p) (odf-slides? from)) (raise-user-error "This was copied from another kind of presentation. Copy its words or its picture instead."))
  ((if (odf-slides? p) with-odf-copy with-slide-copy) p slide from from-slide thing))
