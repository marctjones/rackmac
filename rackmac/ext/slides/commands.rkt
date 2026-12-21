#lang racket/base
;; The slides commands (rackmac#740): Show Slides, Present and Export Slides as PDF, for a Markdown note
;; whose front matter makes it a deck (marp: true, slides: true or a pandoc slide-level).
(require racket/class racket/path racket/string
         (only-in "../../api.rkt" define-command current-buffer text-buffer? buffer-substring buffer-length
                  buffer-path message)
         (only-in "../../host.rkt" choose-file/modal)
         "../../../rackmac-slides/main.rkt"
         "../../../rackmac-mdslides/main.rkt"
         "viewer.rkt" "pdf.rkt" "render.rkt")
(provide deck-note? ask-slides-pdf-path)

;; Whether the note's front matter makes it a deck. Reads only the front matter (the first lines, up to
;; the closing ---), so the menus can ask it after every command of a long note.
(define (deck-note? [b (current-buffer)])
  (and (text-buffer? b)
       (let* ([n (buffer-length b)]
              [head (buffer-substring 0 (min n 4096) b)]
              [m (regexp-match-positions #px"^---[ \t]*\r?\n.*?\n(?:---|\\.\\.\\.)[ \t]*(?:\r?\n|$)" head)])
         (and m (markdown-deck-mode (substring head 0 (cdar m))) #t))))

;; Where to write the PDF: suggested name, directory -> a path or #f. A parameter for the tests.
(define ask-slides-pdf-path
  (make-parameter
   (lambda (name dir)
     (define r (choose-file/modal 'save #:title "Export Slides as PDF" #:directory dir #:name name
                                  #:filters '(("PDF" ("*.pdf")))))
     (and r (pair? r) (car r)))))

(define-command (show-slides)
  #:title "Show Slides" #:menu "View" #:menu-order 41
  #:aliases ("slides" "slide show" "deck" "slide sorter")
  #:help "Show this note's slides beside it, with a sorter. The slides follow the text as you edit it."
  #:when deck-note?
  (open-slides-viewer! (current-buffer)))

(define-command (present-slides)
  #:title "Present Slides" #:menu "View" #:menu-order 42
  #:aliases ("present" "slide show" "presenter view" "start presentation")
  #:help "Present this note's slides full screen, with the presenter view (notes, next slide, timer) on another display."
  #:when deck-note?
  (present-slides! (current-buffer)))

(define-command (export-slides-pdf)
  #:title "Export Slides as PDF…" #:menu "File" #:menu-order 29
  #:aliases ("slides pdf" "export deck" "deck pdf" "handout")
  #:help "Save the slides as a PDF, one page per slide."
  #:when deck-note?
  (define b (current-buffer))
  (define t (read-md-deck (buffer-substring 0 (buffer-length b) b)))
  (define p (buffer-path b))
  (define dir (and p (path-only p)))
  (define name (path->string (path-replace-extension (if p (file-name-from-path p) (string->path (send b get-name))) #".pdf")))
  (define out ((ask-slides-pdf-path) name dir))
  (when (and t out)
    (with-handlers ([exn:fail? (lambda (e) (message "The slides were not exported: ~a" (exn-message e)))])
      (define d (slides-view-deck (slides-lens-get md-slides-lens t)))
      (define pages (write-deck-pdf d out #:image (image-loader dir)))
      (message "Exported ~a ~a to ~a" pages (if (= pages 1) "slide" "slides") (path->string out)))))
