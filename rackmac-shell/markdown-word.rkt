#lang racket/base
;; Export as Word: a note as a .docx file (rackmac #613, #902). rackmac-notes/word.rkt writes it; here is what it cannot know: the answers of the views, the files of the pictures, and
;; how a chart and a diagram are drawn. They are pictures there.
(require racket/contract/base racket/match
         (only-in "../rally/rally/main.rkt" call-soon) (only-in "../rally/rally/draw.rkt" render-picture write-picture) (only-in "../rally/rally/editor.rkt" rope->string)
         (only-in "../rally/rally/platform/paper.rkt" default-paper-size paper-size-height paper-size-width)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/index.rkt" document-images) "../rackmac-notes/word.rkt"
         "elsewhere.rkt" "exporting.rkt" "links.rkt" "markdown-chart.rkt" "markdown-diagram.rkt" "markdown-results.rkt" "menus.rkt" (only-in "photo.rkt" jpeg-turn) (only-in "picture-change.rkt" no-change)
         (only-in "picture-made.rkt" changed-file) "shown-picture.rkt" (only-in "text-picture.rkt" names-local-picture?) "workspace.rkt")
(provide add-markdown-word!
         (contract-out
          ;; The file, and the targets of the pictures that are not in it; or a sentence that says why there is none. path: the note's file, if it has one. It takes its time: for a thread of
          ;; its own.
          [note->word (-> string? (or/c #f path?) (or/c #f string?) (or/c string? (cons/c bytes? (listof string?))))]))

(define most-bytes (* 100 1024 1024))
(define finer 3)                ; how many pixels a chart has for each that it is wide, so that it is sharp on paper

;; A picture's file as Word shows it, or #f. Word knows no SVG drawing, or not every Word does, and it does not turn a photo as its camera says.
(define (read-for-word target path)
  (match (link-place target path)
    [(list 'path file _)
     (with-handlers ([exn:fail? (lambda (e) (log-info "rackmac: a picture is not in a Word file: ~a" (exn-message e)) #f)])
       (define size (file-size file))
       (and (< 0 size most-bytes)
            (let* ([bytes (call-with-input-file file (lambda (in) (read-bytes size in)))]
                   [as-it-is? (regexp-match? #rx#"^(?:\211PNG\r\n\32\n|\377\330\377|GIF8[79]a|BM)" bytes)]
                   [upright (cond [(not as-it-is?) (drawing->png bytes)] [(= (jpeg-turn bytes) 1) (cons bytes #f)] [else (cons (changed-file bytes 'jpeg no-change) #f)])]
                   [extent (or (cdr upright) (picture-extent (car upright)))])
              (and extent (word-picture (car upright) (car extent) (cdr extent))))))]
    [_ #f]))
(define (drawing->png bytes)       ; and how large it is shown
  (define shown (with-levels (read-shown bytes)))
  (cons (write-picture (vector-ref (shown-picture-levels shown) 0) 'png) (cons (shown-picture-width shown) (shown-picture-height shown))))
(define (drawn->picture wide high draw!)
  (define-values (w h) (values (max 1 (inexact->exact (ceiling wide))) (max 1 (inexact->exact (ceiling high)))))
  (word-picture (write-picture (render-picture w h draw! #:scale finer) 'png) w h))

(define (note->word text path title)
  (define doc (md:parse-document text #:extensions md:all-extensions))
  (define blocks (md:document-children doc))
  (elsewhere 'write-word #:parallel? #f      ; Rally draws one thing at a time
    (lambda ()
      (define pictures
        (for*/hash ([i (in-list (document-images doc))] [target (in-value (md:image-dest i))] #:when (names-local-picture? target)) (values target (read-for-word target path))))
      (define (drawn b)
        (cond [(chart-block? b)
               (define c (chart-of text blocks b))
               (if (string? c) c (let-values ([(w h) (chart-extent)]) (cons (drawn->picture w h (lambda (g) (draw-chart! g c w h))) (chart-says c))))]
              [(and (md:code-block? b) (diagram-of text b))
               => (lambda (f) (let-values ([(w h) (diagram-extent f)]) (cons (drawn->picture w h (lambda (g) (draw-diagram! g f w))) (diagram-says f))))]
              [else #f]))
      (define paper (default-paper-size))
      (define-values (made missing)
        (note->docx doc #:title title #:paper (cons (paper-size-width paper) (paper-size-height paper)) #:picture (lambda (target) (hash-ref pictures target #f)) #:drawn drawn))
      (cons made missing))))

(define export!
  (kernels-own
   (lambda (text source title path)
     (text-with-results text title
       (lambda (text)
         (void (thread (lambda ()
                         (define made (note->word text source title))
                         (call-soon (lambda ()
                                      (match made
                                        [(cons bytes missing) (write-export! path "Word" bytes (without missing))]
                                        [why (tell-export! (string-append "The Word file was not made. " why))])))))))))))
(define (without missing)
  (match missing
    ['() ""]
    [(list one) (format ", without the picture \u201C~a\u201D, which cannot be read" one)]
    [(cons one _) (format ", without ~a pictures that cannot be read, such as \u201C~a\u201D" (length missing) one)]))

(define (is-note? ctx) (let ([r (context-record ctx)]) (and (context-view ctx) r (eq? (document-record-kind r) 'markdown))))
(define (add-markdown-word!)
(define-command (export-as-word)
  #:title "Export as &Word\u2026" #:help "Saves the note as a Word document, for somebody who works in Word. The note stays as it is." #:repeatable? #f #:applies is-note? #:scope (in-kind 'markdown)
  (let* ([record (context-record ctx)] [source (document-record-source record)] [path (and (path? source) source)] [text (rope->string (document-text (context-value ctx)))])
    (call-soon (lambda () (choose-export! record "Word" ".docx" (lambda (to) (export! text path (and path (title-of record)) to)))))))
(void (register! 'menu-item 'export-as-word (menu-item 'export-as-word 'file 40 5) #:scope (in-kind 'markdown))))
