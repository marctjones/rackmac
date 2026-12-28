#lang racket/base
;; Export as Word: a note as a .docx file (rackmac #613, #902). rackmac-notes/word.rkt writes it; here is what it cannot know: the answers of the views, the files of the pictures, and
;; how a chart and a diagram are drawn. They are pictures there. The person can choose a template in Settings, whose styles, page, headers and footers the file gets.
(require racket/contract/base racket/match racket/path
         (only-in "../rally/rally/main.rkt" call-soon choose-file) (only-in "../rally/rally/draw.rkt" render-picture write-picture) (only-in "../rally/rally/editor.rkt" rope->string)
         (only-in "../rally/rally/platform/paper.rkt" default-paper-size paper-size-height paper-size-width)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/index.rkt" document-images) "../rackmac-notes/word.rkt"
         (only-in "../rackmac-docx/main.rkt" docx? open-docx) "elsewhere.rkt" "entries.rkt" "exporting.rkt" "links.rkt" "note-blocks.rkt" "note-drawings.rkt" (only-in "../rackmac-markdown/flowchart.rkt" drawing-h drawing-w flowchart-words) (only-in "../rackmac-sheets/chart.rkt" chart-words) "markdown-results.rkt" "menus.rkt" (only-in "photo.rkt" jpeg-turn) (only-in "settings.rkt" set-setting! setting-now) (only-in "picture-change.rkt" no-change)
         (only-in "picture-made.rkt" changed-file) "shown-picture.rkt" (only-in "text-picture.rkt" names-local-picture?) "workspace.rkt")
(provide add-markdown-word!
         (contract-out
          ;; The file, and the targets of the pictures that are not in it; or a sentence that says why there is none. path: the note's file, if it has one. It takes its time: for a thread of
          ;; its own. template: a document's, as template-in gives it.
          [template-in (-> path? (or/c string? docx?))]        ; or a sentence that says why it cannot be used. For a thread of its own too
          [note->word (->* (string? (or/c #f path?) (or/c #f string?)) (#:template (or/c #f docx?)) (or/c string? (cons/c bytes? (listof string?))))]
          ;; For another format than Word (markdown-web.rkt). proc: is given the parsed note, picture and drawn, which are those of note->docx. For a thread of its own.
          [call-with-drawings (-> string? (or/c #f path?) (-> md:document? procedure? procedure? any) any)]
          [without (-> (listof string?) string?)]           ; the end of a sentence that says which pictures are not in the file
          [is-note? (-> any/c any/c)]))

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
              (and extent (let* ([density (picture-density (car upright))] [on-paper (lambda (n) (max 1 (quotient (+ n density -1) density)))])
                            (word-picture (car upright) (on-paper (car extent)) (on-paper (cdr extent))))))))]
    [_ #f]))
(define (drawing->png bytes)       ; and how large it is shown
  (define shown (with-levels (read-shown bytes)))
  (cons (write-picture (vector-ref (shown-picture-levels shown) 0) 'png) (cons (shown-picture-width shown) (shown-picture-height shown))))
(define (drawn->picture wide high draw!)
  (define-values (w h) (values (max 1 (inexact->exact (ceiling wide))) (max 1 (inexact->exact (ceiling high)))))
  (word-picture (write-picture (render-picture w h draw! #:scale finer) 'png) w h))

;; ---- the template -----------------------------------------------------------------------------------

(define (template-in path)
  (elsewhere 'read-template
    (lambda ()
      (with-handlers ([exn:fail:filesystem? (lambda (e) (log-warning "rackmac: ~a" (exn-message e)) "It could not be read.")])
        (define d (open-docx path))
        (template-refused d)
        d))))
(define (name-of path) (path->string (file-name-from-path path)))
(define (choose-template! window)
  (choose-file window 'open #:title "Choose a Word Template"
    (lambda (paths)
      (when (pair? paths)
        (define path (simple-form-path (car paths)))
        (void (thread (lambda ()
                        (define its (template-in path))
                        (call-soon (lambda ()
                                     (cond [(string? its) (tell-export! (format "\u201C~a\u201D cannot be the template. ~a" (name-of path) its))]
                                           [else (set-setting! 'notes.word-template (string->immutable-string (path->string path)))
                                                 (tell-export! #:level 'info (format "Notes are exported to Word with the template \u201C~a\u201D." (name-of path)))]))))))))))
(void
 (register! 'setting 'notes.word-template
            (make-setting-spec 'notes.word-template string? "" #:doc "The Word document or template whose styles, page, headers and footers an exported note gets." #:scopes '(everywhere)))
 (register! 'settings-item 'notes.word-template
            (settings-item "Template for Word files" "Export as Word gives a note the styles, the page, the headers and the footers of this Word document or template." "Notes" 30
                           (list 'button "Choose\u2026" choose-template!))))

;; ---- the file ----------------------------------------------------------------------------------------

;; For a note that leaves for another program. picture: gives what a picture's target names, or #f. drawn: gives the picture of a chart or a diagram and what it says, a sentence that
;; says why there is none, or #f for another block.
(define (call-with-drawings text path proc)
  (define doc (md:parse-document text #:extensions md:all-extensions))
  (define blocks (md:document-children doc))
  (elsewhere 'write-word #:parallel? #f      ; Rally draws one thing at a time
    (lambda ()
      (define pictures
        (for*/hash ([i (in-list (document-images doc))] [target (in-value (md:image-dest i))] #:when (names-local-picture? target)) (values target (read-for-word target path))))
      (define (drawn b)
        (cond [(chart-block? b)
               (define c (chart-of text blocks b))
               (if (string? c) c (let-values ([(w h) (chart-extent)]) (cons (drawn->picture w h (lambda (g) (draw-chart! g c w h))) (chart-words c))))]
              [(and (md:code-block? b) (diagram-of text b))
               => (lambda (f) (let* ([d (diagram-drawing f)] [w (drawing-w d)]) (cons (drawn->picture w (drawing-h d) (lambda (g) (draw-diagram! g d w))) (flowchart-words f))))]
              [else #f]))
      (proc doc (lambda (target) (hash-ref pictures target #f)) drawn))))
(define (note->word text path title #:template [template #f])
  (call-with-drawings text path
    (lambda (doc picture drawn)
      (define paper (default-paper-size))
      (define-values (made missing)
        (note->docx doc #:title title #:template template #:paper (cons (paper-size-width paper) (paper-size-height paper)) #:picture picture #:drawn drawn))
      (cons made missing))))

(define export!
  (kernels-own
   (lambda (text source title path template)
     (text-with-results text title
       (lambda (text)
         (void (thread (lambda ()
                         (define its-template (and template (template-in template)))
                         (define made
                           (if (string? its-template)
                               (format "The template \u201C~a\u201D cannot be used. ~a Choose another one, or none, in Settings, under Notes." (name-of template) its-template)
                               (note->word text source title #:template its-template)))
                         (call-soon (lambda ()
                                      (match made
                                        [(cons bytes missing) (write-export! path "Word" bytes (string-append (if template (format " with the template \u201C~a\u201D" (name-of template)) "") (without missing)))]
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
  (let* ([record (context-record ctx)] [source (document-record-source record)] [path (and (path? source) source)] [text (rope->string (document-text (context-value ctx)))]
         [template (let ([its (setting-now 'notes.word-template)]) (and (not (string=? its "")) (string->path its)))])
    (call-soon (lambda () (choose-export! record "Word" ".docx" (lambda (to) (export! text path (and path (title-of record)) to template)))))))
(void (register! 'menu-item 'export-as-word (menu-item 'export-as-word 'file 40 5) #:scope (in-kind 'markdown))))
