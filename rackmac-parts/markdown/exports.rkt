#lang rackmac/part
;; A note as somebody without Rackmac should get it: as a Word file, as a web page, or as Markdown with the answer of each view in the place of its question (rackmac #613, #769, #902).
;; The person chooses the file first; then it is made beside their typing. The note itself stays as it is. rackmac-notes/ writes the formats, and rackmac-shell/note-copies.rkt hands
;; them the pictures.
(require racket/list racket/string rackmac/elements rackmac/in-text rackmac/markdown rackmac/shell "editing.rkt")
(provide add-exports! file-called)

(define (add-exports!)
  (define (add! name title help run group order)
    (register! 'command name (make-command name run #:title title #:help help #:repeatable? #f #:applies in-note?) #:scope here)
    (register! 'menu-item name (menu-item name 'file group order) #:scope here))
  (define (add-writer! name title run)      ; what is run when the file is chosen
    (register! 'command name
               (make-command name run #:title title #:help "Makes the file that was chosen." #:repeatable? #f #:applies in-note? #:arguments (list (make-argument 'file file-to-write-type)))
               #:scope here))
  (add! 'export-as-word "Export as &Word\u2026" "Saves the note as a Word document, for somebody who works in Word. The note stays as it is."
        (lambda (ctx) (run-named-command 'choose-new-file ctx (string-append (name-now ctx) ".docx") "Export as Word" "Word file" 'write-word-file)) 40 5)
  (add! 'export-as-web-page "Export as Web Pa&ge\u2026" "Saves the note as one web page with its pictures in it, which any browser opens. The note stays as it is."
        (lambda (ctx) (run-named-command 'choose-new-file ctx (string-append (name-now ctx) ".html") "Export as Web Page" "web page file" 'write-web-page)) 40 6)
  (add! 'save-with-results "Save a Copy with Res&ults\u2026"
        "Saves a copy of this note in which each view is a plain table with what it shows now, for somebody who does not have your notes."
        (lambda (ctx) (run-named-command 'choose-new-file ctx (string-append (or (note-name ctx) "Note") " with results.md") "Save a Copy with Results" "copy" 'write-with-results)) 30 60)
  (add-writer! 'write-word-file "Write a Word File" write-word)
  (add-writer! 'write-web-page "Write a Web Page" write-web)
  (add-writer! 'write-with-results "Write a Copy with Results" write-results))

(define (name-now ctx) (or (note-name ctx) "Untitled"))
(define (file-called file) (last (regexp-split #rx"[/\\\\]" (cadr (grant-request file)))))

;; make: is given nothing, and gives the bytes and the end of the sentence that says that they are written, or a sentence that says why there are none. what: as in "The Word file".
(define (write-made! file what make)
  (define (told-of-failure done) (lambda (e) (log-warning (exn-message e)) (tell-person! (format "~a was not ~a. ~a" what done (exn-message e)))))
  (void (start-work
    (lambda ()
      (define made (with-handlers ([exn:fail? (lambda (e) ((told-of-failure "made") e) #f)]) (make)))
      (cond
        [(pair? made)
         (with-handlers ([exn:fail? (told-of-failure "written")])
           (file-write! file (car made))
           (tell-person! #:level 'info (format "\u201C~a\u201D ~a." (file-called file) (cdr made))))]
        [made (tell-person! made)])))))

;; ---- Word and the web -------------------------------------------------------------------------------

(define (write-word ctx file)
  (define-values (text title pictures-of) (values (whole-text ctx) (note-name ctx) (note-pictures ctx)))
  (write-made! file "The Word file"
    (lambda ()
      (define template (word-template))       ; its name, and it or why it cannot be used
      (if (and template (string? (cdr template)))
          (format "The Word file was not made. The template \u201C~a\u201D cannot be used. ~a Choose another one, or none, in Settings, under Notes." (car template) (cdr template))
          (written (exported text title pictures-of (lambda (whole pictures drawn) (note->word whole #:title title #:template (and template (cdr template)) #:pictures pictures #:drawn drawn)))
                   "The Word file" (if template (format " with the template \u201C~a\u201D" (car template)) ""))))))
(define (write-web ctx file)
  (define-values (text title pictures-of) (values (whole-text ctx) (name-now ctx) (note-pictures ctx)))
  (write-made! file "The web page"
    (lambda () (written (exported text title pictures-of (lambda (whole pictures drawn) (note->web whole #:title title #:pictures pictures #:drawn drawn))) "The web page" ""))))

(define (exported text title pictures-of write)
  (define whole (text-with-results text title))
  (write whole (pictures-of whole) (drawn-blocks whole)))
(define (written made what with)
  (if (pair? made) (cons (car made) (string-append "is written" with (without (cdr made)))) (format "~a was not made. ~a" what made)))
(define (without missing)
  (cond [(null? missing) ""]
        [(null? (rest missing)) (format ", without the picture \u201C~a\u201D, which cannot be read" (first missing))]
        [else (format ", without ~a pictures that cannot be read, such as \u201C~a\u201D" (length missing) (first missing))]))

;; Charts and diagrams are pictures there: where the block starts -> the picture and what it says, or a sentence that says why there is none.
(define finer 3)                ; how many pixels one has for each that it is wide, so that it is sharp on paper
(define (tree-of text) (md:parse-document text #:extensions md:all-extensions))
(define (drawn-blocks text)
  (define blocks (md:document-children (tree-of text)))
  (for*/hash ([b (in-list (blocks-in blocks))] [its (in-value (drawn-block text blocks b))] #:when its) (values (md:block-start b) its)))
(define (drawn-block text blocks b)
  (cond [(chart-block? b)
         (define c (chart-of text blocks b))
         (if (string? c) c (let-values ([(w h) (chart-extent)]) (cons (as-picture w h (lambda (g) (draw-chart! g c w h))) (chart-words c))))]
        [(and (md:code-block? b) (diagram-of text b))
         => (lambda (f) (let* ([d (diagram-drawing f)] [w (drawing-w d)]) (cons (as-picture w (drawing-h d) (lambda (g) (draw-diagram! g d w))) (flowchart-words f))))]
        [else #f]))
(define (as-picture wide high draw!)
  (define-values (w h) (values (max 1 (inexact->exact (ceiling wide))) (max 1 (inexact->exact (ceiling high)))))
  (word-picture (write-picture (render-picture w h draw! #:scale finer) 'png) w h))

;; ---- the answers of the views -----------------------------------------------------------------------

(define (write-results ctx file)
  (define-values (text title) (values (whole-text ctx) (note-name ctx)))
  (write-made! file "The copy" (lambda () (cons (string->bytes/utf-8 (text-with-results text title)) "has the note with its results as they are now"))))

;; title: of the note, for a view that asks for what is about it.
(define (text-with-results text title)
  (define views
    (if (regexp-match? #rx"(?i:```|~~~)" text) (filter view-block? (blocks-in (md:document-children (tree-of text)))) '()))
  (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
  ;; from the last, so that the places of those before it stay
  (for/fold ([made text]) ([b (in-list (reverse views))])
    (define-values (from to) (values (md:block-start b) (md:block-end b)))
    (string-append (substring made 0 from) (results (view-answer (view-words text b) title) break) (if (regexp-match? #rx"\n$" (substring text from to)) break "") (substring made to))))

(define (results a break)
  (cond
    [(string? a) (string-append "*This list could not be made: " (regexp-replace* #px"[*_`\\[\\]<>\\\\]" a "\\\\&") "*")]
    [(null? (answer-groups a)) "*Nothing found*"]
    [else
     (define shown (remove-duplicates (append-map (lambda (g) (map row-record (group-rows g))) (answer-groups a)) eq?))
     (define hidden (- (answer-found a) (length shown)))
     (string-append (answer-table a #:line-break break) (if (positive? hidden) (format "~a~a*\u2026 and ~a more*" break break hidden) ""))]))
