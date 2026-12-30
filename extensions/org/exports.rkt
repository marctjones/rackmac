#lang rackmac/part
;; An Org file as somebody without Org should get it: as a Word file, a web page, a Markdown file or one for LaTeX. The person chooses the file first; then it is made beside their typing, and the Org
;; file stays as it is. export.rkt says what goes along; Rackmac makes the Word file and the page, as it does for a note.
(require racket/list racket/string rackmac/markdown rackmac/shell rackmac/text rackmac/characters "export.rkt" "latex.rkt")
(provide add-exports!)

;; read-org: the text of a file -> what was read. here: the scope of Org files. org?: is this context one.
(define (add-exports! read-org here org?)
  (define (add! name title help kind ending order make)
    (define writer (string->symbol (format "org-write-~a" name)))
    (define plain (string-replace (string-replace title "&" "") "\u2026" ""))
    (define command (string->symbol (format "org-export-~a" name)))
    (register! 'command command
               (make-command command (lambda (ctx) (run-named-command 'choose-new-file ctx (string-append (or (note-name ctx) "Untitled") ending) plain kind writer))
                             #:title title #:help help #:repeatable? #f #:applies org?)
               #:scope here)
    (register! 'menu-item command (menu-item command 'file 40 order) #:scope here)
    (register! 'command writer                      ; what is run when the file is chosen
               (make-command writer (lambda (ctx file) (write-made! file kind (make ctx (rope->string (document-text (context-value ctx))))))
                             #:title (string-append "Write a " kind) #:help "Makes the file that was chosen." #:repeatable? #f #:applies org? #:arguments (list (make-argument 'file file-to-write-type)))
               #:scope here))
  (define ((page-maker write) ctx text)
    (define-values (name pictures-of file) (values (or (note-name ctx) "Untitled") (note-pictures ctx) (named-texts ctx)))
    (lambda ()
      (define e (org->markdown (read-org text) named-character #:for 'pages #:file file))
      (define made (write (exported-text e) (or (exported-title e) name) (pictures-of (exported-text e))))
      (if (string? made) made (cons (car made) (append (map in-quotes (cdr made)) (exported-missing e))))))
  (add! 'word "Export as &Word\u2026" "Saves the Org file as a Word document, for somebody who works in Word. The Org file stays as it is, and no code in it is run." "Word file" ".docx" 5
        (page-maker (lambda (text title pictures)
                      (define template (word-template))        ; its name, and it or why it cannot be used
                      (if (and template (string? (cdr template)))
                          (format "The template \u201C~a\u201D cannot be used. ~a Choose another one, or none, in Settings, under Notes." (car template) (cdr template))
                          (note->word text #:title title #:template (and template (cdr template)) #:pictures pictures)))))
  (add! 'web-page "Export as Web Pa&ge\u2026" "Saves the Org file as one web page with its pictures in it, which any browser opens. The Org file stays as it is, and no code in it is run." "web page file" ".html" 6
        (page-maker (lambda (text title pictures) (note->web text #:title title #:pictures pictures))))
  (add! 'markdown "Export as &Markdown\u2026" "Saves the Org file as a Markdown note. The Org file stays as it is, and no code in it is run." "Markdown file" ".md" 7
        (lambda (ctx text)
          (define file (named-texts ctx))
          (lambda ()
            (define e (org->markdown (read-org text) named-character #:file file))
            (cons (string->bytes/utf-8 (exported-text e)) (exported-missing e)))))
  (add! 'latex "Export as &LaTeX\u2026" "Saves the Org file as a document for LaTeX, which makes a PDF file of it with a program of its own. The Org file stays as it is, and no code in it is run." "LaTeX file" ".tex" 8
        (lambda (ctx text)
          (define file (named-texts ctx))
          (lambda ()
            (define e (org->latex (read-org text) named-character #:file file))
            (cons (string->bytes/utf-8 (exported-text e)) (exported-missing e))))))

(define (in-quotes target) (format "the picture \u201C~a\u201D, which cannot be read" target))

;; make: is given nothing, and gives the bytes and what is not in them, or a sentence that says why there are none.
(define (write-made! file kind make)
  (define name (last (regexp-split #rx"[/\\\\]" (cadr (grant-request file)))))
  (define ((told-of-failure done) e) (log-warning (exn-message e)) (tell-person! (format "The ~a was not ~a. ~a" kind done (exn-message e))) #f)
  (void (start-work
    (lambda ()
      (define made (with-handlers ([exn:fail? (told-of-failure "made")]) (make)))
      (cond
        [(pair? made)
         (with-handlers ([exn:fail? (told-of-failure "written")])
           (file-write! file (car made))
           (tell-person! #:level 'info (format "\u201C~a\u201D is written~a." name (without (cdr made)))))]
        [made (tell-person! (format "The ~a was not made. ~a" kind made))])))))
(define (without missing)
  (cond [(null? missing) ""] [(null? (rest missing)) (string-append ", without " (first missing))] [else (format ", without ~a and ~a" (string-join (take missing (sub1 (length missing))) ", ") (last missing))]))
