#lang racket/base
;; Import Word Document as a Note: a .docx, .odt, .rtf or .doc file as a new Markdown note (rackmac #613). rackmac-notes/from-word.rkt makes its words; here are the files. The pictures go
;; into a folder beside the note, as those that are dropped into one do; charts and drawings are drawn as pictures. The document stays as it is.
(require racket/contract/base racket/file racket/list racket/match racket/path racket/string
         (only-in "../rally/rally/main.rkt" call-soon choose-file) (only-in "../rally/rally/draw.rkt" write-picture)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-kernel/files.rkt" write-whole-file!)
         (only-in "../rackmac-docx/main.rkt" docx? open-docx) "../rackmac-notes/from-word.rkt"
         (only-in "docx.rkt" chart-shown drawing-shown format-of-file other-format->docx) "elsewhere.rkt" "exporting.rkt" "files.rkt" (only-in "markdown-arrivals.rkt" assets-folder path->target)
         "menus.rkt" (only-in "old-office.rkt" old-doc->docx) (only-in "shown-picture.rkt" read-shown shown-picture-levels with-levels) "workspace.rkt")
(provide add-note-from-word!
         (contract-out
          ;; The document in a file, whichever of these formats it has, or a sentence that says why it cannot be read. For a thread of its own, as the next.
          [word-file->docx (-> path? (or/c string? docx?))]
          ;; What a note at this path has in it, the files of its pictures, and what is left out, in words; or a sentence. Nothing is written.
          [docx->note-files (-> docx? path? (or/c string? (list/c string? (listof (cons/c path? bytes?)) (listof string?))))]))

(define endings #px"(?i:[.](?:docx|docm|dotx|odt|ott|rtf|doc))$")
(define most-bytes (* 500 1024 1024))
(define (word-file->docx path)
  (elsewhere 'read-word
    (lambda ()
      (with-handlers ([exn:fail:filesystem? (lambda (e) (log-warning "rackmac: ~a" (exn-message e)) "The file could not be read.")])
        (cond
          [(> (file-size path) most-bytes) "The file is too large."]
          [else
           (define bytes (file->bytes path))
           (define made
             (cond [(format-of-file bytes) => (lambda (format) (other-format->docx format bytes))]
                   [(regexp-match? #rx#"^\320\317\21\340" bytes) (old-doc->docx bytes)]
                   [else bytes]))
           (if (string? made) made (open-docx made))])))))

;; ---- pictures ---------------------------------------------------------------------------------------

;; The ending for the bytes of a picture that a note shows as they are, or #f.
(define (ending-of bytes)
  (for/first ([k (in-list '((#rx#"^\211PNG\r\n\32\n" . ".png") (#rx#"^\377\330\377" . ".jpg") (#rx#"^GIF8[79]a" . ".gif") (#rx#"^BM" . ".bmp")))] #:when (regexp-match? (car k) bytes)) (cdr k)))
(define widest 640)                ; of a chart or a drawing, in pixels, and how high at most
(define tallest 900)
(define finer 2)

(define (docx->note-files d note)
  (define assets (assets-folder note))
  (define files '())               ; newest first
  (define targets (make-hash))     ; what is in the document -> the target, as one picture can be in it more than once
  (define (kept bytes ending)
    (let next ([n (add1 (length files))])
      (define path (build-path assets (format "Picture ~a~a" n ending)))
      (cond [(or (file-exists? path) (link-exists? path) (assoc path files)) (next (add1 n))]
            [else (set! files (cons (cons path bytes) files)) (path->target path (path-only note))])))
  (define (as-png picture) (kept (write-picture picture 'png) ".png"))
  (define (picture value)
    (match-define (list what label detail) value)
    (define (named target about) (and target (cons target (if (and about (not (string=? about ""))) about label))))
    (with-handlers ([exn:fail? (lambda (e) (log-info "rackmac: a picture is not in a note: ~a" (exn-message e)) #f)])
      (match detail
        [(list _name _width _height _about data 'drawing)
         (match (drawing-shown data widest tallest finer)
           [(list shown _w _h words) (if (eq? what 'text-box) words (named (hash-ref! targets data (lambda () (as-png shown))) words))]
           [_ #f])]
        [(list _part width height about (? bytes? bytes) theme own)
         (define-values (w h) (values (or width 480) (or height 288)))
         (define by (min 1 (/ widest w)))
         (match (chart-shown bytes theme own (* w by) (* h by) finer 4/3)
           [(cons (? values shown) words) (named (hash-ref! targets bytes (lambda () (as-png shown))) (or about words))]
           [_ #f])]
        [(list _part _width _height about (? bytes? bytes))
         (named (hash-ref! targets bytes
                           (lambda () (cond [(ending-of bytes) => (lambda (ending) (kept bytes ending))]
                                            [else (as-png (vector-ref (shown-picture-levels (with-levels (read-shown bytes))) 0))])))
                about)]
        [_ #f])))
  (elsewhere 'write-note #:parallel? #f       ; Rally draws one thing at a time
    (lambda ()
      (define-values (text lost) (docx->note d #:picture picture))
      (list text (reverse files) lost))))

;; ---- the command ------------------------------------------------------------------------------------

(define (name-of path) (path->string (file-name-from-path path)))
(define (off-window work then) (void (thread (lambda () (let ([made (work)]) (call-soon (lambda () (then made))))))))
(define import!
  (kernels-own
   (lambda (path)
     (off-window (lambda () (word-file->docx path))
       (lambda (d)
         (cond
           [(string? d) (tell-export! (format "\u201C~a\u201D was not imported. ~a" (name-of path) d))]
           [else
            (choose-place! (string-append (regexp-replace endings (name-of path) "") ".md") "Save the Note" "note"
              (lambda (to) (off-window (lambda () (docx->note-files d to)) (lambda (made) (write-note! made path to)))))]))))))
(define (write-note! made from to)
  (match made
    [(list text pictures lost)
     (with-handlers ([exn:fail? (lambda (e) (tell-export! (format "The note was not written. ~a" (exn-message e))))])
       (for ([p (in-list pictures)])
         (make-directory* (path-only (car p)))
         (call-with-output-file (car p) #:exists 'error (lambda (out) (void (write-bytes (cdr p) out)))))
       (write-whole-file! to (string->bytes/utf-8 text))
       (void (open-file! to))
       (tell-export! #:level 'info
                     (format "\u201C~a\u201D is made of \u201C~a\u201D~a." (name-of to) (name-of from) (if (null? lost) "" (string-append ", without " (listed lost))))))]
    [why (tell-export! (string-append "The note was not made. " why))]))
(define (listed things)
  (if (null? (rest things)) (first things) (string-append (string-join (drop-right things 1) ", ") " and " (last things))))

(define (add-note-from-word!)
(define-command (import-word)
  #:title "&Import Word Document as a Note\u2026" #:repeatable? #f
  #:help "Makes a Markdown note of a .docx, .odt, .rtf or .doc file, with its headings, lists, tables and pictures. Tracked changes are accepted. The document stays as it is."
  (call-soon
   (lambda ()
     (choose-file #f 'open #:title "Import Word Document"
                  (lambda (paths)
                    (when (pair? paths)
                      (define path (simple-form-path (first paths)))
                      (if (regexp-match? endings (path->string path)) (import! path) (tell-export! "Choose a .docx, .odt, .rtf or .doc file."))))))))
(void (register! 'menu-item 'import-word (menu-item 'import-word 'file 10 40))))
