#lang racket/base
;; What a note is written as in another format, and read from (rackmac #613, #902), for the Markdown part (rackmac/markdown), which has the commands and says what goes into the file
;; (rackmac-parts/markdown/exports.rkt, imports.rkt). rackmac-notes/ makes the formats; here is what a part cannot do: the files of the pictures, the template that the person chose, and
;; the work that takes long, which is done away from the window's thread and is not counted as the part's.
(require racket/contract/base racket/file racket/match racket/path
         (only-in "../rally/rally/main.rkt" call-soon choose-file) (only-in "../rally/rally/draw.rkt" write-picture)
         (only-in "../rally/rally/platform/paper.rkt" default-paper-size paper-size-height paper-size-width)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/index.rkt" document-images)
         (only-in "../rackmac-notes/view-query.rkt" answer?) (only-in "docx.rkt" chart-shown drawing-shown format-of-file other-format->docx)
         "elsewhere.rkt" "entries.rkt" "exporting.rkt" "late.rkt" "links.rkt" (only-in "brought-in.rkt" assets-folder path->target) (only-in "note-views.rkt" ask-notes!) (only-in "old-office.rkt" old-doc->docx)
         (only-in "photo.rkt" jpeg-turn) (only-in "picture-change.rkt" no-change) (only-in "picture-made.rkt" changed-file) (only-in "settings.rkt" set-setting! setting-now)
         "shown-picture.rkt" (only-in "text-picture.rkt" names-local-picture?))
(require-late "../rackmac-docx/main.rkt" docx? open-docx)
(require-late "../rackmac-notes/from-word.rkt" docx->note)
(require-late "../rackmac-notes/web.rkt" note->web-page)
(require-late "../rackmac-notes/word.rkt" note->docx template-refused word-picture word-picture?)
(provide word-picture word-picture?       ; bytes of a PNG, JPEG, GIF or BMP, and how wide and high it is shown
         (contract-out
          [note-name (-> context? (or/c #f string?))]                ; of the note of a context, as its file is called, without the ending; #f for one that is in no file
          ;; What gives the pictures that a note names, by their targets: a procedure of its text, for a thread of the caller's. The files are those that the note of the context shows.
          [note-pictures (-> context? (-> string? (hash/c string? word-picture?)))]
          ;; The answer of a view, given what it asks and the title of its note, or a sentence that says why there is none. It waits for the notes to be read, so not for a command.
          [view-answer (-> string? (or/c #f string?) (or/c answer? string?))]
          ;; The Word file or the web page of a note, and the targets of the pictures that are not in it; or a sentence that says why there is none. text: the note's. drawn: for blocks that show
          ;; as something else, such as a chart, by where they start: a picture and what it says, or a sentence that says why it cannot be drawn.
          [note->word (->* (string?) (#:title (or/c #f string?) #:template (or/c #f docx?) #:pictures pictures/c #:drawn drawn/c) made/c)]
          [note->web (->* (string? #:title string?) (#:pictures pictures/c #:drawn drawn/c) made/c)]
          [word-template (-> (or/c #f (cons/c string? (or/c string? docx?))))]       ; the name of the one that is chosen in Settings, and it, or a sentence that says why it cannot be used
          ;; The .docx document in the bytes of a .docx, .odt, .rtf or .doc file, or a sentence that says why it cannot be read.
          [document-in-bytes (-> bytes? (or/c string? bytes?))]
          ;; What a note in this new file has in it, its pictures, each the name of a file in the folder beside it and the bytes, and what is left out, in words; or a sentence.
          [document->note (-> bytes? grant? (or/c string? (list/c string? (listof (cons/c string? bytes?)) (listof string?))))]))
(define (tree-of text) (md:parse-document text #:extensions md:all-extensions))
(define pictures/c (hash/c string? word-picture?))
(define drawn/c (hash/c exact-nonnegative-integer? (or/c string? (cons/c word-picture? string?))))
(define made/c (or/c string? (cons/c bytes? (listof string?))))

(define (path-of ctx) (let ([source (document-record-source (context-record ctx))]) (and (path? source) source)))
(define note-name (kernels-own (lambda (ctx) (and (path-of ctx) (title-of (context-record ctx))))))
(define view-answer
  (kernels-own (lambda (words title)
                 (define answer (make-channel))
                 (call-soon (lambda () (ask-notes! words title (lambda (a) (void (thread (lambda () (channel-put answer a))))))))
                 (channel-get answer))))

;; ---- pictures for a file ----------------------------------------------------------------------------

(define (note-pictures ctx)
  (define path (path-of ctx))
  (kernels-own
   (lambda (text)
     (define all
       (elsewhere 'read-pictures #:parallel? #f      ; Rally draws one thing at a time
         (lambda ()
           (for*/hash ([i (in-list (document-images (tree-of text)))] [target (in-value (md:image-dest i))] #:when (names-local-picture? target) [its (in-value (read-for-word target path))] #:when its)
             (values target its)))))
     (if (hash? all) all (hash)))))

(define most-bytes (* 100 1024 1024))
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

(define word-template
  (kernels-own (lambda ()
                 (define its (setting-now 'notes.word-template))
                 (and (not (string=? its "")) (let ([path (string->path its)]) (cons (name-of path) (template-in path)))))))

;; ---- the files ---------------------------------------------------------------------------------------

(define (picked pictures) (lambda (target) (hash-ref pictures target #f)))
(define (of-block drawn) (lambda (b) (hash-ref drawn (md:block-start b) #f)))
(define note->word
  (kernels-own
   (lambda (text #:title [title #f] #:template [template #f] #:pictures [pictures (hash)] #:drawn [drawn (hasheqv)])
     (define paper (default-paper-size))
     (elsewhere 'write-word
       (lambda ()
         (call-with-values
          (lambda () (note->docx (tree-of text) #:title title #:template template #:paper (cons (paper-size-width paper) (paper-size-height paper)) #:picture (picked pictures) #:drawn (of-block drawn)))
          cons))))))
(define note->web
  (kernels-own
   (lambda (text #:title title #:pictures [pictures (hash)] #:drawn [drawn (hasheqv)])
     (elsewhere 'write-web-page
       (lambda ()
         (define-values (page missing) (note->web-page (tree-of text) #:title title #:picture (picked pictures) #:drawn (of-block drawn)))
         (cons (string->bytes/utf-8 page) missing))))))

;; ---- a note of a document ---------------------------------------------------------------------------

(define document-in-bytes
  (kernels-own
   (lambda (bytes)
     (elsewhere 'read-word
       (lambda ()
         (define made
           (cond [(format-of-file bytes) => (lambda (format) (other-format->docx format bytes))]
                 [(regexp-match? #rx#"^\320\317\21\340" bytes) (old-doc->docx bytes)]
                 [else bytes]))
         (unless (string? made) (void (open-docx made)))      ; fails for one that is damaged
         made)))))

;; The ending for the bytes of a picture that a note shows as they are, or #f.
(define (ending-of bytes)
  (for/first ([k (in-list '((#rx#"^\211PNG\r\n\32\n" . ".png") (#rx#"^\377\330\377" . ".jpg") (#rx#"^GIF8[79]a" . ".gif") (#rx#"^BM" . ".bmp")))] #:when (regexp-match? (car k) bytes)) (cdr k)))
(define widest 640)                ; of a chart or a drawing, in pixels, and how high at most
(define tallest 900)
(define finer 2)

(define document->note
  (kernels-own
   (lambda (bytes file)
     (define made (docx->note-files bytes (string->path (cadr (grant-request file)))))
     (if (string? made)
         made
         (match-let ([(list text files lost) made])
           (list text (for/list ([f (in-list files)]) (cons (name-of (car f)) (cdr f))) lost))))))
(define (docx->note-files bytes note)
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
      (define-values (text lost) (docx->note (open-docx bytes) #:picture picture))
      (list text (reverse files) lost))))
