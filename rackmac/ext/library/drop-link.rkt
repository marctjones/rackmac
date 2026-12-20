#lang racket/base
;; Drop a file into a note to link to it (#411 lib-drop-link; docs/UI-DESIGN.md §2.1 Actions:
;; "Drag a file into the editor to insert a link to it"). A file dropped on the open Markdown
;; note's editor canvas inserts a link at the drop point instead of opening: a Library note
;; becomes `[[Title]]` (wiki.rkt's text, which resolves), any other file a relative Markdown link
;; that ⌘-click opens (md-links-open.rkt resolves relative paths against the note's folder). The
;; insert is one undo step. Images stay with #354, and anything dropped outside a note still
;; opens: the handler answers #f and frame.rkt opens the file.
;;
;; frame.rkt cannot require library/ (folders.rkt requires it), so this module registers its
;; handler with `set-file-drop-handler!` when it is loaded (rackmac/app.rkt requires it).
(require racket/class "../../buffer-api.rkt"
         racket/path racket/string racket/list
         "wiki.rkt" "index.rkt" "../../frame.rkt" "../../editor.rkt")
(provide drop-link-text insert-dropped-link!)

(define image-extensions '(#"png" #"jpg" #"jpeg" #"gif" #"bmp" #"tif" #"tiff" #"webp" #"heic" #"svg"))
(define (image-path? p)
  (define ext (path-get-extension p))
  (and ext (member (bytes-downcase (subbytes ext 1)) image-extensions) #t))
(define (bytes-downcase b) (string->bytes/utf-8 (string-downcase (bytes->string/utf-8 b #\?))))
(define (markdown-path? p)
  (define ext (path-get-extension p))
  (and ext (member (bytes-downcase (subbytes ext 1)) '(#"md" #"markdown")) #t))

;; Percent-encodes what would end a Markdown link target early.
(define (encode-target s)
  (regexp-replace* #rx"[ ()<>]" s (lambda (m) (format "%~a" (string-upcase (number->string (char->integer (string-ref m 0)) 16))))))

;; The text to insert for `file` dropped into the note saved at `note-path` (#f if unsaved), or #f
;; when it should not become a link (an image).
(define (drop-link-text note-path file)
  (define f (simplify-path (path->complete-path file)))
  (define note (and (markdown-path? f) (library-index-note f)))
  (cond
    [(image-path? f) #f]
    [note (string-append "[[" (wiki-insert-text note) "]]")]
    [else
     (define name (let-values ([(b n d) (split-path f)]) (path->string n)))
     (define target
       (if note-path
           (let-values ([(base n d) (split-path (path->complete-path note-path))])
             ;; a Markdown link's parts are joined with /, on Windows too (its \ would be an escape)
             (string-join (for/list ([e (in-list (explode-path (find-relative-path (simplify-path base) f)))])
                            (case e [(up) ".."] [(same) "."] [else (path->string e)]))
                          "/"))
           (path->string f)))
     (format "[~a](~a)" name (encode-target target))]))

;; The handler: inserts the link into `b` at `pos` when `b` is a Markdown note and the file is not
;; an image. Returns #t when it did, #f to let the caller open the file.
(define (insert-dropped-link! b path pos)
  (define text (and (memq (send b get-mode) '(markdown-mode)) (not (send b read-only-reason))
                    (drop-link-text (send b get-path) path)))
  (and text
       (begin (call-with-edit-group
               (lambda ()
                 (replace-range! pos pos text b)
                 (set-buffer-selection! (+ pos (string-length text)) (+ pos (string-length text)) b))
               b)
              #t)))

(set-file-drop-handler! insert-dropped-link!)
