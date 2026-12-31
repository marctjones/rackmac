#lang racket/base
;; The files of the pictures that a note names, as another program can show them: for a Word file, a web page (note-copies.rkt) and slides (markdown-slides.rkt).
(require racket/contract/base racket/match
         (only-in "../rally/rally/draw.rkt" write-picture) (only-in "../rackmac-notes/word.rkt" word-picture word-picture?)
         (only-in "links.rkt" link-place) (only-in "picture-head.rkt" jpeg-turn) (only-in "picture-change.rkt" no-change) (only-in "picture-made.rkt" changed-file) "shown-picture.rkt"
         (only-in "text-picture.rkt" names-local-picture?))
(provide
 (contract-out
  ;; target: as the note writes it. path: the note's file, or #f. For a thread of the kernel's, with no other work of Rally's beside it.
  [note-picture (-> string? (or/c #f path?) (or/c #f word-picture?))]
  [note-picture-file (-> string? (or/c #f path?) (or/c #f path?))]))

(define (note-picture-file target path)
  (match (and (names-local-picture? target) (link-place target path))
    [(list 'path file _) (if (path? file) file (string->path file))]
    [_ #f]))
(define most-bytes (* 100 1024 1024))
;; A picture's file as Word shows it, or #f. Word knows no SVG drawing, or not every Word does, and it does not turn a photo as its camera says.
(define (note-picture target path)
  (match (and (names-local-picture? target) (link-place target path))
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
