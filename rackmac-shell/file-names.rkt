#lang racket/base
;; Which names a file may be given: those that macOS, Windows and Linux all allow, since folders of notes are shared among them.
(require racket/contract/base racket/string)
(provide note-endings
         (contract-out [note-name? (-> string? boolean?)]                    ; whether the folders of notes list it as a note
                       [problem-with-name (-> string? (or/c #f string?))]     ; a sentence for the person, or #f when it is a good name
                       [good-name (-> string? (or/c #f string?))]))             ; what is left of one that somebody else chose; #f for nothing

(define note-endings '("md" "markdown" "txt"))
(define (note-name? name) (regexp-match? (pregexp (string-append "(?i:[.](?:" (string-join note-endings "|") "))$")) name))

(define kept-by-windows #px"^(?i:con|prn|aux|nul|com[1-9]|lpt[1-9])(?:[.]|$)")
(define longest 255)                 ; bytes, as Linux counts them; the others allow no less

(define (problem-with-name name)
  (define (no why) (format "\u201C~a\u201D ~a" name why))
  (cond
    [(string=? (string-trim name) "") "It needs a name."]
    [(regexp-match #px"[/\\\\:*?\"<>|]" name) => (lambda (m) (no (format "cannot be the name of a file: it has ~a in it." (car m))))]
    [(regexp-match? #px"[\u0000-\u001F\u007F]" name) "The name has a character in it that cannot be seen."]
    [(string-prefix? name ".") (no "starts with a dot, which would hide it.")]
    [(regexp-match? #px"[. ]$" name) (no "ends with a dot or a space, which Windows does not allow.")]
    [(regexp-match? kept-by-windows name) (no "is a name that Windows keeps for itself.")]
    [(> (bytes-length (string->bytes/utf-8 name)) longest) "The name is too long."]
    [else #f]))

;; For a file from a message or a page, whose name may be made to do harm: without the folders before it, characters that cannot be seen or turn the direction
;; of what follows, and what a system does not allow. Its ending is kept however long it is, since that says what kind of file it is.
(define (good-name name)
  (define seen (list->string (for/list ([c (in-string name)] #:unless (memq (char-general-category c) '(cc cf cs co cn zl zp))) c)))
  (define alone (last-of (regexp-split #rx"[/\\]" seen)))
  (define allowed (regexp-replace* #rx"[:*?\"<>|]" alone "_"))
  (define trimmed (regexp-replace #px"[. ]+$" (regexp-replace #px"^[. ]+" allowed "") ""))
  (define free (if (regexp-match? kept-by-windows trimmed) (string-append "_" trimmed) trimmed))
  (define ending (cadr (regexp-match #px"((?:[.][^.]{1,20})?)$" free)))
  (define short
    (let loop ([stem (substring free 0 (- (string-length free) (string-length ending)))])
      (if (> (+ (string-utf-8-length stem) (string-utf-8-length ending)) (- longest 10)) (loop (substring stem 0 (sub1 (string-length stem)))) (string-append stem ending))))
  (and (not (problem-with-name short)) short))
(define (last-of l) (if (null? (cdr l)) (car l) (last-of (cdr l))))
