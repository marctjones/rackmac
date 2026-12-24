#lang racket/base
;; Which names a file may be given: those that macOS, Windows and Linux all allow, since folders of notes are shared among them.
(require racket/contract/base racket/string)
(provide (contract-out [problem-with-name (-> string? (or/c #f string?))]))   ; a sentence for the person, or #f when it is a good name

(define kept-by-windows #px"^(?i:con|prn|aux|nul|com[1-9]|lpt[1-9])(?:[.]|$)")
(define longest 255)                 ; bytes, as Linux counts them; the others allow no less

(define (problem-with-name name)
  (define (no why) (format "\u201C~a\u201D ~a" name why))
  (cond
    [(string=? (string-trim name) "") "A note needs a name."]
    [(regexp-match #px"[/\\\\:*?\"<>|]" name) => (lambda (m) (no (format "cannot be the name of a file: it has ~a in it." (car m))))]
    [(regexp-match? #px"[\u0000-\u001F\u007F]" name) "The name has a character in it that cannot be seen."]
    [(string-prefix? name ".") (no "starts with a dot, which would hide it.")]
    [(regexp-match? #px"[. ]$" name) (no "ends with a dot or a space, which Windows does not allow.")]
    [(regexp-match? kept-by-windows name) (no "is a name that Windows keeps for itself.")]
    [(> (bytes-length (string->bytes/utf-8 name)) longest) "The name is too long."]
    [else #f]))
