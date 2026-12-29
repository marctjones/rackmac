#lang racket/base
;; `(require rackmac/notes)` in a part with (notes names): the names that a link in a note can lead to. It gives names and headings, and never a path or a text.
;; Every view is that of the document that the link is in. In a document without a file there are none.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" signal-peek)
         (only-in "../rally/rally/documents.rkt" document-path document-set-ref)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-markdown/headings.rkt" doc-heading-text document-headings)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "brought-in.rkt" path->target) "files.rkt" (only-in "folders.rkt" listed-notes) "links.rkt")
(provide (contract-out
          [note-names (->* (any/c) (#:beside? any/c) (listof string?))]         ; beside?: only those in the same folder, and else first those, and then those in the folders of notes
          [note-headings (-> any/c string? (listof string?))]                   ; of the note with this name, in any case of letters
          [file-target (-> any/c string? (or/c #f string?))]                    ; for a file in the same folder, by its name: what a link to it says
          [link-refusal (-> any/c string? (or/c #f string?))]))                 ; why Rackmac would not open a link that says this, in words

(define (path-of view)
  (define p (and (exact-positive-integer? view) (signal-peek (document-path (document-set-ref files view)))))
  (and p (if (path? p) p (string->path p))))

(define name-of-note #px"^([^.].*)[.](?i:md)$")
(define (names-beside path)
  (with-handlers ([exn:fail:filesystem? (lambda (_) '())])
    (for*/list ([p (in-list (directory-list (path-only path)))]
                [m (in-value (regexp-match name-of-note (path->string p)))]
                #:when (and m (not (equal? p (file-name-from-path path)))))
      (second m))))
;; (cons name file) each: the notes beside this one, and those in the added folders, which [[ ]] finds by their name alone (docs/OUTLINE-FORMAT.md, 7).
(define (notes-to-name path)
  (define others
    (for*/list ([p (in-hash-keys (listed-notes))] [m (in-value (regexp-match name-of-note (path->string (file-name-from-path p))))]
                #:when (and m (not (equal? (string->path p) path))))
      (cons (second m) (string->path p))))
  (define beside (for/list ([n (in-list (names-beside path))]) (cons n (build-path (path-only path) (string-append n ".md")))))
  (remove-duplicates (append beside (sort others < #:key (lambda (o) (length (explode-path (cdr o)))))) string-ci=? #:key car))

(define note-names
  (kernels-own (lambda (view #:beside? [beside? #f])
                 (define path (path-of view))
                 (cond [(not path) '()] [beside? (names-beside path)] [else (map car (notes-to-name path))]))))

(define longest-read 2000000)
(define (headings-in file)
  (with-handlers ([exn:fail? (lambda (_) '())])
    (if (<= (file-size file) longest-read)
        (map doc-heading-text (document-headings (md:parse-document (string-replace (bytes->string/utf-8 (file->bytes file) #\?) "\r\n" "\n") #:extensions md:all-extensions)))
        '())))
(define note-headings
  (kernels-own (lambda (view name)
                 (define path (path-of view))
                 (define note (and path (findf (lambda (n) (string-ci=? (car n) name)) (notes-to-name path))))
                 (if note (headings-in (cdr note)) '()))))

(define file-target
  (kernels-own (lambda (view name)
                 (define path (path-of view))
                 (define folder (and path (path-only path)))
                 (and folder (path-string? name) (not (regexp-match? #rx"[/\\\\:]" name)) (file-exists? (build-path folder name)) (path->target (build-path folder name) folder)))))

(define link-refusal
  (kernels-own (lambda (view target)
                 (define place (link-place target (path-of view)))
                 (and (eq? (first place) 'refused) (second place)))))
