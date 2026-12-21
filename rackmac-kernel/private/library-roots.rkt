#lang racket/base
;; Where installed Racket libraries are: what a confined unit may read while it is loaded, beside its own folder.
(require racket/list racket/match (only-in setup/dirs find-config-dir))
(provide library-roots)

(define (library-roots)
  (define link-files (filter path? (current-library-collection-links)))
  (for/list ([p (in-list (append (filter path? (current-library-collection-paths))
                                 (filter complete-path? (filter path? (current-compiled-file-roots)))
                                 link-files
                                 (list (build-path (find-config-dir) "config.rktd"))   ; the resolver reads it
                                 (append-map linked-folders link-files)))])
    (simplify-path (path->complete-path p))))

;; A links file is a list of (name-or-kind folder [version]), each folder relative to the file's own.
(define (linked-folders file)
  (define-values (base _name _dir?) (split-path file))
  (define entries (if (file-exists? file) (with-handlers ([exn:fail? (lambda (_) '())]) (call-with-input-file file read)) '()))
  (for/list ([e (in-list (if (list? entries) entries '()))] #:when (folder-of e)) (path->complete-path (folder-of e) base)))
(define (folder-of e)
  (match e [(list _ (? string? folder) _ ...) (string->path folder)] [(list _ (? bytes? folder) _ ...) (bytes->path folder)] [_ #f]))
