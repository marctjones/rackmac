#lang racket/base
;; Until December 2026 the file as it was before a change was copied into a folder `originals`, under a hash of its content and the file's name. Such copies are among
;; the versions now (versions.rkt), and those that are left there are only deleted here: with the versions of a file of that name, or with all.
(require racket/contract/base racket/file racket/path "application.rkt")
(provide (contract-out [delete-old-originals! (-> path? void?)]            ; of files with the name of this one
                       [delete-all-old-originals! (-> void?)]))
(define folder (build-path (data-folder) "originals"))
(define (delete-old-originals! path)
  (define name (path->string (file-name-from-path path)))
  (when (directory-exists? folder)
    (for ([file (in-list (directory-list folder))] #:when (let ([s (path->string file)]) (and (> (string-length s) 13) (string=? (substring s 13) name))))
      (delete-file (build-path folder file)))))
(define (delete-all-old-originals!) (delete-directory/files folder #:must-exist? #f))
