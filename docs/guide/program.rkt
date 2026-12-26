#lang racket/base
;; Shows a file of the repository in a page, read when the page is built, so that the page and the program are always the same.
(require racket/contract/base racket/file racket/runtime-path racket/string scribble/base scribble/core)
(provide (contract-out [program (-> string? block?)]))   ; the file's path from the repository's own folder

(define-runtime-path root "../..")
(define (program path)
  (nested #:style 'code-inset
          (para (tt path))
          (verbatim (string-trim (file->string (build-path root path)) "\n" #:left? #f))))
