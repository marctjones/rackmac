#lang racket/base
;; What is in a compound file: racket rackmac-compound/dump.rkt FILE. Each storage and stream with its size, and what could not be read.
(require racket/file "main.rkt")
(module+ main
  (define c (open-compound (file->bytes (vector-ref (current-command-line-arguments) 0))))
  (if (string? c)
      (displayln c)
      (let show ([n (compound-root c)] [indent ""])
        (for ([k (in-list (node-children n))])
          (define problem (and (eq? (node-kind k) 'stream) (with-handlers ([exn:fail:user? exn-message]) (read-stream c k) #f)))
          (printf "~a~s~a~a\n" indent (node-name k) (if (eq? (node-kind k) 'stream) (format " ~a bytes" (node-size k)) "") (if problem (string-append "  " problem) ""))
          (show k (string-append indent "  "))))))
