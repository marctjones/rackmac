#lang racket/base
;; Run by the packaged program with --racket (packaged-pictures-test.rkt), with the application's modules: what it decodes, written into the file that RACKMAC_SAID names.
;; tools/package/start.rkt does not say how it was started to a file that it runs so; this does, as it does to Rackmac.
(define app (simplify-path (build-path (car (current-library-collection-paths)) 'up)))
(define (from file name) (dynamic-require (apply build-path app file) name))
(define (variable name) (or (getenv name) (error name "is not set")))
(module+ main
  ((from '("rackmac-shell" "program.rkt") 'run-by!) (string->path (variable "RACKMAC_PROGRAM")) '("--racket") (string->path (variable "RACKMAC_APPLICATION")))
  (from '("rackmac-shell" "pictures-apart.rkt") #f)
  (define (drawing name) (from '("rally" "rally" "draw.rkt") name))
  (define decoded-picture (from '("rackmac-elements" "picture-reading.rkt") 'decoded-picture))
  (define some ((drawing 'pixels->picture) 24 16 (apply bytes-append (for*/list ([y 16] [x 24]) (bytes (* 10 x) (* 15 y) 90 255)))))
  (define png ((drawing 'write-picture) some))
  (define same (equal? (decoded-picture png 1000) some))      ; first, since it takes the longest
  (define its
    (list 'problem ((from '("rackmac-elements" "picture-reading.rkt") 'pictures-apart-problem)) 'same same
          'junk (decoded-picture #"not a picture" 1000) 'too-large (decoded-picture png 10)))
  (call-with-output-file (variable "RACKMAC_SAID") (lambda (out) (write its out))))
