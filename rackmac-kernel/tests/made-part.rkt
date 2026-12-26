#lang racket/base
;; A part that a test writes and loads: its forms, in a folder that goes when the test ends.
(require racket/file "../main.rkt")
(provide load-made!)

(define dir (make-temporary-directory "made-parts-~a"))
(void (plumber-add-flush! (current-plumber) (lambda (_) (delete-directory/files dir #:must-exist? #f))))

;; fields: what else its manifest says. All that it asks for is allowed.
(define (load-made! id #:needs [needs '()] #:provides [provides '()] #:limits [its-limits (limits (* 64 1024 1024) 200 400 5000)] . forms)
  (define folder (build-path dir (symbol->string id)))
  (make-directory* folder)
  (write-to-file `(part 1 (id ,id) (provides ,@provides) (needs ,@needs)) (build-path folder "part.rktd") #:exists 'truncate)
  (call-with-output-file (build-path folder "main.rkt") #:exists 'truncate
    (lambda (out)
      (displayln "#lang rackmac/part\n(provide start)" out)
      (for ([f (in-list forms)]) (writeln f out))))
  (define-values (_manifest hash) (read-part-manifest folder))
  (load-part! folder #:limits its-limits #:approval (make-approval hash id (append (for/list ([p (in-list provides)]) (cons 'provide (cdr p))) needs))))
