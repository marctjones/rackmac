#lang racket/base
;; Another program, for a file that is dropped on Rackmac (scenes.rkt): a small window whose whole content is the file to drag. Its argument is
;; the file. It ends when its input does.
(module+ main
  (require "only-on-github.rkt" "../../../rally/rally/main.rkt"
                                (only-in "../../../rally/rally/transfer.rkt" drag drag-data))
  (define path (vector-ref (current-command-line-arguments) 0))
  (void (thread (lambda () (let loop () (unless (eof-object? (read-char)) (loop))) (exit 0))))
  (define (open _paths)
    (void (open-window (text "Drag me" #:grow 1 #:align 'center #:drag (lambda (_x _y) (drag (drag-data #:files (list path)))))
                       #:title "Files to drag" #:width 240 #:height 140)))
  (run-application open #:id "cl.skpt.rackmac.test.peer" #:name "Files" #:one-copy? #f))
