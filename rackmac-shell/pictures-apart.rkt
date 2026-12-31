#lang racket/base
;; Which program decodes pictures (rackmac-elements/picture-reading.rkt); main.rkt requires this, and a test says itself what it wants. Run from its files, Rackmac has Rally start a second
;; Racket. The packaged application starts itself once more: raco rally-bundle's start knows that argument (rally's rally/pictures), and it may read the application's folder alone. Rally
;; cannot find that out here, since Rackmac runs in a namespace of its own (tools/package/start.rkt).
(require "../rackmac-elements/picture-reading.rkt" (only-in "../rally/rally/pictures.rkt" picture-worker)
         (only-in "../rally/rally/main.rkt" call-soon) "../rackmac-kernel/main.rkt" "program.rkt" "workspace.rkt")
(provide take-pictures-apart!)

(define seconds 30)      ; for one picture, more than the largest takes on a slow computer
(define (program)
  (define own (packaged-racket))
  (if own
      (picture-worker #:program (car own) #:arguments '("--rally-picture-worker") #:read (list (application-folder)) #:seconds seconds)
      (picture-worker #:seconds seconds)))
(define (tell! problem)
  (log-warning "rackmac: pictures are decoded in Rackmac itself: ~a" problem)
  (call-soon
   (lambda ()
     (change-workspace!
      (message-change (make-message "Rackmac cannot keep the reading of pictures apart from your files on this system. Open only pictures that you trust." #:level 'warning))))))
(read-pictures-with! program tell!)
