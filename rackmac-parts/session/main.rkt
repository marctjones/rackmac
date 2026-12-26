#lang rackmac/part
;; Which of the open files the next start brings back, and where in them the person was: all, as they were. A part in its place
;; can leave some out or have them begin elsewhere. It names none that the window did not name, so it opens nothing by itself.
(provide start)

(define (start _grants)
  (provide-service! 'session
                    #:keep (lambda (places) places)
                    #:bring-back (lambda (places) places)))
