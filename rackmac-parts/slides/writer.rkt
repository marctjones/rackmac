#lang rackmac/part
;; Words that a person is typing into a slide or its notes. They are put into the document when the typing pauses and when the field is left. The file is read
;; again after each change, in the background, so what comes back may be what was there a moment ago: that must not undo what is being typed.
(require racket/list rackmac/elements)
(provide make-writer writer-words writer-target writer-open! writer-typed! writer-flush! writer-read!)

(define pause-ms 400)
;; words: a signal, what the field shows. target: what they are the words of, as commit! takes it, or #f. old: what the document has; sent: what it was
;; given since it was read last. left: the target that was open before, with its sent, or #f. commit!: (target old new above) -> 'done, 'running, or something else when it was not done.
(struct writer (words commit! [target #:mutable] [old #:mutable] [sent #:mutable] [left #:mutable] [cancel #:mutable]))
(define (make-writer commit!) (writer (signal "") commit! #f "" '() #f void))

(define (writer-open! w target words)
  (writer-flush! w)
  (when (writer-target w) (set-writer-left! w (cons (writer-target w) (writer-sent w))))
  (set-writer-target! w target)
  (known! w words)
  ;; the same words opened again: the file may still be read as it was before what was typed in them
  (when (and target (writer-left w) (equal? target (car (writer-left w)))) (set-writer-sent! w (remove* (list words) (cdr (writer-left w)))))
  (signal-set! (writer-words w) words))
(define (known! w words)
  (set-writer-old! w words)
  (set-writer-sent! w '()))

;; above: where a line begins that Return was pressed at the start of, or #f (edit.rkt). That is only known now, so such a change does not wait.
(define (writer-typed! w s [above #f])
  (signal-set! (writer-words w) s)
  ((writer-cancel w))
  (if above
      (writer-flush! w above)
      (set-writer-cancel! w (call-after pause-ms (lambda () (writer-flush! w))))))

;; Whether everything that was typed is in the document now.
(define (writer-flush! w [above #f])
  ((writer-cancel w))
  (set-writer-cancel! w void)
  (define-values (old new) (values (writer-old w) (signal-peek (writer-words w))))
  (cond
    [(and (writer-target w) (not (string=? old new)))
     (define outcome ((writer-commit! w) (writer-target w) old new above))
     (cond [(memq outcome '(done running))
            (set-writer-sent! w (cons old (writer-sent w)))
            (set-writer-old! w new)]
           ;; the person was told why
           [else (signal-set! (writer-words w) old)])
     (eq? outcome 'done)]
    [else #t]))

;; The document was read again, and has these words.
(define (writer-read! w words)
  (define typing? (not (string=? (writer-old w) (signal-peek (writer-words w)))))
  (cond [(string=? words (writer-old w)) (set-writer-sent! w '())]
        [(member words (writer-sent w)) (void)]          ; from before a change that is on its way
        [else
         (known! w words)
         (unless typing? (signal-set! (writer-words w) words))]))
