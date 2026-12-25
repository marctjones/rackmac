#lang racket/base
;; What somebody does with Rackmac in a real window, and what must then be so (rackmac #970, #971, #972). A scene runs in a thread of its own beside
;; Rackmac's, asks the interface thread for what it looks at, and raises when something is not as it should be.
(require "only-on-github.rkt" "person.rkt" racket/contract/base racket/list racket/path
         (only-in "../../../rally/rally/main.rkt" call-now document-set-close! document-set-ids document-set-ref document-unsaved signal-peek)
         (only-in "../../../rally/rally/platform/paths.rkt" app-dirs-data)
         "../../../rackmac-kernel/main.rkt" "../../files.rkt" "../../parts.rkt" "../../window.rkt" "documents.rkt" "screen.rkt")
(provide (contract-out [play! (-> symbol? void?)]))   ; ends the process: with 0, or with 1 and a picture of what was not as it should be

(define pictures (string->path (or (getenv "RACKMAC_TEST_PICTURES") (error "RACKMAC_TEST_PICTURES names no folder"))))
(define (look! name) (picture! (build-path pictures (string-append name ".png"))))

;; Asks until ok? gives something, which it returns. The minute is for a machine that hangs, not a limit on speed.
(define (until what ok?)
  (define end (+ (current-inexact-monotonic-milliseconds) 60000))
  (let loop ()
    (cond [(call-now ok?)]
          [(> (current-inexact-monotonic-milliseconds) end) (error 'until "waited in vain for ~a" what)]
          [else (sleep 0.05) (loop)])))
(define (check what ok) (unless ok (error 'scene "it is not so that ~a" what)))

;; Rackmac says itself when a start is over: its mark goes two seconds after the window opened (launch.rkt). The first start of a person compiles the
;; parts. The interface thread is not asked before, because the first who does starts it, and that is to be Rackmac.
(define (started!)
  (define mark (build-path (app-dirs-data (folders)) "starting"))
  (define end (+ (current-inexact-monotonic-milliseconds) (* 5 60000)))
  (define (wait what ok?)
    (unless (ok?)
      (when (> (current-inexact-monotonic-milliseconds) end) (error 'started! "waited in vain for ~a" what))
      (sleep 0.05)
      (wait what ok?)))
  (wait "the start to begin" (lambda () (file-exists? mark)))
  (wait "the start to be over" (lambda () (not (file-exists? mark)))))
;; What went wrong. That something took a while says only how busy the machine was.
(define (failures) (for/list ([r (in-list (recent-reports 200))] #:when (memq (report-level r) '(error load-failed))) (report-message r)))

(define scenes (make-hasheq))
(define-syntax-rule (scene name body ...) (hash-set! scenes 'name (lambda () body ...)))

(define (play! name)
  (define status
    (with-handlers ([void (lambda (e)
                            (eprintf "~a: ~a\n" name (if (exn? e) (exn-message e) e))
                            (with-handlers ([void (lambda (e) (eprintf "no picture: ~a\n" e))]) (look! (format "failed-~a" name)))
                            1)])
      (define its (hash-ref scenes name))
      (started!)
      (its)
      (check "nothing was reported as failed" (or (null? (failures)) (error 'reports "~s" (failures))))
      0))
  (exit status))

;; ---- what it looks like -----------------------------------------------------------------------------

(scene show
  (look! "start")
  (for ([path (in-list (write-documents! (build-path person "documents")))])
    (define name (path->string (file-name-from-path path)))
    (printf "~a\n" name)
    (define view (call-now (lambda () (open-file! path))))
    (check (format "~a opened" name) view)
    (sleep 3)                                  ; for a person's eyes: what is computed in the background is drawn
    (look! (regexp-replace* #rx"[. ]" name "-"))
    (check (format "~a is as it was" name) (not (call-now (lambda () (signal-peek (document-unsaved (document-set-ref files view)))))))
    (call-now (lambda () (document-set-close! files view)))))
