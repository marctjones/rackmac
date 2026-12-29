#lang racket/base
;; What the timings of sheets, decks, scrolling and memory share: Rackmac without a window on the screen, in folders of its own that go when it ends, with
;; a stand-in for the system and for its spelling checker, as in the tests; and how times are taken and printed.
(require "../tests/isolated.rkt" "../tests/support.rkt" racket/list
         (only-in "../../rally/rally/main.rkt" signal-peek window-content window-root)
         (only-in "../../rally/rally/documents.rkt" document-save! document-set-close!)
         (only-in "../../rally/rally/element.rkt" element-ancestors element-descendants element-visible? root-focused)
         (only-in "../../rally/rally/test.rkt" run-host-step! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../workspace.rkt" (only-in "../window.rkt" open-shell!))
(provide shell now soon frame! settle! timed row put! open! saved! close! unsaved? value-of the-shown focused complaints file-of)

(start-shell!)
(define shell (open-shell!))
(define now current-inexact-monotonic-milliseconds)
(define (frame!) (window-run-frame! shell))
(define (settle!) (for ([_ 40]) (run-host-step! #:timeout 0.01)) (frame!))
;; Turns the loop until ok? gives something. The two minutes are for what never comes, not a limit on speed.
(define (soon what ok?)
  (define end (+ (now) 120000))
  (let loop ()
    (or (ok?)
        (begin
          (when (> (now) end) (error 'bench "~a did not happen: ~s" what (complaints)))
          (run-host-step! #:timeout 0.001)
          (loop)))))
(define (complaints)
  (remove-duplicates (for/list ([r (in-list (recent-reports 50))] #:unless (eq? (report-level r) 'slow)) (format "~a: ~a" (report-subject r) (report-message r)))))
(define (timed act) (define start (now)) (act) (- (now) start))
(define (row name times)
  (define sorted (sort times <))
  (define (at part) (real->decimal-string (list-ref sorted (min (sub1 (length sorted)) (quotient (* part (length sorted)) 100))) 2))
  (printf "  ~a lowest ~a  50% ~a  99% ~a  of ~a\n" (string-append name (make-string (max 0 (- 34 (string-length name))) #\space)) (at 0) (at 50) (at 99) (length sorted)))

(define (open! path) (or (open-file! path) (error 'bench "~a was not opened: ~s" path (complaints))))
(define (value-of view) (document-record-value (view-record (current-workspace) view)))
(define (saved! view path)
  (define before (file-or-directory-identity path))
  (document-save! (file-of view))
  (soon "Save" (lambda () (not (= before (file-or-directory-identity path))))))
;; Closes one that is saved, or says that it is not.
(define (close! view)
  (when (unsaved? view) (error 'bench "it is not saved"))
  (document-set-close! files view)
  (settle!))
;; The last element in the window that is of this kind and can be seen, or #f.
(define (the-shown is?)
  (for/last ([e (in-list (element-descendants (window-content shell)))] #:when (and (is? e) (element-visible? e) (andmap element-visible? (element-ancestors e)))) e))
(define (focused) (root-focused (window-root shell)))
