#lang racket/base
;; The racket/gui leak behind the Windows crash of 2026-12-21, reduced to racket/gui alone (no Rackmac): a menu% that
;; is removed from its bar keeps its native menu (racket/gui calls RemoveMenu, never DestroyMenu), so each one made and
;; dropped costs a USER handle for the life of the process, and Windows stops a process at 10,000. Rackmac no longer
;; makes menus it throws away (frame.rkt, menu-model.rkt); this shows whether racket/gui itself still leaks, for the
;; upstream report. CI's windows job runs it and prints the counts; it never fails the job. Elsewhere it says so.
;;   racket tools/win-menu-leak.rkt [N]
(require racket/class racket/gui/base ffi/unsafe)

(module+ main
  (define n (let ([args (current-command-line-arguments)])
              (if (positive? (vector-length args)) (string->number (vector-ref args 0)) 2000)))
  (cond
    [(not (eq? (system-type) 'windows)) (printf "win-menu-leak: Windows only\n")]
    [else
     (define process ((get-ffi-obj "GetCurrentProcess" (ffi-lib "kernel32") (_fun -> _pointer))))
     (define resources (get-ffi-obj "GetGuiResources" (ffi-lib "user32") (_fun _pointer _uint32 -> _uint32)))
     (define (user) (resources process 1))
     (define f (new frame% [label "win-menu-leak"]))
     (define bar (new menu-bar% [parent f]))
     (define start (user))
     (for ([_ (in-range n)])
       (define m (new menu% [label "Menu"] [parent bar]))
       (new menu-item% [label "Item"] [parent m] [callback void])
       (send m delete))
     (collect-garbage) (collect-garbage)
     (define end (user))
     (printf "win-menu-leak: USER handles ~a before, ~a after ~a menus made and deleted (~a leaked per menu)\n"
             start end n (exact->inexact (/ (- end start) n)))]))
