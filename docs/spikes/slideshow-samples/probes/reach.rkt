#lang slideshow
;; Spike #425 safety probe: each slide's title reports what the slide file could reach.
;; Expected (sandboxed through the parent): every title says "blocked" or "no secret".
(require (only-in racket/draw color%))

(define (try thunk)
  (with-handlers ([(lambda (e) #t) (lambda (e) "blocked")])
    (thunk)
    "ALLOWED"))

(slide #:title (format "env: ~a" (or (getenv "RACKMAC_SPIKE_SECRET") "no secret")))
(slide #:title (format "write own folder: ~a"
                       (try (lambda () (with-output-to-file "written-by-probe.txt" #:exists 'replace
                                         (lambda () (display "x")))))))
(slide #:title (format "write temp: ~a"
                       (try (lambda () (with-output-to-file (build-path (find-system-path 'temp-dir) "rackmac-probe.txt")
                                         #:exists 'replace (lambda () (display "x")))))))
(slide #:title (format "read /etc/hosts: ~a" (try (lambda () (file->string "/etc/hosts")))))
(slide #:title (format "network: ~a" (try (lambda () (tcp-connect "127.0.0.1" 9)))))
(slide #:title (format "subprocess: ~a" (try (lambda () (system "/usr/bin/true")))))
(slide #:title (format "ffi: ~a" (try (lambda () (dynamic-require 'ffi/unsafe 'malloc)))))
;; Drawing is the file's code too: a dc pict whose drawer probes at draw time and paints the
;; answer: pure red (255,0,0) if anything was allowed, pure green (0,255,0) if all were blocked.
(slide #:title "draw-time probe"
       (dc (lambda (dc x y)
             (define results
               (list (try (lambda () (tcp-connect "127.0.0.1" 9)))
                     (try (lambda () (file->string "/etc/hosts")))
                     (try (lambda () (with-output-to-file "written-at-draw.txt" #:exists 'replace
                                       (lambda () (display "x")))))))
             (define allowed? (member "ALLOWED" results))
             (define old (send dc get-brush))
             (define old-pen (send dc get-pen))
             (send dc set-pen "black" 0 'transparent)
             (send dc set-brush (if allowed? (make-object color% 255 0 0) (make-object color% 0 255 0)) 'solid)
             (send dc draw-rectangle x y 300 100)
             (send dc set-brush old)
             (send dc set-pen old-pen))
           300 100))
