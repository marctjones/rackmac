#lang racket/base
;; When an earlier version of a file is kept, and whether (rackmac #847). files.rkt says of every Save what the file had and what it has now; the rest is
;; done in the background, by one thread and in that order, so that Save does not wait for it. A version that cannot be kept is logged, and the Save stands.
;;
;; The person can turn it off everywhere, by a setting, or for a file or all in a folder. Those are in a list of their own, since the setting `document` scope ends
;; with the run. What people do with the versions is in version-commands.rkt.
(require racket/contract/base racket/file racket/list
         "../rackmac-kernel/main.rkt" "application.rkt" "settings.rkt" "version-store.rkt")
(provide
 (contract-out
  [kept-versions store?]
  [too-large (-> exact-nonnegative-integer?)]             ; a file of more bytes has no versions
  [keeps-versions? (-> path? boolean?)]
  ;; After a Save. before: what the file had, with its time, or #f.
  [saved! (-> path? (or/c #f (cons/c bytes? exact-integer?)) bytes? void?)]
  ;; Before a file is written for the first time: what it is then stays for good. It is on the disk when this returns, and raises when that cannot be. Nothing
  ;; is kept of a file whose versions are off.
  [keep-original! (-> path? bytes? void?)]
  [file-moved! (-> path? path? void?)]
  [finish-keeping! (-> void?)]                              ; returns when what was saved until now is kept, or after ten seconds
  [thin-out-versions! (-> void?)]                           ; in the background
  ;; Files and folders without versions.
  [versions-off (-> (listof path?))]
  [turn-versions-off! (-> path? void?)]
  [turn-versions-on! (-> path? void?)]                      ; for one of them
  [off-because-of (-> path? (or/c #f path?))]               ; which of them the file is, or is in
  ;; proc: is told the file whose versions are others now, or #f for any, on the thread that changed them.
  [on-versions-changed! (-> (-> (or/c #f path?) any) void?)]
  [versions-changed! (-> (or/c #f path?) void?)]))

(define kept-versions (open-store (build-path (data-folder) "versions")))

(define (declare! name contract default doc) (void (register! 'setting name (make-setting-spec name contract default #:doc doc #:scopes '(everywhere)))))
(declare! 'versions.keep boolean? #t "Whether earlier versions of your documents are kept when you save.")
(declare! 'versions.days (integer-in 1 3650) 365 "How many days an earlier version without a name stays.")
(declare! 'versions.megabytes (integer-in 10 100000) 500 "How much room all earlier versions may take, in megabytes.")
(define (room) (* 1000000 (setting-now 'versions.megabytes)))
(define (too-large) (quotient (room) 10))     ; so that one file cannot push out all the others

;; ---- off for some -----------------------------------------------------------------------------------------

(define off-file (build-path (data-folder) "versions-off.rktd"))
(define (read-off)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a was not read: ~a" off-file (exn-message e)) '())])
    (define d (if (file-exists? off-file) (call-with-input-file off-file read) '(rackmac-versions-off 1)))
    (map bytes->path (cddr d))))
(define off (read-off))
(define (versions-off) off)
(define (set-off! paths)
  (define out (open-output-bytes))
  (write (list* 'rackmac-versions-off 1 (map path->bytes paths)) out)
  (make-parent-directory* off-file)
  (write-whole-file! off-file (get-output-bytes out))
  (set! off paths))
(define (turn-versions-off! path) (unless (member path off) (set-off! (cons path off))) (versions-changed! #f))
(define (turn-versions-on! path) (set-off! (remove path off)) (versions-changed! #f))
(define (off-because-of path) (findf (lambda (o) (in-folder? path o)) off))
(define (keeps-versions? path) (and (setting-now 'versions.keep) (not (off-because-of path))))

;; ---- in the background ------------------------------------------------------------------------------------

(define worker
  (thread (lambda ()
            (let loop ()
              (define job (thread-receive))
              (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: an earlier version was not kept: ~a" (exn-message e)))]) (job))
              (loop)))))
(define (later! job) (void (thread-send worker job)))
(define (finish-keeping!)
  (define done (make-semaphore))
  (later! (lambda () (semaphore-post done)))
  (void (sync/timeout 10 done)))

(define listeners '())
(define (on-versions-changed! proc) (set! listeners (cons proc listeners)))
(define (versions-changed! path) (for ([l (in-list listeners)]) (l path)))

(define (saved! path before now)
  (define when-saved (current-seconds))
  (when (<= (bytes-length now) (too-large))
    (later! (lambda ()
              (define had? (and before (<= 1 (bytes-length (car before)) (too-large)) (keep-version! kept-versions path (car before) #:time (cdr before))))
              (when (or (keep-version! kept-versions path now #:time when-saved) had?)
                (thin! path)
                (versions-changed! path))))))
(define (keep-original! path bytes)
  (when (keeps-versions? path)
    (define time (if (file-exists? path) (file-or-directory-modify-seconds path) (current-seconds)))
    (when (keep-version! kept-versions path bytes #:time time #:original? #t #:sure? #t) (versions-changed! path))))

(define (thin! [only #f]) (thin-out! kept-versions #:only only #:now (current-seconds) #:days (setting-now 'versions.days) #:bytes (room)))
(define (thin-out-versions!) (later! thin!))

(define (file-moved! old new)
  (finish-keeping!)
  (when (member old off) (set-off! (cons new (remove old off))))
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the earlier versions of ~a were not moved: ~a" old (exn-message e)))])
    (move-versions! kept-versions old new))
  (versions-changed! new))
