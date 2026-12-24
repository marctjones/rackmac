#lang racket/base
;; Having the disk itself keep what was written (#865). Without it a file that took another's place can be empty after the power
;; failed: its new name may reach the disk before its content does. Racket has no name for this.
(require (rename-in racket/contract/base [-> c->]) ffi/unsafe ffi/unsafe/os-async-channel ffi/unsafe/os-thread ffi/unsafe/port)
(provide
 (contract-out
  ;; what: a port that a file is being written to, or a folder, for the names in it. Raises when the disk does not take a file's
  ;; content. A folder is flushed where the system can do that.
  [flush-to-disk! (c-> (or/c output-port? path?) void?)]))

(define os (system-type 'os))
;; It takes milliseconds, so it is done on a thread of the system's, and Racket goes on meanwhile: hence #:blocking?.
(define-syntax-rule (system-call name library type) (get-ffi-obj name library type (lambda () #f)))
(define fsync (and (not (eq? os 'windows)) (system-call "fsync" #f (_fun #:blocking? #t _int -> _int))))
;; On a Mac fsync leaves the content in the disk's own memory. This has it written, where the volume can: one on a network may not.
(define F_FULLFSYNC 51)
(define fcntl (and (eq? os 'macosx) (system-call "fcntl" #f (_fun #:blocking? #t _int _int -> _int))))
(define FlushFileBuffers
  (and (eq? os 'windows) (system-call "FlushFileBuffers" (ffi-lib "kernel32") (_fun #:blocking? #t _intptr -> _bool))))
(define (flush-now descriptor)
  (cond [FlushFileBuffers (FlushFileBuffers descriptor)]
        [else (or (and fcntl (zero? (fcntl descriptor F_FULLFSYNC))) (zero? (fsync descriptor)))]))
(define (flushed? descriptor)
  (define answer (make-os-async-channel))
  (call-in-os-thread (lambda () (os-async-channel-put answer (flush-now descriptor))))
  (sync answer))

(define (flush-to-disk! what)
  (cond
    [(output-port? what)
     (flush-output what)
     (unless (flushed? (unsafe-port->file-descriptor what))
       (raise (exn:fail:filesystem "The disk did not take the file." (current-continuation-marks))))]
    [open-folder
     (define descriptor (open-folder what 0))   ; for reading
     (unless (negative? descriptor)
       (dynamic-wind void (lambda () (void (flushed? descriptor))) (lambda () (close descriptor))))]))
(define open-folder (and (not (eq? os 'windows)) (system-call "open" #f (_fun #:varargs-after 2 _path _int -> _int))))
(define close (and (not (eq? os 'windows)) (system-call "close" #f (_fun _int -> _int))))
