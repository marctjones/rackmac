#lang racket/base
;; A clock that stands still while the computer sleeps, for the time limits: closing the lid is nobody's slowness (#941). On Linux Racket's own
;; monotonic clock does so; on macOS and Windows that one goes on, so the system is asked for the other.
;; It is asked through Racket's primitives and not through ffi/unsafe: a part shares the modules that the kernel loaded, and that one is not to be among them.
(require (only-in '#%foreign ffi-lib ffi-obj ffi-call _int32 _uint64 _bytes))
(provide awake-ms awake-alarm-evt)

(define CLOCK_UPTIME_RAW 8)   ; <time.h> of macOS

;; Milliseconds since some moment, which count only while the computer is awake.
(define awake-ms
  (case (system-type)
    [(macosx)
     (define nanoseconds (ffi-call (ffi-obj #"clock_gettime_nsec_np" (ffi-lib #f)) (list _int32) _uint64))
     (lambda () (/ (nanoseconds CLOCK_UPTIME_RAW) 1e6))]
    [(windows)
     ;; In units of 100 ns. It moves on with the system's timer, every 16 ms or less.
     (define unbiased! (ffi-call (ffi-obj #"QueryUnbiasedInterruptTime" (ffi-lib "kernel32.dll")) (list _bytes) _int32))
     (lambda ()
       (define units (make-bytes 8))
       (unbiased! units)
       (/ (integer-bytes->integer units #f) 1e4))]
    [else current-inexact-monotonic-milliseconds]))

;; Ready once the computer was awake for so many milliseconds from now. Racket's alarm may ring early, after a sleep, and is then set again.
(define (awake-alarm-evt ms)
  (define end (+ (awake-ms) ms))
  (let again ()
    (define left (- end (awake-ms)))
    (if (positive? left)
        (replace-evt (alarm-evt (+ (current-inexact-monotonic-milliseconds) (max 1 left)) #t) (lambda (_) (again)))
        always-evt)))
