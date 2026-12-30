#lang racket/base
;; The kernel's file as it is on the disk now (kernel-file.rkt), and the one way to change it.
(require "ambient.rkt" "errors.rkt" "home.rkt" "kernel-file.rkt")
(provide home-kernel-file change-file! only-kernel)

(define (only-kernel who) (when (held? (current-owner)) (raise-refused "~a: ~a may not" who (owner-id (current-owner)))))

(define (kernel-file-path) (home-file (or (current-home) (raise-refused "set-kernel-home! has not said where the kernel's file is"))))
;; As the kernel, since a door asks on the thread of the part that uses it, which may not read the file.
(define (home-kernel-file)
  (call-in-kernel (lambda () (let-values ([(f _problem) (read-kernel-file (kernel-file-path))]) f))))

;; By one thread of the kernel's at a time, which goes on when whoever asked is ended.
(define changing (make-semaphore 1))
(define (change-file! f)
  (define path (kernel-file-path))
  (define outcome (make-channel))
  (define asker (current-thread))
  (define (change)
    (with-handlers ([exn:fail? values])
      (define-values (old _problem) (read-kernel-file path))
      (define new (f old))
      (unless (eq? new old) (write-kernel-file! path new))))
  (call-in-kernel
   (lambda ()
     (thread (lambda ()
               (define result (call-with-semaphore changing change))
               (sync (channel-put-evt outcome result) (thread-dead-evt asker))))))
  (define result (channel-get outcome))
  (when (exn? result) (raise result))
  (void))
