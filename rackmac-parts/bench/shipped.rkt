#lang racket/base
;; Loads the shipped parts as a start does, from source, with a kernel's file of its own that is not there.
(require racket/runtime-path "../../rackmac-kernel/main.rkt")
(provide load-shipped-parts! load-another!)
(define-runtime-path parts-dir "..")
(define (folder-of name) (build-path parts-dir (symbol->string name)))
(define (load-shipped-parts!)
  (set-kernel-home! #:file (build-path (find-system-path 'temp-dir) (format "rackmac-bench-~a" (current-milliseconds)) "kernel.rktd") #:shipped parts-dir)
  (define names '(documents history settings text))
  (define-values (parts _questions) (load-parts! (map folder-of names)))
  (unless (= (length parts) (length names)) (error 'load-shipped-parts! "loaded only ~s of ~s" parts names)))
;; The owner of a second copy, which provides nothing until it is appointed.
(define (load-another! name) (part-owner (load-part! (folder-of name) #:from 'shipped)))
