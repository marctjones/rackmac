#lang racket/base
;; What a person picked in the system's dialog, as a grant for that one file or folder: picking it is the approval.
(require racket/contract/base racket/path "../rackmac-kernel/main.rkt")
(provide (contract-out
          [written-path (-> path-string? string?)]      ; as a grant writes it: complete, and with no slash at the end
          ;; #f when no part may have it: it is Rackmac's own, or its name cannot be written in a grant
          [picked-grant (->* (path-string? (or/c 'file 'folder) (or/c 'read 'read-write)) (#:for (or/c #f owner?)) (or/c #f grant?))]))

(define (written-path path) (path->string (apply build-path (explode-path (simple-form-path path)))))
(define (picked-grant path kind mode #:for [owner #f])
  (define name (string->immutable-string (written-path path)))
  (and (equal? (string->path name) (apply build-path (explode-path (simple-form-path path))))
       (may-be-granted? (string->path name))
       (make-grant (list kind name mode) #:for owner)))
