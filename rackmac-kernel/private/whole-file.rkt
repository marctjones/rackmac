#lang racket/base
;; Writing a file so that it is always the old one or the new one, also after the power fails (#865): the content goes to a file
;; beside it, is flushed to the disk, and that file takes its place. Not for parts, which have file-write! and its grant (doors.rkt).
(require racket/file "errors.rkt" "places.rkt" "registry.rkt")
(provide write-whole-file!)

;; A link stays one, and the file it leads to keeps its permissions. One that is only for reading is refused, since putting
;; another in its place would go round that.
(define (write-whole-file! path content)
  (define p (real-place (simplify-path (path->complete-path path))))
  (define bits (and (file-exists? p) (file-or-directory-permissions p 'bits)))
  (when (and bits (not (memq 'write (file-or-directory-permissions p)))) (raise-refused "~a may not be written" p))
  ;; The file beside it is its owner's alone. Windows has no such bits, and takes them from the folder.
  (define wanted (or bits (and (not (eq? (system-type 'os) 'windows)) #o644)))
  (call-with-atomic-output-file p
    (lambda (out beside)
      (write-bytes content out)
      (flush-output out)
      (flush-to-disk! out)
      (when wanted (file-or-directory-permissions beside wanted))))
  (define-values (folder _name _dir?) (split-path p))
  (flush-to-disk! folder))

;; The kernel makes no foreign calls, so this is a door of the program with the window. Without one nothing is flushed.
(define (flush-to-disk! what)
  (define door (newest-entry (current-registry) 'host-door 'flush-to-disk))
  (when door ((entry-value door) what))
  (void))
