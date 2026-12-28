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
  (define wanted (or bits (and (not windows?) #o644)))
  (define-values (folder _name _dir?) (split-path p))
  (define beside (make-temporary-file #:base-dir folder))
  (dynamic-wind
   void
   (lambda ()
     (call-with-output-file beside #:exists 'truncate/replace
       (lambda (out)
         (write-bytes content out)
         (flush-output out)
         (flush-to-disk! out)))
     (when wanted (file-or-directory-permissions beside wanted))
     (take-its-place! beside p))
   (lambda () (when (file-exists? beside) (delete-quietly! beside))))      ; it is there still only when it did not take the place
  (flush-to-disk! folder))

;; In one step, so that there is a file at every moment. Racket's call-with-atomic-output-file gives the old one another name first on Windows. There a file
;; that another program has open cannot be replaced; one that looks for viruses or copies it to the cloud is done soon, so that is tried for a while.
(define longest-wait 2000)     ; milliseconds
(define windows? (eq? (system-type 'os) 'windows))
(define (take-its-place! beside p)
  (define until (+ (current-inexact-monotonic-milliseconds) longest-wait))
  (let again ()
    (define failure (with-handlers ([exn:fail:filesystem? values]) (rename-file-or-directory beside p #t) #f))
    (when failure
      (cond [(not windows?) (raise failure)]
            [(< (current-inexact-monotonic-milliseconds) until) (sleep 0.02) (again)]
            [else (take-its-place-in-two-steps! beside p failure)]))))

;; Some programs that have a file open allow it another name. The old file comes back when the new one still cannot take its place.
(define (take-its-place-in-two-steps! beside p failure)
  (define aside (path-add-extension beside #".old" #"."))
  (parameterize-break #f
    (with-handlers ([exn:fail:filesystem? (lambda (_) (raise (in-use failure p)))]) (rename-file-or-directory p aside))
    (with-handlers ([exn:fail:filesystem? (lambda (e) (rename-file-or-directory aside p) (raise (in-use e p)))]) (rename-file-or-directory beside p))
    (delete-quietly! aside)))

(define (delete-quietly! p) (with-handlers ([exn:fail:filesystem? void]) (delete-file p)))

(define (in-use e p)
  (if (and (file-exists? p) (exn:fail:filesystem:errno? e) (memv (car (exn:fail:filesystem:errno-errno e)) '(5 32)))      ; access denied, sharing violation
      (exn:fail:filesystem "Another program has the file open. Close it there and save again." (exn-continuation-marks e))
      e))

;; The kernel makes no foreign calls, so this is a door of the program with the window. Without one nothing is flushed.
(define (flush-to-disk! what)
  (define door (newest-entry (current-registry) 'host-door 'flush-to-disk))
  (when door ((entry-value door) what))
  (void))
