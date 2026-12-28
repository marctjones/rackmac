#lang racket/base
;; From an error to its line (rackmac #684): where in the files of a part of the person's something went wrong, and going there.
(require racket/contract/base racket/path (only-in "../rally/rally/main.rkt" call-soon) "../rackmac-kernel/main.rkt" "files.rkt" "workspace.rkt")
(define place/c (cons/c path? exact-positive-integer?))
(provide
 (contract-out
  [error-place (-> path-string? any/c (or/c #f place/c))]     ; the part's folder or its one module, and what was raised, or what error-line said of it: the file and its line
  [report-place (-> report? (or/c #f place/c))]               ; not for one of Rackmac's own parts
  [place-words (-> place/c string?)]
  [place-button (-> place/c string?)]
  [show-error-place! (-> place/c void?)]                      ; from the interface thread
  [bring-shell-with! (-> (-> any) void?)]))                   ; what has the main window in front: window.rkt says it

(define (error-place source e)
  (define at (if (pair? e) e (error-line e)))
  (define file (and at (build-path (if (directory-exists? source) source (or (path-only (path->complete-path source)) (current-directory))) (car at))))
  ;; the part's files may have changed since, also to what is no part
  (define line (and file (file-exists? file) (with-handlers ([exn:fail? (lambda (_) (cdr at))]) (written-line source (car at) (cdr at)))))
  (and line (cons (simplify-path file) line)))
(define (report-place r)
  (define o (report-owner r))
  (define source (or (owner-source o) (report-subject r)))
  (and (memq (owner-from o) '(person installed)) (path-string? source) (error-place source (report-detail r))))

(define (place-words at) (format "~a, line ~a" (file-name-from-path (car at)) (cdr at)))
(define (place-button at) (format "Go to Line ~a" (cdr at)))

;; The file may have changed since: past its end is its last line.
(define bring-shell! void)
(define (bring-shell-with! proc) (set! bring-shell! proc))
(define (show-error-place! at)
  (define view (open-file! (car at)))
  (void (bring-shell!))
  (when view (call-soon (lambda () (void (run-from-window! view 'go-to-line (cdr at)))))))
