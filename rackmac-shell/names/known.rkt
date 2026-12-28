#lang racket/base
;; What the libraries that a program can name export, and what is written about each name: for those that a part may require, from what this Rackmac offers and
;; its manuals; for Racket's, from a file that was made from Racket's documentation (tools/racket-names.rkt).
;;
;; All of it is read when it is first asked for. A thread of its own does that, since whoever asks while a person types can be stopped at any moment.
(require (for-label "manuals.rkt")   ; so that it is compiled, and is in the application
         racket/contract/base racket/list racket/runtime-path (only-in "../../rackmac-kernel/window.rkt" every-name-for-parts))
(provide (contract-out
          [library-names (-> symbol? (listof string?))]                              ; '() for one that is not known
          [name-entry (-> symbol? string? (or/c #f (cons/c string? string?)))]))     ; how it is used, and what it does

(define-runtime-path rackets-file "racket.rktd")
(define-runtime-path manuals "manuals.rkt")
(define-namespace-anchor here)

;; names: library -> the names. ours, rallys, rackets: name -> (cons use words)
(struct known (names ours rallys rackets))
(define (read-all)
  (define rackets (call-with-input-file rackets-file read))
  (define-values (exports uses) (values (cdr (assq 'exports rackets)) (cdr (assq 'uses rackets))))
  (define (manual name) (parameterize ([current-namespace (namespace-anchor->empty-namespace here)]) (dynamic-require manuals name)))
  (known (for/hasheq ([l (in-sequences (in-list exports) (in-hash-pairs (every-name-for-parts)))]) (values (car l) (map symbol->string (cdr l))))
         (manual 'ours) (manual 'rallys)
         (for/hasheq ([u (in-list uses)]) (values (first u) (cons (second u) "")))))

(define-values (asked ready) (values (make-semaphore) (make-semaphore)))
(define kept (known (hasheq) (hasheq) (hasheq) (hasheq)))
(void (thread (lambda ()
                (semaphore-wait asked)
                (with-handlers ([exn:fail? (lambda (e) (log-error "rackmac: the names of the libraries: ~a" (exn-message e)))]) (set! kept (read-all)))
                (semaphore-post ready))))
(define (all)
  (unless (sync/timeout 0 (semaphore-peek-evt ready)) (semaphore-post asked) (sync (semaphore-peek-evt ready)))
  kept)

(define (library-names library) (hash-ref (known-names (all)) library '()))
(define (name-entry library name)
  (define now (all))
  (define tables
    (cond [(eq? library 'rackmac/part) (list (known-ours now) (known-rackets now))]
          [(regexp-match? #rx"^rackmac/" (symbol->string library)) (list (known-ours now) (known-rallys now))]
          [else (list (known-rackets now))]))
  (for/or ([table (in-list tables)]) (hash-ref table (string->symbol name) #f)))
