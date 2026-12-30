#lang racket/base
;; Loading the parts and starting the kernel, for the window and for what is timed without one. views.rkt comes first: it offers what
;; the parts draw with.
(require racket/contract/base racket/list racket/path racket/runtime-path
         "../rackmac-kernel/main.rkt" "offering.rkt" (only-in "views.rkt") (only-in "markdown.rkt") (only-in "in-text.rkt") (only-in "note-names.rkt") (only-in "note-questions.rkt")
         (only-in "derived.rkt") (only-in "pattern-marks.rkt") (only-in "picker.rkt") (only-in "files.rkt") (only-in "session.rkt"))
(provide
 (contract-out
  ;; On the interface thread. Gives a question for each of the person's parts that is not approved.
  [start-parts! (->* (#:file path-string? #:kept-in (or/c #f path-string?))
                     (#:person (listof path-string?) #:never (listof path-string?) #:safe? boolean?)
                     (listof question?))]
  [compile-parts! (-> void?)]      ; for the package (tools/package/main.rkt)
  [shipped-folder path?]
  [parts-in (-> path-string? (listof path?))]))

;; After the views, which these draw with: a part gets the ones that they use.
(define-offer offer!)
(offer! 'rackmac/markdown "markdown.rkt" #:needs '(documents read))
(offer! 'rackmac/in-text "in-text.rkt" #:needs '(view elements))
(offer! 'rackmac/notes "note-names.rkt" #:needs '(notes names))
(offer! 'rackmac/note-questions "note-questions.rkt" #:needs '(notes tasks))

(define-runtime-path shipped "../rackmac-parts")
(define shipped-folder (simple-form-path shipped))
;; Documents first: the others ask it as they start. There is nothing to edit or to save without the first four.
(define needed '(documents history settings text))
(define others '(picker files session keys menus panels outline folders editor code markdown wordprocessor sheets pictures slides pdf mail pages versions text-tools clipboard-history spelling today calendar assistant))

(define (start-parts! #:file file #:kept-in kept #:person [person '()] #:never [never '()] #:safe? [safe? #f])
  (set-kernel-home! #:file file #:shipped shipped #:kept-in kept #:never never #:safe? safe?)
  (define-values (parts questions)
    (load-parts! (map folder-of (append needed others)) #:person person))
  (define loaded (for/list ([p (in-list parts)]) (part-manifest-id (part-declaration p))))
  (define missing (remove* loaded needed))
  (unless (null? missing)
    (error 'rackmac "its own parts did not load: ~a: ~a" missing (map report-message (recent-reports (length missing)))))
  (start-kernel!)
  questions)

(define (folder-of name) (build-path shipped-folder (symbol->string name)))
(define (compile-parts!) (compile-shipped! shipped-folder (map folder-of (append needed others))))

;; The folders in this one that hold a part.
(define (parts-in folder)
  (if (directory-exists? folder)
      (filter (lambda (p) (file-exists? (build-path p "part.rktd"))) (directory-list folder #:build? #t))
      '()))
