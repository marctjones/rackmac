#lang racket/base
;; Loading the parts and starting the kernel, for the window and for what is timed without one. views.rkt comes first: it offers what
;; the parts draw with.
(require racket/contract/base racket/list racket/path racket/runtime-path
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" offer-library!) (only-in "views.rkt") (only-in "markdown.rkt")
         (only-in "picker.rkt") (only-in "files.rkt") (only-in "kinds/code.rkt") (only-in "session.rkt"))
(provide
 (contract-out
  ;; On the interface thread. Gives a question for each of the person's parts that is not approved.
  [start-parts! (->* (#:file path-string? #:kept-in (or/c #f path-string?))
                     (#:person (listof path-string?) #:never (listof path-string?) #:safe? boolean?)
                     (listof question?))]
  [shipped-folder path?]
  [parts-in (-> path-string? (listof path?))]))

;; After the views: the Markdown library draws with them, and a part that requires rackmac/markdown gets this copy.
(offer-library! 'rackmac/markdown
                (resolved-module-path-name
                 (module-path-index-resolve (module-path-index-join "markdown.rkt" (variable-reference->module-path-index (#%variable-reference)))))
                (variable-reference->empty-namespace (#%variable-reference))
                #:needs '(documents read) #:identity (format "~a" (current-inexact-milliseconds)))
(define-runtime-path shipped "../rackmac-parts")
(define shipped-folder (simple-form-path shipped))
;; Documents first: the others ask it as they start. There is nothing to edit or to save without the first four.
(define needed '(documents history settings text))
(define others '(picker files session keys menus panels outline folders editor markdown wordprocessor sheets pictures slides mail pages versions text-tools clipboard-history spelling today))

(define (start-parts! #:file file #:kept-in kept #:person [person '()] #:never [never '()] #:safe? [safe? #f])
  (set-kernel-home! #:file file #:shipped shipped #:kept-in kept #:never never #:safe? safe?)
  (define-values (parts questions)
    (load-parts! (for/list ([name (in-list (append needed others))]) (build-path shipped (symbol->string name))) #:person person))
  (define loaded (for/list ([p (in-list parts)]) (part-manifest-id (part-declaration p))))
  (define missing (remove* loaded needed))
  (unless (null? missing)
    (error 'rackmac "its own parts did not load: ~a: ~a" missing (map report-message (recent-reports (length missing)))))
  (start-kernel!)
  questions)

;; The folders in this one that hold a part.
(define (parts-in folder)
  (if (directory-exists? folder)
      (filter (lambda (p) (file-exists? (build-path p "part.rktd"))) (directory-list folder #:build? #t))
      '()))
