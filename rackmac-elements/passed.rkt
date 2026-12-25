#lang racket/base
;; How a library for parts passes on a name of Rally's that is not to reach a part as it is. What the part gets is written out where
;; the part uses the name, and not here: so Rally's contract blames the part for a wrong argument, as it does for a name that `provide`
;; passes on, and not Rackmac's module between them.
(require (for-syntax racket/base))
(provide provide-through without-files)

;; (provide-through through name ...): each name stands for (through name), made once for each place that uses it. `through` gets the
;; procedure under the name that a part knows, which is not always the one it was defined with, and gives what it makes that name too.
(define-syntax (provide-through stx)
  (syntax-case stx ()
    [(_ through name ...)
     (with-syntax ([(its ...) (generate-temporaries #'(name ...))])
       #'(begin (define-syntax its (written-out #'(through (procedure-rename name 'name)))) ... (provide (rename-out [its name] ...))))]))

(define-for-syntax ((written-out made) stx)
  (syntax-case stx ()
    [(_ . arguments) (datum->syntax stx (cons (syntax-local-lift-expression made) #'arguments) stx stx)]
    [_ (syntax-local-lift-expression made)]))

;; What is dragged out of the window is read by the program it is dropped on, and a part has no such way to a file.
(define (without-files f)
  (procedure-rename
   (make-keyword-procedure
    (lambda (ks vs . args)
      (when (memq '#:files ks) (raise-arguments-error (object-name f) "a part may not drag files out"))
      (keyword-apply f ks vs args)))
   (object-name f)))
