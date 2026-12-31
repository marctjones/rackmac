#lang racket/base
;; How a library for parts passes on a name of Rally's that is not to reach a part as it is. What the part gets is written out where
;; the part uses the name, and not here: so Rally's contract blames the part for a wrong argument, as it does for a name that `provide`
;; passes on, and not Rackmac's module between them.
(require (for-syntax racket/base "passed-names.rkt" "../rally/rally/private/base/option-names.rkt"))
(provide provide-through without-files)

;; (provide-through through name ...): each name stands for (through name), made anew at each use. `through` gets the procedure under the
;; name that a part knows, which is not always the one it was defined with, and gives what it makes that name too. It is not lifted out
;; of the use to be made once: racket/contract lifts what its names share, in the order in which they are expanded, and a second
;; lifting between those can come before what it needs.
(define-syntax (provide-through stx)
  (syntax-case stx ()
    [(_ through name ...)
     (with-syntax ([(its ...) (generate-temporaries #'(name ...))])
       #'(begin (define-syntax its (written-out #'(through (procedure-rename name 'name)) #'name)) ... (provide (rename-out [its name] ...))))]))

(define-for-syntax (written-out made name)
  (define (names) (known-names name))
  (passed-on
   (lambda (stx)
     (syntax-case stx ()
       [(head . arguments)
        (let ([call (datum->syntax stx (cons made #'arguments) stx stx)] [its (names)])
          (if its (syntax-property call 'rally-constructor (cons #'head its)) call))]
       [_ made]))
   names))

;; What is dragged out of the window is read by the program it is dropped on, and a part has no such way to a file.
(define (without-files f)
  (procedure-rename
   (make-keyword-procedure
    (lambda (ks vs . args)
      (when (memq '#:files ks) (raise-arguments-error (object-name f) "a part may not drag files out"))
      (keyword-apply f ks vs args)))
   (object-name f)))
