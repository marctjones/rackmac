#lang racket/base
;; TRIAL. What a name of Rally's that is passed on to a part (passed.rkt) is bound to while a module compiles. Applied it is what written-out makes of it, as before. When Rally knows the
;; options of what it stands for, the call is marked with them, as Rally's own constructors mark theirs (rally/private/base/option-names.rkt), for an application that lets arguments follow state.
(provide (struct-out passed-on))
(struct passed-on (apply-it names) #:property prop:procedure (lambda (self stx) ((passed-on-apply-it self) stx)))
