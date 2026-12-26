#lang racket/base
;; Rackmac as a person starts it (rackmac-shell/main.rkt), in a window of the system, and somebody at its keyboard and mouse: the scene that the
;; first argument names (scenes.rkt) plays in a thread beside it. The other arguments are the files that Rackmac is started with. It ends with 0
;; when all went as it should. window-test.rkt starts it, for the person whose folder RACKMAC_TEST_PERSON names.
(module+ main
  (require "only-on-github.rkt" "person.rkt" racket/runtime-path "scenes.rkt")
  (define-runtime-path main.rkt "../../main.rkt")
  (define arguments (vector->list (current-command-line-arguments)))
  (void (thread (lambda () (play! (string->symbol (car arguments))))))
  (parameterize ([current-command-line-arguments (list->vector (cdr arguments))])
    (dynamic-require `(submod ,(simplify-path main.rkt) main) #f)))
