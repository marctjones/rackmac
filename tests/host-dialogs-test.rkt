#lang racket/base
;; Save's prompts, the picker and the recovery dialog on Rally's headless host, with racket/gui never
;; loaded (tests/headless/host-dialogs-checks.rkt). Rally picks its host when rally/host/window.rkt
;; is instantiated, so the checks run in a process of their own with RALLY_HOST=headless.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "headless/host-dialogs-checks.rkt")

(test-case "the dialogs' checks pass on the headless host, in a process of their own"
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_HOST" #"headless")
  (check-true (parameterize ([current-environment-variables env])
                (system* (find-exe) "-l-" "raco" "test" (path->string checks)))))
