#lang racket/base
;; The text model, rally-text (in Rally's repository since rally #122), for the app's own modules: by path, as Rally's
;; modules and the tests require it, so all share one copy of its structs.
(require "../rally/rally-text/main.rkt")
(provide (all-from-out "../rally/rally-text/main.rkt"))
