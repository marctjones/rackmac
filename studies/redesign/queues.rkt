#lang racket/base
;; An undo queue for a source, made by a library that is no part, so that a history holds no closure of a part
;; (docs/REDESIGN.md section 3.12).
(require "../../rally/rally-text/history.rkt")
(provide queue-for)
(define (queue-for source) (undo-queue source (lambda (s) (eq? s source))))
