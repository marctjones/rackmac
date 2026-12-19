#lang racket/base
;; Fixture for tests/sweep-tool-test.rkt: exits 0 but prints Racket's "no such method" error.
(eprintf "send: no such method\n  method name: foo\n  class name: bar%\n")
