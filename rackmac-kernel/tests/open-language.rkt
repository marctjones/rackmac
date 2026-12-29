#lang racket/base
;; For attacks-test.rkt: all of Racket as the language of a part, as if the part language had a hole.
(require (only-in "../private/line-begin.rkt"))
(provide (all-from-out racket/base))
