#lang racket/base
;; Require this first in what opens a window: elsewhere than on GitHub's machines it ends the process, before anything else is loaded.
(require "github.rkt")
(unless (on-github?)
  (eprintf "rackmac: skipped, because it opens windows and presses keys: it runs on GitHub's machines only\n")
  (exit 0))
