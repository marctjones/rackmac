#lang racket/base
;; Pure (no GUI). FORWARDER (Markdown out of the core, part 1): the module moved to rackmac-markdown/headings.rkt. Only
;; for a held file's existing require; no new require of this path. Deleted in part 2.
(require "../rackmac-markdown/headings.rkt")
(provide (all-from-out "../rackmac-markdown/headings.rkt"))
