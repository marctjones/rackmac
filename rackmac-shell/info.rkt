#lang info
;; Rackmac's new shell (docs/ARCHITECTURE.md §8, the walking skeleton): the window over the kernel's workspace, on Rally's public modules
;; only. It is the second entry point beside the old core, and requires nothing of rackmac/.
(define collection "rackmac-shell")
(define deps '("base" "rally" "rackmac-kernel"))
(define pkg-desc "Rackmac's new shell: a window that shows the kernel's workspace")
(define pkg-authors '("marctjones"))
(define license 'MIT)
