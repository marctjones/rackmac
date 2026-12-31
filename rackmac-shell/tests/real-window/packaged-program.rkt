#lang racket/base
;; Where tools/package/main.rkt has put the application, in the folder that RACKMAC_PACKAGE names, and its program.
(provide application program)
(define package (path->complete-path (or (getenv "RACKMAC_PACKAGE") (error "RACKMAC_PACKAGE names no folder"))))
(define application (build-path package (if (eq? (system-type 'os) 'macosx) "Rackmac.app" "Rackmac")))
(define program
  (apply build-path application
         (case (system-type 'os) [(macosx) '("Contents" "MacOS" "Rackmac")] [(windows) '("Rackmac.exe")] [else '("bin" "cl.skpt.rackmac")])))
