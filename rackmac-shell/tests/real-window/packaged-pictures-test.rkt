#lang racket/base
;; Whether the packaged program decodes pictures apart (docs/PICTURES.md, section 3): it has to start itself once more for that, in the system's sandbox. RACKMAC_PACKAGE names
;; the folder that tools/package/main.rkt wrote into. It opens no window: the program is a Racket here that runs packaged-pictures-child.rkt with the application's own modules.
(require "only-on-github.rkt" rackunit racket/file racket/runtime-path racket/system "packaged-program.rkt")
(define-runtime-path child "packaged-pictures-child.rkt")

(test-case "a picture is decoded by the packaged program, started once more in the sandbox"
  (define folder (make-temporary-directory))
  (define said (build-path folder "said.rktd"))
  (void (putenv "RACKMAC_PROGRAM" (path->string program)) (putenv "RACKMAC_APPLICATION" (path->string application)) (putenv "RACKMAC_SAID" (path->string said)))
  (define ended? (system* program "--racket" child))
  (define its (and (file-exists? said) (file->value said)))
  (delete-directory/files folder)
  (check-true ended?)
  (check-equal? its '(problem #f same #t junk #f too-large (24 . 16))))
