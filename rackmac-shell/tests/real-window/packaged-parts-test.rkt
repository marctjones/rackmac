#lang racket/base
;; Whether the packaged program runs a part of somebody else's in a program of its own (docs/PARTS-APART.md): with the Racket that the application has for that, and the application's own
;; modules. RACKMAC_PACKAGE names the folder that tools/package/main.rkt wrote into. It opens no window: the program is a Racket here that runs packaged-parts-child.rkt.
(require "only-on-github.rkt" rackunit racket/file racket/runtime-path racket/system "packaged-program.rkt")
(define-runtime-path child "packaged-parts-child.rkt")
(define-runtime-path capitals "../../../docs/guide/parts/capitals")

(test-case "a stranger's part changes the text from a program of its own"
  (define folder (make-temporary-directory))
  (define said (build-path folder "said.rktd"))
  (void (putenv "RALLY_HOST" "headless") (putenv "RACKMAC_PROGRAM" (path->string program)) (putenv "RACKMAC_APPLICATION" (path->string application)) (putenv "RACKMAC_SAID" (path->string said))
        (putenv "RACKMAC_PERSON" (path->string folder)) (putenv "RACKMAC_PART" (path->string (simplify-path capitals))))
  (define ended? (system* program "--racket" child))
  (define its (and (file-exists? said) (file->value said)))
  (delete-directory/files folder #:must-exist? #f)
  (check-true ended?)
  (check-equal? its '(problem #f programs 1 text "DEAR JO")))
