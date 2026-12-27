#lang racket/base
;; Require this first in a test of the shell. Rackmac's folders, with the settings and the recovery copies, are then ones that are
;; deleted when the process ends, and Rally opens no window on the screen. First, because files.rkt asks where they are as it loads.
;; RACKMAC_TEST_PERSON: the folder to use instead, for a process that a test starts to be a run of the same person's.
(require "../../rally/rally-tests/temp.rkt"
         (only-in "../../rally/rally/platform/credentials.rkt" current-credentials-backend make-test-credentials-backend)
         (only-in "../../rally/rally/platform/files.rkt" current-files-backend make-test-files-backend)
         (only-in "../../rally/rally/platform/paths.rkt" current-paths-backend make-test-paths-backend)
         (only-in "../../rally/rally/platform/spelling.rkt" current-spelling-backend make-spelling-backend make-test-spelling-backend check-spelling forget-word! learn-word!))
(provide person test-temp-dir system known-words)

(void (putenv "RALLY_HOST" "headless"))
(define person
  (let ([given (getenv "RACKMAC_TEST_PERSON")]) (if given (string->path given) (build-path test-temp-dir "person"))))
(void (current-paths-backend (make-test-paths-backend person)))

;; Nothing a test does opens a page, a file or a folder on the person's screen, or puts one in their trash: this stands in for the system,
;; and test-files-calls of `system` says what it was asked. It is set here, before the kernel loads: the thread that commands run on begins then
;; and keeps what the parameter was, so one that is set later in a test is not seen by a command, which reaches the real system.
(define-values (stand-in system) (make-test-files-backend))
(void (current-files-backend stand-in))

;; The same for keys: no test reads the person's, or writes one among them.
(void (current-credentials-backend (make-test-credentials-backend)))

;; The same for spelling: no test asks the system's checker, or teaches it a word, which would go into the person's own dictionary.
(define known-words '("one" "two" "three" "the" "cat" "sat" "on" "mat" "and" "a" "is" "here"))
;; It has three dictionaries: en, which is the system's own too, en-GB and de. For another language it raises, as the system's does.
(define dictionaries
  (hash "en" (make-test-spelling-backend known-words)
        "en-GB" (make-test-spelling-backend (cons "colour" known-words))
        "de" (make-test-spelling-backend '("das" "haus" "ist" "hier"))))
(define ((asking proc) what language)
  (parameterize ([current-spelling-backend
                  (hash-ref dictionaries (or language "en") (lambda () (raise (exn:fail:unsupported (format "no dictionary for ~a" language) (current-continuation-marks)))))])
    (proc what)))
(void (current-spelling-backend
       (make-spelling-backend #:name 'test #:check (asking check-spelling) #:languages (lambda () (hash-keys dictionaries))
                              #:learn! (asking learn-word!) #:forget! (asking forget-word!))))
