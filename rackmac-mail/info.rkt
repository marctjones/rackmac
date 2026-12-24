#lang info
;; Saved mail (docs/MAIL.md): .eml and .msg files as messages, in Racket alone. No Rally.
(define collection "rackmac-mail")
(define deps '("base" "rackmac-compound"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads saved mail (.eml and .msg) files: headers, text and attachments")
(define pkg-authors '("marctjones"))
(define license 'MIT)
