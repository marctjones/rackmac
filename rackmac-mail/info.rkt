#lang info
;; Saved mail (docs/MAIL.md): .eml files as messages, in Racket alone. No Rally.
(define collection "rackmac-mail")
(define deps '("base"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads saved mail (.eml) files: headers, text and attachments")
(define pkg-authors '("marctjones"))
(define license 'MIT)
