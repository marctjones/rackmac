#lang info
;; The container of old Office files and Outlook messages ([MS-CFB]), in Racket alone. No Rally.
(define collection "rackmac-compound")
(define deps '("base"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Reads compound files, which old Office documents and Outlook messages are in")
(define pkg-authors '("marctjones"))
(define license 'MIT)
