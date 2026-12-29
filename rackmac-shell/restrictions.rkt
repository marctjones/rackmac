#lang racket/base
;; Whether Rackmac follows what a document's author restricts, for every format. Only what a file asks for: one that needs a password to open, or that is signed, is no
;; matter of this. A part asks its context for the setting, (context-setting ctx 'documents.follow-restrictions).
(require racket/contract/base "../rackmac-kernel/main.rkt" "entries.rkt" "settings.rkt")
(provide (contract-out [follows-restrictions? (-> boolean?)]))

(define follow 'documents.follow-restrictions)
(void (register! 'setting follow
                 (make-setting-spec follow boolean? #f #:doc "Whether what a document's author restricts cannot be done." #:scopes '(everywhere)))
      (register! 'settings-item follow
                 (settings-item "Follow the author's restrictions"
                                "Does not do what a document's author restricted: changes in Word, Excel and PowerPoint files, and copying, printing and notes in PDF files. Without this, Rackmac says what is restricted and lets you do it."
                                "Files" 30 'switch)))
(define (follows-restrictions?) (setting-now follow))
