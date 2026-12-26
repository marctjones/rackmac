#lang racket/base
;; Which blocks of code the person allowed to run (rackmac #770): a hash of the language and the exact text of each, on this computer, never in the note. So a block that somebody
;; changes, here or through a shared folder, is one that was not allowed.
(require racket/contract/base racket/file racket/match "../rackmac-kernel/files.rkt" "application.rkt")
(provide (contract-out [code-allowed? (-> string? string? boolean?)]     ; the language, the text
                       [allow-code! (-> string? string? void?)]
                       [any-code-allowed? (-> boolean?)]
                       [forget-allowed-code! (-> void?)]
                       [allowed-code-file path?]))

(define allowed-code-file (build-path (data-folder) "code-allowed.rktd"))
(define (hash-of language text)
  (apply string-append (for/list ([b (in-bytes (sha256-bytes (string->bytes/utf-8 (string-append language "\n" text))))]) (string-append (if (< b 16) "0" "") (number->string b 16)))))
;; What cannot be read allows nothing.
(define (read-allowed)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a was not read: ~a" allowed-code-file (exn-message e)) '())])
    (if (file-exists? allowed-code-file)
        (match (call-with-input-file allowed-code-file read)
          [(list 'rackmac-code-allowed 1 (? (lambda (h) (and (string? h) (regexp-match? #px"^[0-9a-f]{64}$" h))) its) ...) its])
        '())))
(define allowed (read-allowed))
(define (set-allowed! its)
  (define out (open-output-bytes))
  (write (list* 'rackmac-code-allowed 1 its) out)
  (make-parent-directory* allowed-code-file)
  (write-whole-file! allowed-code-file (get-output-bytes out))
  (unless (eq? (system-type) 'windows) (file-or-directory-permissions allowed-code-file #o600))
  (set! allowed its))
(define (code-allowed? language text) (and (member (hash-of language text) allowed) #t))
(define (allow-code! language text) (unless (code-allowed? language text) (set-allowed! (cons (hash-of language text) allowed))))
(define (any-code-allowed?) (pair? allowed))
(define (forget-allowed-code!) (set-allowed! '()))
