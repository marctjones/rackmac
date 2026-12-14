#lang racket/base
;; A file named at launch whose Language an extension defines opens in that Language: app.rkt's
;; launch-documents! loads the extensions (ext/*.rkt) before it opens the named, recovered and
;; restored files. Found live on 2026-12-13 (Wave C's check of #544): a .kv file named on the
;; command line opened as plain text, because the files opened before load-init! ran.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/file racket/runtime-path
         "../rackmac/app.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt")

(define-runtime-path kv-example "../docs/examples/key-value-document.rkt")
(define-runtime-path root "..")             ; the checkout, so an extension's (require rackmac/api) resolves, as main.rkt does
(current-library-collection-paths (cons (simplify-path root) (current-library-collection-paths)))

(make-directory* (build-path isolated-home "ext"))
(copy-file kv-example (build-path isolated-home "ext" "key-value-document.rkt") #t)
(define dir (make-temporary-file "rackmac-launch-ext~a" 'directory))
(define kv (build-path dir "sample.kv"))
(display-to-file "zeta = last\nalpha = first\n" kv #:exists 'truncate)

(test-case "a .kv file named at launch opens in the extension's Language, with its document"
  (define f (make-main-frame))                ; hidden, as main builds it before showing
  (launch-documents! (list (path->string kv)))
  (for ([i 10]) (sleep/yield 0.01))
  (define b (for/first ([b (in-list (all-buffers))]
                        #:when (equal? (send b get-path) kv))
              b))
  (check-true (and b #t) "the file is open")
  (check-equal? (send b get-mode) 'kv-mode)
  (check-true (and (send b local-ref 'document #f) #t) "the extension's document is attached"))
