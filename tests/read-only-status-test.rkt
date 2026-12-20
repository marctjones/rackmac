#lang racket/base
;; The read-only indicator (rackmac/read-only-status.rkt): "Read-only" in the status bar while the
;; current document has a read-only reason, the reason as its hint, a click that says it, and
;; open-file! no longer saying it a second time; a note that is not a read-only reason (mixed
;; line endings) is still said on opening.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string
         "../rackmac/ext/base/read-only-status.rkt" "../rackmac/status.rkt" "../rackmac/editor.rkt"
         "../rackmac/command.rkt" "../rackmac/hook.rkt"
         racket/runtime-path
         (only-in "../rackmac/ext/docling/lang-docling.rkt")           ; a newer Docling schema opens read-only
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

(define (segment) (findf (lambda (s) (eq? (status-segment-name s) 'read-only)) (status-segments)))
(define (shown) ((status-segment-thunk (segment))))
(define (hint) ((status-segment-hint (segment))))
(define (activity) (buffer-string (messages-buffer)))

(define dir (make-temporary-file "rackmac-read-only~a" 'directory))
(define-runtime-path docling-fixture "data/docling/docx_comments.docx.json")

(test-case "a read-only tab: the indicator shows, its hint is the reason, and opening says it once"
  ;; a binary file opens no tab now (wave 3, K); a Docling file of a newer schema opens on the engine,
  ;; read-only, its reason also its file's note, which open-file! must not say too (K2 review, finding 7)
  (define p (build-path dir "newer.json"))
  (call-with-output-file p
    (lambda (o) (write-string (string-replace (file->string docling-fixture) "\"1.10.0\"" "\"1.11.0\"") o)))
  (define before (activity))
  (define b (open-file! p))
  (set-current-buffer! b)
  (check-not-false (engine-document-of b) "on the engine")
  (define why (send b read-only-reason))
  (check-equal? (send b local-ref 'file-note) why "the case open-file! once said twice")
  (check-true (string? why))
  (check-equal? (shown) "Read-only")
  (check-equal? (hint) why)
  (check-equal? (status-segment-command (segment)) 'why-read-only)
  (check-false (string-contains? (substring (activity) (string-length before)) why)
               "open-file! leaves the reason to the indicator")
  (check-true (command-enabled? (find-command 'why-read-only)))
  (run-command 'why-read-only)
  (check-true (string-contains? (substring (activity) (string-length before)) why) "a click says why"))

(test-case "the indicator follows the reason as it changes, and is gone for a writable document"
  (define redraws 0)
  (define (count!) (set! redraws (add1 redraws)))
  (add-hook! 'status-changed count!)
  (define b (new-buffer! "Plain"))
  (set-current-buffer! b)
  (check-false (shown))
  (check-false (command-enabled? (find-command 'why-read-only)))
  (send b set-read-only! "Shown for review only.")
  (check-equal? (shown) "Read-only")
  (check-equal? (hint) "Shown for review only.")
  (check-true (> redraws 0) "a change of reason redraws the status bar")
  (send b set-read-only! #f)
  (check-false (shown))
  (remove-hook! 'status-changed count!))

(test-case "a note that is not a read-only reason is still said on opening"
  (define p (build-path dir "mixed.txt"))
  (call-with-output-file p (lambda (o) (write-bytes #"one\r\ntwo\nthree\r\n" o)))
  (define before (activity))
  (define b (open-file! p))
  (check-false (send b read-only-reason))
  (check-regexp-match #rx"mixes line endings" (substring (activity) (string-length before))))
