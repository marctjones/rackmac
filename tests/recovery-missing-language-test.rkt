#lang racket/base
;; A backup whose Language is gone (its extension left out or failed to load) comes back as plain text with its text
;; intact: a backup is never lost because an extension is missing (decisions §10). Under RACKMAC_TEST, where
;; new-buffer! raises for an unregistered mode, so this also pins that recovery names a known Language itself.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/path
         "../rackmac/recovery.rkt" "../rackmac/editor.rkt" "../rackmac/mode.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring))

(check-true (and (getenv "RACKMAC_TEST") #t) "the guard is on: an unknown mode would raise")
(check-false (find-mode 'markdown-mode) "Markdown is left out of this test")

(define (text-of b) (buffer-substring 0 (buffer-length b) b))
(define note-text "# A note\n\nwritten in a Language that is gone\n")
;; A backup as write-snapshot! (recovery.rkt) leaves it for a tab that has no engine capture: the prefab, written.
(define (backup-as! mode path-string [format? #f])
  (define id (format "gone-~a" (current-milliseconds)))
  (define bytes (string->bytes/utf-8 note-text))
  (make-directory* (recovery-dir))
  (call-with-output-file (build-path (recovery-dir) (format "~a.rktd" id))
    (lambda (o)
      (write (snapshot id path-string "Gone note" mode 0 (current-seconds) (if format? "" note-text) #f #f
                       (and format? (list 'utf-8 "\n" (bytes-length bytes))))
             o)
      (when format? (newline o) (write-bytes bytes o))))
  id)

(for ([case-name '("no path" "a .md path that no longer exists" "an engine format (a Markdown note's backup)")]
      [path-string '(#f "/nonexistent-rackmac-dir/gone-note.md" #f)]
      [format? '(#f #f #t)])
  (test-case (format "a markdown-mode backup with ~a, Markdown absent, is restored as plain text" case-name)
    (backup-as! 'markdown-mode path-string format?)
    (define before (all-buffers))
    (parameterize ([recovery-decide! (lambda (snaps) (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))])
      (recover-on-launch!))
    (define restored (for/first ([b (in-list (all-buffers))] #:unless (memq b before)) b))
    (check-not-false restored "a document came back")
    (check-eq? (send restored get-mode) 'text-mode)
    (check-equal? (text-of restored) note-text "its text is intact")
    (kill-buffer! restored)
    (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))))
