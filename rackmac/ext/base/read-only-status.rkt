#lang racket/base
;; The read-only indicator (the old text-first surfaces design §13.3 (git history), `tfs-read-only-note`;
;; DESIGN.md §1, Shared foundations, read-only with a reason): "Read-only" in the status bar while
;; the current document has a read-only reason (buffer%'s read-only-reason, the one read-only
;; state), the reason itself as its hint on hover, and a click puts the reason in the message
;; area. open-file! no longer says it on opening as well (rackmac/editor.rkt), so a binary or
;; Docling file's reason is shown once, here.
(require racket/class "../../status.rkt" "../../editor.rkt" "../../hook.rkt" "../../command.rkt")
(provide current-read-only-reason)

;; The current document's reason, or #f (also #f with no document open: the start screen).
(define (current-read-only-reason)
  (and (not (no-document-open?)) (send (current-buffer) read-only-reason)))

(define-command (why-read-only)
  #:help "Say why this document is read-only."
  #:title "Why Is This Read-Only?" #:menu #f
  #:when (lambda () (and (current-read-only-reason) #t))
  (message "~a" (current-read-only-reason)))

(add-status-segment! 'read-only
  (lambda () (and (current-read-only-reason) "Read-only"))
  #:command 'why-read-only #:hint (lambda () (current-read-only-reason)) #:priority 80)

;; buffer% runs 'read-only-changed when a document's reason changes; 'status-changed redraws the bar.
(add-hook! 'read-only-changed (lambda (b) (when (eq? b (current-buffer)) (run-hook 'status-changed))))
