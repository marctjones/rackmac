#lang racket/base
;; The backup restorers (fast path, ENGINE-CUT; was recovery.rkt's table): how a backup of a tab in a Language comes
;; back into an engine tab, mode -> (restore tab text encoding eol caret). Each engine Language registers its own
;; (lang-plain-text.rkt, lang-markdown-engine.rkt, lang-code-engine.rkt, lang-docling.rkt); crash recovery
;; (recovery.rkt) reads them. Core, so a Language registers here without requiring recovery. Pure (no GUI).
;;
;; A registration made while an extension loads is undone when it unloads (owner.rkt's register-undo! is a no-op
;; outside a load, so the app's own restorers stay). text-mode's, the root's, is never removed.
(require (only-in "owner.rkt" register-undo!))
(provide register-backup-restorer! unregister-backup-restorer! backup-restorer-ref backup-restorer-registered?)

(define backup-restorers (make-hasheq))

(define (register-backup-restorer! mode restore)
  (hash-set! backup-restorers mode restore)
  (register-undo! 'backup-restorer (lambda () (unregister-backup-restorer! mode))))
(define (unregister-backup-restorer! mode)
  (unless (eq? mode 'text-mode) (hash-remove! backup-restorers mode)))
;; mode's own restorer, or #f (recovery.rkt's restorer-for falls back to its engine ancestor's)
(define (backup-restorer-ref mode) (hash-ref backup-restorers mode #f))
(define (backup-restorer-registered? mode) (hash-has-key? backup-restorers mode))
