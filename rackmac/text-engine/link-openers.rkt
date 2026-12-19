#lang racket/base
;; The link openers (fast path, ENGINE-CUT commit 6): who opens a followed link before Markdown's own rule does.
;; md-links-open.rkt runs on ⌘-click (the 'follow-link hook) and asks these first, newest-priority first; the first
;; that answers true has opened the link. None answering: md-links-open.rkt opens it itself (a URL in the browser,
;; a file beside the note, "[[Title]]" a note of that name beside this one). The Library joins with its wiki
;; opener (library/wiki-ui.rkt: "[[Title]]" by the Library's titles), so Markdown follows links with the Library
;; left out. Engine core, no GUI: it holds functions and calls them.
;;
;;   (register-link-opener! name open #:priority p)   open: (buffer target-string) -> true when it opened the link
;;   (unregister-link-opener! name)
;;   (open-link-by-openers b target)                   -> true when an opener opened it, else #f
;;
;; A registration made while an extension loads is undone when it unloads (owner.rkt's register-undo! is a no-op
;; outside a load); registering a name again replaces it, and the undo puts the replaced one back.
(require (only-in "../owner.rkt" register-undo!))
(provide register-link-opener! unregister-link-opener! link-opener-names open-link-by-openers)

(struct opener (name open priority))
(define openers '())   ; highest priority first

(define (put! o)
  (set! openers (sort (cons o (remove-named (opener-name o))) > #:key opener-priority)))
(define (remove-named name) (filter (lambda (o) (not (eq? (opener-name o) name))) openers))

(define (register-link-opener! name open #:priority [priority 0])
  (unless (symbol? name) (raise-argument-error 'register-link-opener! "symbol?" name))
  (unless (procedure-arity-includes? open 2) (raise-argument-error 'register-link-opener! "(buffer string -> any)" open))
  (define old (findf (lambda (o) (eq? (opener-name o) name)) openers))
  (put! (opener name open priority))
  (register-undo! 'link-opener (lambda () (if old (put! old) (unregister-link-opener! name)))))

(define (unregister-link-opener! name) (set! openers (remove-named name)))

(define (link-opener-names) (map opener-name openers))

(define (open-link-by-openers b target)
  (for/or ([o (in-list openers)]) (and ((opener-open o) b target) #t)))
