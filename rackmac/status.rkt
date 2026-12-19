#lang racket/base
;; The status-bar segment registry (no GUI). Segments sit right of the message area, in the
;; order they were added, except one added #:after another, which sits right after it once both are
;; there (whichever loaded first); #:priority says which are dropped first when the bar is too
;; narrow to show them all (lower drops first). Unloaded with the extension that added
;; them, the same way `rackmac/toolbar.rkt` items are.
(require "owner.rkt" "hook.rkt" "definition-site.rkt")
(provide (struct-out status-segment) add-status-segment! remove-status-segment! status-segments)

;; name: a symbol identifying the segment (unique; adding the same name again replaces it).
;; thunk: (-> (or/c string? #f)); #f hides the segment right now (e.g. no selection to show).
;; command: a command name (symbol) to run on click, or #f when the segment is not clickable.
;; hint: shown in the message area on hover, a string or a thunk returning one (a hint that
;; changes with the document); #f falls back to the command's title.
;; priority: lower segments are dropped first when the bar is too narrow for all of them.
(struct status-segment (name thunk command hint priority) #:transparent)

(define segments '())          ; insertion order
(define afters (make-hasheq))  ; name -> the segment it sits right after (#:after)

;; What the bar shows: insertion order, each #:after segment moved right after its anchor when the anchor is
;; there (an anchor that is itself placed #:after another, not yet placed: the segment goes last). Computed when
;; the segments change, so a read returns the stored list.
(define shown '())
(define (status-segments) shown)
(define (place!)
  (define names (map status-segment-name segments))
  (define (anchor s) (let ([a (hash-ref afters (status-segment-name s) #f)]) (and a (memq a names) a)))
  (define (insert-after l s a)
    (cond [(null? l) (list s)]
          [(eq? (status-segment-name (car l)) a) (list* (car l) s (cdr l))]
          [else (cons (car l) (insert-after (cdr l) s a))]))
  (set! shown (for/fold ([out (filter (lambda (s) (not (anchor s))) segments)])
                        ([s (in-list segments)] #:when (anchor s))
                (insert-after out s (anchor s)))))

(define (changed!) (place!) (run-hook 'status-segments-changed))

;; add-status-segment! is a macro over add-status-segment!* (definition-site.rkt): a call records
;; where it was written; used as a value it is the function.
(define (add-status-segment!* name thunk #:command [command #f] #:hint [hint #f] #:priority [priority 0]
                              #:after [after #f] #:site [site #f])
  (unless (symbol? name) (raise-argument-error 'add-status-segment! "symbol?" name))
  (unless (or (not after) (symbol? after)) (raise-argument-error 'add-status-segment! "(or/c #f symbol?)" after))
  (define old segments)
  (define old-after (hash-ref afters name #f))
  (if after (hash-set! afters name after) (hash-remove! afters name))
  (set! segments (append (filter (lambda (s) (not (eq? (status-segment-name s) name))) segments)
                        (list (status-segment name thunk command hint priority))))
  (define old-site (set-site! 'status-segment name (or site (extension-site))))
  (register-undo! 'status-segment (lambda () (restore-site! 'status-segment name old-site)
                                    (if old-after (hash-set! afters name old-after) (hash-remove! afters name))
                                    (set! segments old) (changed!)))
  (changed!))
(define-site-alias add-status-segment! add-status-segment!*)

(define (remove-status-segment! name)
  (define old segments)
  (set! segments (filter (lambda (s) (not (eq? (status-segment-name s) name))) segments))
  (register-undo! 'status-segment (lambda () (set! segments old) (changed!)))
  (changed!))
