#lang racket/base
;; Values on screen, and where they live (docs/PRESENTATIONS.md §5, §8.1).
(require "presentable.rkt" "value.rkt")
(provide (struct-out presented) (struct-out address) (struct-out subject) no-subject (struct-out text-range)
         present-root root-version resolve-address refresh-presented)

;; type: the presenter's declared presentation type, or #f. version: the root's when it was presented.
(struct presented (value address version type)
  #:transparent
  #:methods gen:presentable
  [(define (present-text p) (text-of (presented-value p)))
   (define (present-title p) (title-of (presented-value p)))
   (define (present-key p) (key-of (presented-value p)))])
;; The public functions, with their fallbacks: inside #:methods the names mean the methods being defined.
(define (text-of v) (present-text v))
(define (title-of v) (present-title v))
(define (key-of v) (present-key v))
;; path: part keys from the root's value down to this one; '() is the root's value.
(struct address (root path) #:transparent)

;; focus: presented or #f. selection: presented, in display order. range: text-range or #f.
(struct subject (focus selection range) #:transparent)
(define no-subject (subject #f '() #f))

;; Positions of one version of a document's text. A command that must hold a place longer commits it as a decoration.
(struct text-range (ref from to)
  #:transparent
  #:methods gen:presentable
  [(define (present-text r) (format "characters ~a to ~a" (text-range-from r) (text-range-to r)))])

;; A document of the workspace, as something on screen: its record.
(define (present-root w ref #:type [type 'document])
  (define record (workspace-document w ref))
  (and record (presented record (address 'workspace (list ref)) (workspace-version w) type)))

;; The number that tells whether what is under the root changed: a document's version or the workspace's; #f when it is closed.
(define (root-version w root)
  (cond [(eq? root 'workspace) (workspace-version w)]
        [(workspace-document w root) => document-record-version]
        [else #f]))

;; The value now at the address, or #f when something on the way is gone.
(define (resolve-address w a)
  (define root (address-root a))
  (and (or (eq? root 'workspace) (workspace-document w root))
       (for/fold ([v (workspace-ref w root)]) ([key (in-list (address-path a))])
         #:break (not v)
         (present-part-ref v key))))

;; p as it is now, or #f when what it presented is gone. A surface's own value (a search result) is stored nowhere, so
;; it cannot go stale.
(define (refresh-presented w p)
  (define a (presented-address p))
  (define version (root-version w (address-root a)))
  (cond
    [(eqv? version (presented-version p)) p]
    [(resolve-address w a) => (lambda (v) (struct-copy presented p [value v] [version version]))]
    [(and (eq? (address-root a) 'workspace) (or (null? (address-path a)) (not (document-number? (car (address-path a)))))) p]
    [else #f]))
