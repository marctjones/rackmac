#lang racket/base
;; make-registry (rackmac/owner.rkt): a key -> value table where each value belongs to the extension
;; that set it. The newest value for a key wins; unloading an extension takes away only its own values,
;; in any order, so the value underneath (another extension's, or the core's) comes back.
(require rackunit racket/list "../rackmac/owner.rkt")

(define (as e thunk) (parameterize ([current-extension e]) (thunk)))

(test-case "the newest value wins, and the core's (set outside any extension) stays"
  (define r (make-registry 'test))
  (registry-set! r 'k 'core)
  (define a (make-extension 'a))
  (as a (lambda () (registry-set! r 'k 'from-a)))
  (check-eq? (registry-ref r 'k) 'from-a)
  (unload-extension! a)
  (check-eq? (registry-ref r 'k) 'core "unloading a brings the core's value back"))

(test-case "unloading out of order removes only that extension's value"
  (define r (make-registry 'test))
  (define a (make-extension 'a))
  (define b (make-extension 'b))
  (as a (lambda () (registry-set! r 'k 'from-a)))
  (as b (lambda () (registry-set! r 'k 'from-b)))
  (unload-extension! a)                        ; the older one first
  (check-eq? (registry-ref r 'k) 'from-b "b's value is untouched")
  (unload-extension! b)
  (check-false (registry-ref r 'k) "nothing left: the default")
  (check-equal? (registry-keys r) '() "an empty key is dropped, not left behind"))

(test-case "the same value set twice by two extensions is two entries"
  (define r (make-registry 'test))
  (define a (make-extension 'a))
  (define b (make-extension 'b))
  (as a (lambda () (registry-set! r 'k 'same)))
  (as b (lambda () (registry-set! r 'k 'same)))
  (unload-extension! b)
  (check-eq? (registry-ref r 'k) 'same "a's entry is still there"))

(test-case "a default may be a thunk, called only when the key is missing"
  (define r (make-registry 'test))
  (define called 0)
  (check-eq? (registry-ref r 'missing (lambda () (set! called (add1 called)) 'dflt)) 'dflt)
  (registry-set! r 'there 1)
  (check-eqv? (registry-ref r 'there (lambda () (set! called (add1 called)) 'dflt)) 1)
  (check-eqv? called 1))

(test-case "registry->list gives each key's current value, and counts as the extension's undo"
  (define r (make-registry 'role))
  (define a (make-extension 'a))
  (as a (lambda () (registry-set! r 'x 1) (registry-set! r 'y 2)))
  (check-equal? (sort (registry->list r) symbol<? #:key car) '((x . 1) (y . 2)))
  (check-eqv? (hash-ref (extension-counts a) 'role) 2))
