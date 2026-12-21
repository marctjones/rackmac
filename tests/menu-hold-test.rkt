#lang racket/base
;; The loader holds the menus while it loads or unloads (menu-registry.rkt's call-with-menus-held): the
;; registrations inside ask for a rebuild many times and the bar is rebuilt once, at the end. On Windows each
;; rebuild leaks every menu's USER handle (racket/gui removes menus without destroying them), and a smoke
;; reload of every built-in once reached the 10,000-handle limit and crashed.
(require rackunit "../rackmac/menu-registry.rkt")

(define rebuilds 0)
(set-menus-changed-handler! (lambda () (if (menus-held?) (defer-menus-rebuild!) (set! rebuilds (add1 rebuilds)))))

(test-case "outside a hold each change rebuilds"
  (set! rebuilds 0)
  (register-menu-group-scope! "Test" 1 (lambda () #t))
  (register-menu-group-scope! "Test" 2 (lambda () #t))
  (check-equal? rebuilds 2))

(test-case "inside a hold, nested or not, the changes make one rebuild at the end"
  (set! rebuilds 0)
  (call-with-menus-held
   (lambda ()
     (register-menu-group-scope! "Test" 3 (lambda () #t))
     (call-with-menus-held (lambda () (register-menu-group-scope! "Test" 4 (lambda () #t))))
     (check-equal? rebuilds 0 "nothing while held")
     (check-true (menus-held?))))
  (check-false (menus-held?))
  (check-equal? rebuilds 1))

(test-case "a hold with no change rebuilds nothing; an exception still ends the hold"
  (set! rebuilds 0)
  (call-with-menus-held void)
  (check-equal? rebuilds 0)
  (check-exn #rx"boom" (lambda () (call-with-menus-held (lambda () (register-menu-group-scope! "Test" 5 (lambda () #t)) (error "boom")))))
  (check-false (menus-held?))
  (check-equal? rebuilds 1))
