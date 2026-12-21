#lang racket/base
;; Panel descriptions (rackmac/panel.rkt): a view's parts, the registry and its unloading, and where a panel
;; goes. Their drawing on Rally (rows, detail, actions, Find, forms, document views) is rackmac#774; the
;; racket/gui renderer and its tests went with racket/gui (#793).
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require (only-in "../rackmac/buffer-caret.rkt" buffer-text))
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/buffer-api.rkt" buffer-length replace-range!))
(require rackunit racket/class  racket/list racket/string
         "../rackmac/panel.rkt" "../rackmac/hook.rkt" "../rackmac/owner.rkt"
         "../rackmac/projection.rkt")

(test-case "a view checks its parts"
  (check-exn exn:fail:contract? (lambda () (table-view #:columns '() #:rows (lambda () '()))))
  (check-exn exn:fail:contract? (lambda () (list-view #:rows '())))
  (check-exn exn:fail:contract? (lambda () (list-view #:rows (lambda () '()) #:refresh-on '("x"))))
  (check-exn exn:fail:contract? (lambda () (row 'k '(1 2))))
  (check-equal? (view-kind (list-view #:rows (lambda () '()) #:title "T")) 'list)
  (check-equal? (view-columns (list-view #:rows (lambda () '()) #:title "T")) '("T")))

(test-case "rows flatten in display order; a line is its cells joined by a tab, indented by depth"
  (define rs (list (row 'a '("Alpha" "1"))
                   (row 'b '("Beta" "2") #:children (list (row 'b1 '("Beta one" "3"))))))
  (check-equal? (map (lambda (d+r) (cons (car d+r) (row-key (cdr d+r)))) (flatten-rows rs))
                '((0 . a) (0 . b) (1 . b1)))
  (check-equal? (view-lines (tree-view #:columns '("Name" "N") #:rows (lambda () rs)))
                '("Alpha\t1" "Beta\t2" "  Beta one\t3")))

(define (a-view) (list-view #:rows (lambda () '())))

(test-case "registering, replacing and unloading a panel"
  (define changes 0)
  (define (count!) (set! changes (add1 changes)))
  (add-hook! 'panels-changed count!)
  (define ext (make-extension "panels"))
  (parameterize ([current-extension ext])
    (register-panel! 'test-reg #:title "First" #:view (a-view)))
  (check-equal? (panel-title (find-panel 'test-reg)) "First")
  (check-not-false (memq (find-panel 'test-reg) (panels-for-place 'right)))
  (register-panel! 'test-reg #:title "Second" #:view (a-view))     ; replaces, keeps its place
  (check-equal? (panel-title (find-panel 'test-reg)) "Second")
  (check-equal? (length (filter (lambda (p) (eq? (panel-name p) 'test-reg)) (all-panels))) 1)
  (unregister-panel! 'test-reg)
  (check-false (find-panel 'test-reg))
  (parameterize ([current-extension ext])
    (register-panel! 'test-ext #:title "Extension's" #:view (a-view)))
  (unload-extension! ext)
  (check-false (find-panel 'test-ext) "an extension's panel unloads with it")
  (check-true (>= changes 4))
  (remove-hook! 'panels-changed count!))

(test-case "a panel goes in a known place, with a view and actions"
  (check-exn exn:fail:contract? (lambda () (register-panel! 'bad #:title "x" #:place 'left #:view (a-view))))
  (register-panel! 'test-side #:title "Side" #:place 'sidebar #:view (a-view))
  (check-not-false (memq (find-panel 'test-side) (panels-for-place 'sidebar)) "the Library sidebar is a place")
  (unregister-panel! 'test-side)
  (check-exn exn:fail:contract? (lambda () (panel-action "x" void #:shown? (lambda (r) #t))) "#:shown? is a thunk")
  (check-exn exn:fail:contract? (lambda () (register-panel! 'bad #:title "x" #:view 'nope)))
  (check-exn exn:fail:contract? (lambda () (register-panel! 'bad #:title "x" #:view (a-view) #:actions '(1))))
  (check-false (find-panel 'bad)))

(test-case "define-panel records where it was written"
  (define-panel test-site #:title "Site" #:view (a-view))
  (define site (panel-site (find-panel 'test-site)))
  (check-true (srcloc? site))
  (check-regexp-match #rx"panel-test[.]rkt$" (format "~a" (srcloc-source site)))
  (check-true (exact-positive-integer? (srcloc-line site)))
  (unregister-panel! 'test-site))
