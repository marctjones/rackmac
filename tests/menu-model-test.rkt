#lang racket/base
;; The menu bar as data (rackmac/menu-model.rkt): the model is a pure function of the registries, every node
;; has a stable id, and the signature ignores enabled/checked so a native bar is only refilled when its shape
;; changes. frame-level reuse of native menus is checked in menu-reuse-test.rkt.
(require rackunit racket/list "../rackmac/menu-model.rkt")

(define (model #:commands [commands '()] #:submenus [submenus '()] #:order [order '("File" "Edit")]
               #:always [always '("File")] #:menu-scope [scope (lambda (t) 'none)]
               #:group-applies? [group? (lambda (t g) #t)])
  (menu-model #:commands commands #:submenus submenus #:order order #:always always
              #:menu-scope scope #:group-applies? group?))

(define (cmd name menu order #:enabled? [en #t] #:checkable? [ck #f] #:checked? [cd #f])
  (list name menu order (symbol->string name) ck en cd))

(define (ids m) (map (lambda (n) (cond [(item-node? n) (item-node-id n)]
                                       [(submenu-node? n) (submenu-node-id n)]
                                       [else (separator-node-id n)]))
                     (menu-node-rows m)))

(test-case "menus keep bar order; empty menus are dropped even when always"
  (define m (model #:commands (list (cmd 'undo "Edit" 1) (cmd 'save "File" 2) (cmd 'x "Tools" 1))))
  (check-equal? (map menu-node-id m) '((menu "File") (menu "Edit") (menu "Tools")))
  (check-equal? (model) '()))

(test-case "rows sort by order and a separator falls between tens groups, with a stable id"
  (define m (car (model #:commands (list (cmd 'b "File" 12) (cmd 'a "File" 3) (cmd 'c "File" 25))
                        #:submenus (list (list "Recent" "File" 5)))))
  (check-equal? (ids m) '(a (submenu "Recent") (separator "File" 1) b (separator "File" 2) c)))

(test-case "a menu with no scope shows only while one of its commands is usable"
  (define cs (list (cmd 'go "Tools" 1 #:enabled? #f)))
  (check-equal? (model #:commands cs #:order '() #:always '()) '())
  (check-equal? (length (model #:commands (list (cmd 'go "Tools" 1)) #:order '() #:always '())) 1))

(test-case "a scoped menu follows its scope; always wins"
  (define cs (list (cmd 'go "Tools" 1) (cmd 'save "File" 1)))
  (define (scope t) (if (equal? t "Tools") #f 'none))
  (check-equal? (map menu-node-label (model #:commands cs #:menu-scope scope)) '("File"))
  (check-equal? (map menu-node-label (model #:commands cs #:menu-scope scope #:always '("File" "Tools")))
                '("File" "Tools")))

(test-case "groups that do not apply leave no rows and no stray separator"
  (define cs (list (cmd 'a "Edit" 1) (cmd 'b "Edit" 11)))
  (define m (model #:commands cs #:group-applies? (lambda (t g) (not (= g 1)))))
  (check-equal? (ids (car m)) '(a)))

(test-case "the signature ignores enabled and checked, but not labels, kinds or order"
  (define (sig . cs) (menu-model-signature (model #:commands cs)))
  (check-equal? (sig (cmd 'a "File" 1 #:enabled? #t #:checkable? #t #:checked? #t))
                (sig (cmd 'a "File" 1 #:enabled? #f #:checkable? #t #:checked? #f)))
  (check-not-equal? (sig (cmd 'a "File" 1)) (sig (cmd 'a "File" 1 #:checkable? #t)))
  (check-not-equal? (sig (cmd 'a "File" 1) (cmd 'b "File" 2)) (sig (cmd 'a "File" 2) (cmd 'b "File" 1))))

(test-case "the model is a pure function: same input, equal output"
  (define cs (list (cmd 'a "File" 1) (cmd 'b "Edit" 2)))
  (check-equal? (model #:commands cs) (model #:commands (reverse cs))))
