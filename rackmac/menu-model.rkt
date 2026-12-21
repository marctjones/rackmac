#lang racket/base
;; The menu bar as data: a pure function from the menu registries and the moment (which menus and groups
;; apply, which commands are usable) to an immutable tree of menus and items, each with a stable id. Whatever
;; draws the bar applies the model: frame.rkt keeps one racket/gui object per id and only shows, hides,
;; relabels or enables it (a Windows menu that is thrown away is never freed by racket/gui, so the bar must not
;; be rebuilt), and Rally's own-drawn bar would reconcile the same model by id. One set of menus, whatever
;; draws them.
;;
;; Ids: a command item is its command name (a symbol); a submenu is (list 'submenu title); a top menu is
;; (list 'menu title); a separator is (list 'separator menu-title group), unique within its menu.
(require racket/list)
(provide (struct-out menu-node) (struct-out item-node) (struct-out submenu-node) (struct-out separator-node)
         menu-model menu-model-signature)

(struct menu-node (id label rows) #:transparent)                               ; rows: item, submenu, separator nodes
(struct item-node (id label checkable? enabled? checked?) #:transparent)     ; label carries the shortcut
(struct submenu-node (id label) #:transparent)                               ; filled when it opens
(struct separator-node (id) #:transparent)

;; entries: what the registries hold, as plain values, in no order:
;;   commands: (list name menu-title order label checkable? enabled? checked?) for every command with #:menu
;;   submenus: (list title parent-title order)
;; order: the known top menus in bar order; always: those on the bar even when empty
;; menu-scope: title -> #t / #f / 'none (no scope: the menu shows while one of its commands is usable)
;; group-applies?: title group -> boolean (kind-scoped groups, menu-registry.rkt)
(define (menu-model #:commands commands #:submenus submenus #:order order #:always always
                    #:menu-scope menu-scope #:group-applies? group-applies?)
  (define known (append order
                        (remove-duplicates
                         (filter (lambda (t) (not (member t order)))
                                 (append (map cadr commands) (map cadr submenus))))))
  (define (applies? title)
    (or (and (member title always) #t)
        (let ([scope (menu-scope title)])
          (if (eq? scope 'none)
              (or (for/or ([s (in-list submenus)]) (equal? (cadr s) title))
                  (for/or ([c (in-list commands)]) (and (equal? (cadr c) title) (list-ref c 5))))
              (and scope #t)))))
  (for*/list ([title (in-list known)]
              #:when (applies? title)
              [rows (in-value (menu-rows title commands submenus group-applies?))]
              #:when (pair? rows))
    (menu-node (list 'menu title) title rows)))

(define (row-order r) (caddr r))

(define (menu-rows title commands submenus group-applies?)
  (define mine (sort (filter (lambda (r) (and (equal? (cadr r) title) (group-applies? title (quotient (row-order r) 10))))
                             (append commands submenus))
                     < #:key row-order))
  (reverse
   (for/fold ([acc '()] [prev #f] #:result acc) ([r (in-list mine)])
     (define group (quotient (row-order r) 10))
     (define node
       (if (= 7 (length r))
           (item-node (car r) (list-ref r 3) (list-ref r 4) (list-ref r 5) (list-ref r 6))
           (submenu-node (list 'submenu (car r)) (car r))))
     (values (if (and prev (not (= group prev)))
                 (list* node (separator-node (list 'separator title group)) acc)
                 (cons node acc))
             group))))

;; What a native bar must match: the menus and rows with their ids, labels and kinds, without the
;; moment-to-moment enabled and checked states (racket/gui asks those when a menu opens).
(define (menu-model-signature model)
  (for/list ([m (in-list model)])
    (cons (menu-node-id m)
          (for/list ([r (in-list (menu-node-rows m))])
            (cond [(item-node? r) (list (item-node-id r) (item-node-label r) (item-node-checkable? r))]
                  [(submenu-node? r) (submenu-node-id r)]
                  [else (separator-node-id r)])))))
