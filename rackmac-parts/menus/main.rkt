#lang rackmac/part
;; Rackmac's menus and toolbar: everything in the menu it asks for, with a line between the groups. A menu with nothing in it is left out.
(require rackmac/shell racket/list)
(provide start)

(define (start _grants)
  (provide-service! 'menus #:menu-bar menu-bar #:context-menu in-groups)
  (provide-service! 'toolbar in-groups))

(define (menu-bar menus offers)
  (for*/list ([m (in-list menus)]
              [its (in-value (filter (lambda (o) (eq? (offered-menu o) (menu-heading-name m))) offers))]
              #:when (pair? its))
    (menu-section (menu-heading-title m) (in-groups its))))

(define (in-groups offers)
  (append* (add-between (map (lambda (group) (map offered-key group)) (group-by offered-group offers)) '(separator))))
