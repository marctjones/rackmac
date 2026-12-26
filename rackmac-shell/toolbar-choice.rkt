#lang racket/base
;; What a person did to the toolbar (rackmac #964): the buttons that were taken off, the commands that were added, and an order of their own. Three settings
;; hold it, so it is with the person's other settings, and the parts' buttons are changed in nothing but what shows.
;;
;; An order is a list of names. The buttons in it that show take each other's places, and the rest stay where they are; so an order made over a note
;; does nothing odd over a table, which has other buttons.
(require racket/contract/base racket/list "../rackmac-kernel/main.rkt" "entries.rkt" "settings.rkt")
(provide
 (contract-out
  [added-to-toolbar (-> any/c (listof symbol?))]          ; in a scope chain
  [taken-off-toolbar (-> any/c (listof symbol?))]
  ;; The buttons in the person's order. name-of: gives a button's name.
  [in-persons-order (-> any/c list? (-> any/c symbol?) list?)]
  [in-order (-> (listof symbol?) list? (-> any/c symbol?) list?)]
  [add-to-toolbar! (-> symbol? void?)]
  [take-off-toolbar! (-> symbol? void?)]
  ;; Changes places with the one before or after it, among those that show.
  [move-in-toolbar! (-> symbol? (or/c -1 1) (listof symbol?) void?)]
  [toolbar-changed? (-> boolean?)]
  [usual-toolbar! (-> void?)]))

(define (declare! name doc)
  (void (register! 'setting name (make-setting-spec name (listof symbol?) '() #:doc doc #:scopes '(everywhere)))))
(declare! 'toolbar.added "The commands that you added to the toolbar.")
(declare! 'toolbar.taken-off "The buttons that you took off the toolbar.")
(declare! 'toolbar.order "The order that you gave the buttons of the toolbar.")
(define all '(toolbar.added toolbar.taken-off toolbar.order))

(define (added-to-toolbar chain) (setting-ref 'toolbar.added chain))
(define (taken-off-toolbar chain) (setting-ref 'toolbar.taken-off chain))
(define (in-persons-order chain buttons name-of) (in-order (setting-ref 'toolbar.order chain) buttons name-of))
(define (in-order order buttons name-of)
  (define (its-own? b) (memq (name-of b) order))
  (define moved (sort (filter its-own? buttons) < #:key (lambda (b) (index-of order (name-of b)))))
  (for/fold ([left moved] [placed '()] #:result (reverse placed)) ([b (in-list buttons)])
    (if (its-own? b) (values (rest left) (cons (first left) placed)) (values left (cons b placed)))))

(define (add-to-toolbar! name)
  (define off (setting-now 'toolbar.taken-off))
  (define added (setting-now 'toolbar.added))
  (if (memq name off)
      (set-setting! 'toolbar.taken-off (remq name off))
      (set-setting! 'toolbar.added (if (memq name added) added (append added (list name))))))
(define (take-off-toolbar! name)
  (define added (setting-now 'toolbar.added))
  (if (memq name added)
      (set-setting! 'toolbar.added (remq name added))
      (set-setting! 'toolbar.taken-off (append (setting-now 'toolbar.taken-off) (list name)))))
(define (move-in-toolbar! name step shown)
  (define from (index-of shown name))
  (define to (and from (+ from step)))
  (when (and to (< -1 to (length shown)))
    (define now (list-set (list-set shown from (list-ref shown to)) to name))
    (set-setting! 'toolbar.order (append now (remq* now (setting-now 'toolbar.order))))))
(define (toolbar-changed?) (ormap (lambda (name) (pair? (setting-now name))) all))
(define (usual-toolbar!) (reset-settings! all))

(void (register! 'settings-item 'toolbar.usual
                 (settings-item "Toolbar" "A right click on a button moves it or takes it off, and Add to Toolbar in Find a Command adds one." "Window" 16
                                (list 'button "Usual Buttons" (lambda (_window) (usual-toolbar!))))))
