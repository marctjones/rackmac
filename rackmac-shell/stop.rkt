#lang racket/base
;; The ways out that no part can take away (docs/SERVICES.md §6; rackmac #134, #942): Stop, and starting again in safe mode, which
;; launch.rkt adds. The keys of Stop are heard before any element, menu or key binding, and the menu that has both is put into the menu
;; bar after a part arranged the rest.
;;
;; The window hears keys while it does not wait for a command itself: a key or a menu lets it go on after a moment
;; (run-from-window!), and so does typing (typing.rkt).
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" action action? bar-menu element? while-attached!)
         (only-in "../rally/rally/element.rkt" element-root-of root-add-key-hook! root-remove-key-hook! shortcut-matches?)
         "../rackmac-kernel/main.rkt" "pattern-search.rkt")
(provide
 (contract-out
  [stop-chord? (-> key-chord? boolean?)]
  [also-stops! (-> (-> any) void?)]          ; what else Stop ends: it is quick, and does nothing when there is nothing to end
  [hear-stop! (-> element? element?)]
  [add-way-out! (-> (-> action?) void?)]     ; what makes its entry, asked when the window opens
  [ways-out-menu (-> any/c)]))

(define chord (key-chord "Mod+."))
(define stop-shortcut '(meta #\.))   ; the same, as Rally writes it
(define (stop-chord? c) (equal? c chord))

;; A pattern that Find looks for is no command, and is stopped too, and so is what others have added.
(define others '())
(define (also-stops! proc) (set! others (cons proc others)))
(define (stop-all!)
  (stop-finding!)
  (for ([o (in-list others)]) (o))
  (stop!))

;; el: an element of the window. Escape stops too, and goes on to whatever else it does there, such as closing a menu. With nothing
;; running, Stop does nothing.
(define (hear-stop! el)
  (while-attached! el
    (lambda ()
      (define root (element-root-of el))
      (define (hear type key mods)
        (define own? (and (eq? type 'key-down) (shortcut-matches? stop-shortcut key mods)))
        (when (or own? (and (eq? type 'key-down) (eq? key 'escape) (null? mods))) (stop-all!))
        own?)
      (root-add-key-hook! root hear)
      (lambda () (root-remove-key-hook! root hear)))))

(define ways-out (list (lambda () (action 'stop "&Stop the Running Command" #:keys (list stop-shortcut) #:run stop-all!))))
(define (add-way-out! make) (set! ways-out (append ways-out (list make))))
(define (ways-out-menu) (apply bar-menu "&Help" (for/list ([make (in-list ways-out)]) (make))))
