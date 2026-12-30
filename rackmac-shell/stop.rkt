#lang racket/base
;; The ways out that no part can take away (docs/SERVICES.md §6; rackmac #134, #942): Stop, and starting again in safe mode, which
;; launch.rkt adds. The keys of Stop are heard before any element, menu or key binding, and the menu that has both is put into the menu
;; bar after a part arranged the rest.
;;
;; The window hears keys while it does not wait for a command itself: a key or a menu lets it go on after a moment
;; (run-from-window!), and so does typing (typing.rkt).
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" action action? bar-menu current-key-profile element? key-profile-id)
         (only-in "../rally/rally/element.rkt" element-root-of root-add-key-hook! root-remove-key-hook! shortcut-matches?)
         "../rackmac-kernel/main.rkt" "pattern-search.rkt" (only-in "../rackmac-elements/owners.rkt" while-attached!))
(provide
 (contract-out
  [stop-chord? (-> key-chord? boolean?)]
  ;; What else Stop ends: it is quick, and does nothing when there is nothing to end. by-escape?: whether Escape ends it too, which closes menus all
  ;; day: not what is there to stay for a while, such as a program.
  [also-stops! (->* ((-> any)) (#:by-escape? boolean?) void?)]
  [hear-stop! (-> element? element?)]
  [add-way-out! (-> (-> action?) void?)]     ; what makes its entry, asked when the window opens
  [ways-out-menu (-> any/c)]))

(define chord (key-chord "Mod+."))
(define stop-shortcut '(meta #\.))   ; the same, as Rally writes it
(define (stop-chord? c) (equal? c chord))

;; A pattern that Find looks for is no command, and is stopped too, and so is what others have added.
(define others '())          ; (cons procedure by-escape?)
(define (also-stops! proc #:by-escape? [by-escape? #t]) (set! others (cons (cons proc by-escape?) others)))
(define (stop-all! #:escape? [escape? #f])
  (stop-finding!)
  (for ([o (in-list others)] #:when (or (cdr o) (not escape?))) ((car o)))
  (stop!))
(also-stops! stop-programs! #:by-escape? #f)     ; those that parts have running

;; Ctrl+G is Escape under Emacs's keys. Here a key comes as it was pressed.
(define (escape? key mods)
  (or (and (eq? key 'escape) (null? mods))
      (and (eq? (key-profile-id (current-key-profile)) 'emacs) (shortcut-matches? '(control #\g) key mods))))

;; el: an element of the window. Escape stops too, and goes on to whatever else it does there, such as closing a menu. With nothing
;; running, Stop does nothing.
(define (hear-stop! el)
  (while-attached! el
    (lambda ()
      (define root (element-root-of el))
      (define (hear type key mods)
        (define own? (and (eq? type 'key-down) (shortcut-matches? stop-shortcut key mods)))
        (cond [own? (stop-all!)]
              [(and (eq? type 'key-down) (escape? key mods)) (stop-all! #:escape? #t)])
        own?)
      (root-add-key-hook! root hear)
      (lambda () (root-remove-key-hook! root hear)))))

(define ways-out (list (lambda () (action 'stop "&Stop the Running Command" #:keys (list stop-shortcut) #:run (lambda () (stop-all!))))))
(define (add-way-out! make) (set! ways-out (append ways-out (list make))))
(define (ways-out-menu) (apply bar-menu "&Help" (for/list ([make (in-list ways-out)]) (make))))
