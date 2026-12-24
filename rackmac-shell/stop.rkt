#lang racket/base
;; The ways out that no part can take away (docs/SERVICES.md §6; rackmac #134, #942): Stop, and starting again in safe mode. The
;; keys of Stop are heard before any element, menu or key binding, and the menu that has both is put into the menu bar after a
;; part arranged the rest.
;;
;; The window hears keys while it does not wait for a command itself: a key or a menu lets it go on after a moment
;; (run-from-window!), and typing waits until its edit is made (#932).
(require compiler/find-exe racket/contract/base racket/runtime-path
         (only-in "../rally/main.rkt" action action? bar-menu element? while-attached!)
         (only-in "../rally/element.rkt" element-root-of root-add-key-hook! root-remove-key-hook! shortcut-matches?)
         "../rackmac-kernel/main.rkt")
(provide
 (contract-out
  [stop-chord? (-> key-chord? boolean?)]
  [hear-stop! (-> element? element?)]
  ;; restart!: closes the window, once the person has saved or given up what is not saved, and then calls start-again-after!.
  [ways-out-menu (-> #:restart! (-> any) any/c)]
  [start-again-after! (-> void?)]
  [start-again-if-asked! (-> void?)]))

(define chord (key-chord "Mod+."))
(define stop-shortcut '(meta #\.))   ; the same, as Rally writes it
(define (stop-chord? c) (equal? c chord))

;; el: an element of the window. Escape stops too, and goes on to whatever else it does there, such as closing a menu. With nothing
;; running, Stop does nothing.
(define (hear-stop! el)
  (while-attached! el
    (lambda ()
      (define root (element-root-of el))
      (define (hear type key mods)
        (define own? (and (eq? type 'key-down) (shortcut-matches? stop-shortcut key mods)))
        (when (or own? (and (eq? type 'key-down) (eq? key 'escape) (null? mods))) (stop!))
        own?)
      (root-add-key-hook! root hear)
      (lambda () (root-remove-key-hook! root hear)))))

(define (ways-out-menu #:restart! restart!)
  (bar-menu "&Help"
            (action 'stop "&Stop the Running Command" #:keys (list stop-shortcut) #:run stop!)
            (action 'restart (if (safe-mode?) "&Restart with Your Own Parts" "&Restart in Safe Mode") #:run restart!)))

;; ---- starting again ---------------------------------------------------------------------------------

;; Only one Rackmac runs, so the new one is started when this one is done.
(define asked? #f)
(define (start-again-after!) (set! asked? #t))

(define-runtime-path program "main.rkt")
(define (start-again-if-asked!)
  (when asked?
    (define (own port) (and (file-stream-port? port) port))
    (define-values (_process out in err)
      (parameterize ([current-subprocess-custodian-mode #f])
        (apply subprocess (own (current-output-port)) (own (current-input-port)) (own (current-error-port))
               (find-exe) program (if (safe-mode?) '() '("--safe")))))
    (for ([port (in-list (list out err))] #:when port) (close-input-port port))
    (when in (close-output-port in))))
