#lang racket/base
;; The Settings window: a line for each settings-item of the registry (settings.rkt), in its section. What is chosen applies at
;; once and there is nothing to confirm.
(require racket/contract/base racket/list racket/math
         (only-in "../rally/rally/main.rkt" action action? button choice column element? number-field open-window row scroll-area signal-map
                  switch text text-field window-closed? window-to-front! window?)
         "../rackmac-kernel/main.rkt" "look.rkt" "settings.rkt" "stop.rkt")
(provide (contract-out [settings-action (-> (-> window?) action?)]))   ; Settings…, given what opens the window it is in front of

(define shown #f)
(define (settings-action owner)
  (action 'settings "Settings\u2026" #:keys '((meta #\,))
          #:run (lambda ()
                  (if (and shown (not (window-closed? shown)))
                      (window-to-front! shown)
                      (set! shown (open-window (hear-stop! (settings-page)) #:title "Settings" #:width 520 #:height 620 #:min-width 380 #:min-height 240
                                               #:menu-bar? #f #:follow-appearance window-theme #:owner (owner)))))))

(define (settings-page)
  (define entries (remove-duplicates (registry-entries 'settings-item) #:key entry-key))   ; the newest of a name is first
  (define sorted (sort entries < #:key (lambda (e) (settings-item-order (entry-value e)))))
  (define sections (group-by (lambda (e) (settings-item-section (entry-value e))) sorted))
  (define names (for/list ([e (in-list sorted)] #:unless (button-item? (entry-value e))) (entry-key e)))
  (column #:align 'stretch
          (scroll-area #:grow 1 (apply column #:padding 20 #:gap 24 #:align 'stretch (map section sections)))
          (row #:padding 20 (button "Use the Usual Settings" #:action (lambda () (reset-settings! names))))))
(define (button-item? item) (and (pair? (settings-item-control item)) (eq? (car (settings-item-control item)) 'button)))

(define (section entries)
  (apply column #:gap 12 #:align 'stretch
         (text (settings-item-section (entry-value (first entries))) #:style-class 'heading)
         (for/list ([e (in-list entries)]) (line (entry-key e) (entry-value e)))))
(define (line name item)
  (define help (settings-item-help item))
  (row #:gap 16 #:align 'center
       (column #:grow 1 #:gap 2 #:align 'stretch
               (text (settings-item-label item))
               (and help (text help #:font 'caption #:foreground 'text-2 #:wrap? #t)))
       ;; a part's may not fit its setting, such as a switch for a number, and the other lines are there all the same
       (with-handlers ([exn:fail? (lambda (_) (text "This cannot be shown." #:foreground 'text-2))])
         (control name item))))

(define (control name item)
  (define label (settings-item-label item))
  (define (choose! value) (set-setting! name value))
  (define its (settings-item-control item))
  (cond
    [(eq? its 'switch) (switch "" #:name label #:checked? (setting-signal name) #:on-change choose!)]
    [(eq? its 'text) (text-field (setting-signal name) #:name label #:width 200 #:on-change (lambda (s) (choose! (string->immutable-string s))))]
    [(eq? (first its) 'number)
     (number-field (signal-map exact-round (setting-signal name)) #:name label #:width 90 #:min (second its) #:max (third its)
                   #:on-change (lambda (n) (choose! (exact-round n))))]
    [(memq (first its) '(choice choice-of))
     (define all (if (eq? (first its) 'choice) (rest its) ((second its))))
     (define options (map car all))
     (choice (map cdr all) #:name label #:selection (signal-map (lambda (v) (index-of options v)) (setting-signal name))
             #:on-change (lambda (i) (choose! (list-ref options i))))]
    [else (button (second its) #:name (string-append label ": " (second its)) #:action (lambda () ((third its) shown)))]))
