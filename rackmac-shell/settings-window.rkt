#lang racket/base
;; The Settings window: a line for each settings-item of the registry (settings.rkt), in its section, or those with the words that are typed. The
;; lines of a part come and go with it. What is chosen applies at once and there is nothing to confirm; a button takes one setting back.
(require racket/contract/base racket/list racket/math racket/string
         (only-in "../rally/rally/main.rkt" action action? button choice column computed element? has-the-words? number-field open-window row scroll-area signal
                  signal-map signal-ref signal-set! signal-view
                  switch text text-field window-closed? window-to-front! window?)
         "../rackmac-kernel/main.rkt" "look.rkt" "registry-changes.rkt" "settings.rkt" "stop.rkt")
(provide (contract-out [settings-action (-> (-> window?) action?)]      ; Settings…, given what opens the window it is in front of
                       [open-settings! (-> (-> window?) window?)]))

(define shown #f)
(define (settings-action owner)
  (action 'settings "Settings\u2026" #:keys '((meta #\,)) #:run (lambda () (void (open-settings! owner)))))
(define (open-settings! owner)
  (if (and shown (not (window-closed? shown)))
      (window-to-front! shown)
      (set! shown (open-window (hear-stop! (settings-page)) #:title "Settings" #:width 520 #:height 620 #:min-width 380 #:min-height 240
                               #:menu-bar? #f #:follow-appearance window-theme #:owner (owner))))
  shown)

(define (items)
  (define entries (remove-duplicates (registry-entries 'settings-item) #:key entry-key))   ; the newest of a name is first
  (sort entries < #:key (lambda (e) (settings-item-order (entry-value e)))))
(define (settings-page)
  (define changes (registry-signal))      ; what is set is a change of the registry too, and then the lines stay as they are
  (define words (signal ""))
  (define found
    (computed (lambda ()
                (signal-ref changes)
                (define typed (signal-ref words))
                (filter (lambda (e) (has-the-words? typed (words-of e))) (items)))
              #:equal? (lambda (a b) (equal? (map entry-id a) (map entry-id b)))))
  (column #:align 'stretch
          (row #:padding 20 (text-field words #:name "Find a Setting" #:placeholder "Find a setting" #:grow 1
                                       #:on-change (lambda (typed) (signal-set! words typed))))
          (scroll-area #:grow 1 (signal-view found settings-found))
          (row #:padding 20
               (button "Use the Usual Settings"
                       #:action (lambda () (reset-settings! (for/list ([e (in-list (items))] #:unless (button-item? (entry-value e))) (entry-key e))))))))
(define (button-item? item) (and (pair? (settings-item-control item)) (eq? (car (settings-item-control item)) 'button)))
(define (settings-found entries)
  (apply column #:padding 20 #:gap 24 #:align 'stretch
         (if (null? entries)
             (list (text "No setting has these words." #:foreground 'text-2))
             (map section (group-by (lambda (e) (settings-item-section (entry-value e))) entries)))))

;; What a setting is found by: all that its line says, what it does, and the choices there are.
(define (words-of e)
  (define item (entry-value e))
  (define its (settings-item-control item))
  (define spec (registry-lookup 'setting (entry-key e)))
  (define choices (if (and (pair? its) (eq? (first its) 'choice)) (map cdr (rest its)) '()))
  (string-join (append (list (settings-item-section item) (settings-item-label item) (or (settings-item-help item) "")
                             (if spec (setting-spec-doc (entry-value spec)) ""))
                       choices)
               " "))

(define (section entries)
  (apply column #:gap 12 #:align 'stretch
         (text (settings-item-section (entry-value (first entries))) #:style-class 'heading)
         (for/list ([e (in-list entries)]) (line (entry-key e) (entry-value e)))))
(define (line name item)
  (define label (settings-item-label item))
  (define help (settings-item-help item))
  (row #:gap 16 #:align 'center
       (column #:grow 1 #:gap 2 #:align 'stretch
               (text label)
               (and help (text help #:font 'caption #:foreground 'text-2 #:wrap? #t)))
       (and (not (button-item? item))
            (button "Usual" #:name (string-append "Back to Usual: " label) #:style-class 'subtle #:visible? (changed-signal name)
                    #:action (lambda () (reset-settings! (list name)))))
       ;; a part's may not fit its setting, such as a switch for a number, and the other lines are there all the same
       (with-handlers ([exn:fail? (lambda (_) (text "This cannot be shown." #:foreground 'text-2))])
         (control name item))))
;; Whether it is another than when nobody has set it.
(define (changed-signal name)
  (define spec (registry-lookup 'setting name))
  (signal-map (lambda (v) (and spec (not (equal? v (setting-spec-default (entry-value spec)))))) (setting-signal name)))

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
