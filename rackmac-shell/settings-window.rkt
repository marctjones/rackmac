#lang racket/base
;; The Settings window: a line for each settings-item of the registry (settings.rkt), in its section, or those with the words that are typed. The
;; lines of a part come and go with it. What is chosen applies at once and there is nothing to confirm; a button takes one setting back.
(require racket/contract/base racket/list racket/math racket/string
         (only-in "../rally/rally/main.rkt" action action? button choice column computed element? focus! has-the-words? list-source list-view number-field open-window row scroll-area signal
                  signal-map signal-peek signal-ref signal-set! signal-view
                  switch text text-field window-closed? window-content window-to-front! window?)
         "../rackmac-kernel/main.rkt" "look.rkt" "registry-changes.rkt" "settings.rkt" "stop.rkt" "surface-text.rkt")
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
;; The kinds of document that can have values of their own: (cons kind words), with #f for all documents.
(define (kinds-offered)
  (cons '(#f . "All documents")
        (filter (lambda (k) (registry-lookup 'document-kind (car k))) '((markdown . "Markdown notes") (docx . ".docx documents") (code . "Code")))))
(define (for-one-kind? e)
  (define spec (registry-lookup 'setting (entry-key e)))
  (and spec (not (button-item? (entry-value e))) (memq 'kind (setting-spec-scopes (entry-value spec))) #t))

(define (settings-page)
  (define changes (registry-signal))      ; what is set is a change of the registry too, and then the lines stay as they are
  (define words (signal ""))
  (define kind (signal #f))
  (define kinds (kinds-offered))
  (define found
    (computed (lambda ()
                (signal-ref changes)
                (define typed (signal-ref words))
                (define its (signal-ref kind))
                (cons its (filter (lambda (e) (and (or (not its) (for-one-kind? e)) (has-the-words? typed (words-of e)))) (items))))
              #:equal? (lambda (a b) (and (eq? (car a) (car b)) (equal? (map entry-id (cdr a)) (map entry-id (cdr b)))))))
  (define (use-usual!)
    (define its (signal-peek kind))
    (reset-settings! (for/list ([e (in-list (items))] #:when (if its (for-one-kind? e) (not (button-item? (entry-value e))))) (entry-key e)) its))
  (define (find!)
    (define field (named-in (window-content shown) "Find a Setting"))
    (when field (focus! field)))
  (define lines
    (signal-map (lambda (now) (list-source (cdr now) #:key entry-id #:label (lambda (e) (setting-line e (car now))))) found))
  (column #:align 'stretch
          #:keys (hasheq (list (shortcut-mod) #\f) find!)
          (row #:padding 20 #:gap 8 #:align 'center
               (text-field words #:name "Find a Setting" #:placeholder "Find a setting" #:grow 1
                           #:on-change (lambda (typed) (signal-set! words typed)))
               (choice (map cdr kinds) #:name "Settings For" #:selection (signal-map (lambda (k) (index-where kinds (lambda (o) (eq? (car o) k)))) kind)
                       #:on-change (lambda (i) (signal-set! kind (car (list-ref kinds i))))))
          (list-view #:source lines #:name "Shown Settings" #:selection 'many #:height 140 #:empty "No setting has these words.")
          (scroll-area #:grow 1 (signal-view found (lambda (now) (settings-found (cdr now) (car now)))))
          (row #:padding 20 (button "Use the Usual Settings" #:action use-usual!))))
;; The text of one setting: its name, and its value when it has one.
(define (setting-line e kind)
  (define item (entry-value e))
  (define label (settings-item-label item))
  (if (button-item? item)
      label
      (format "~a: ~a" label (signal-peek (setting-signal (entry-key e) kind)))))
(define (button-item? item) (and (pair? (settings-item-control item)) (eq? (car (settings-item-control item)) 'button)))
(define (settings-found entries kind)
  (apply column #:padding 20 #:gap 24 #:align 'stretch
         (if (null? entries)
             (list (text "No setting has these words." #:foreground 'text-2))
             (for/list ([its (in-list (group-by (lambda (e) (settings-item-section (entry-value e))) entries))]) (section its kind)))))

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

(define (section entries kind)
  (apply column #:gap 12 #:align 'stretch
         (text (settings-item-section (entry-value (first entries))) #:style-class 'heading)
         (for/list ([e (in-list entries)]) (line (entry-key e) (entry-value e) kind))))
(define (line name item kind)
  (define label (settings-item-label item))
  (define help (settings-item-help item))
  (row #:gap 16 #:align 'center
       (column #:grow 1 #:gap 2 #:align 'stretch
               (text label)
               (and help (text help #:font 'caption #:foreground 'text-2 #:wrap? #t)))
       (and (not (button-item? item))
            (button (if kind "As in All" "Usual") #:name (string-append (if kind "As in All Documents: " "Back to Usual: ") label) #:style-class 'subtle
                    #:visible? (changed-signal name kind) #:action (lambda () (reset-settings! (list name) kind))))
       ;; a part's may not fit its setting, such as a switch for a number, and the other lines are there all the same
       (with-handlers ([exn:fail? (lambda (_) (text "This cannot be shown." #:foreground 'text-2))])
         (control name item kind))))
;; Whether it is another than when nobody has set it, or for a kind, whether that has a value of its own.
(define (changed-signal name kind)
  (define changes (registry-signal))
  (define now (setting-signal name))
  (computed (lambda ()
              (signal-ref changes)
              (define spec (registry-lookup 'setting name))
              (and spec
                   (if kind
                       (setting-of-kind? name kind)
                       (not (equal? (signal-ref now) (setting-spec-default (entry-value spec)))))))))

(define (control name item kind)
  (define label (settings-item-label item))
  (define (choose! value) (set-setting! name value kind))
  (define now (setting-signal name kind))
  (define its (settings-item-control item))
  (cond
    [(eq? its 'switch) (switch "" #:name label #:checked? now #:on-change choose!)]
    [(eq? its 'text) (text-field now #:name label #:width 200 #:on-change (lambda (s) (choose! (string->immutable-string s))))]
    [(eq? (first its) 'number)
     (number-field (signal-map exact-round now) #:name label #:width 90 #:min (second its) #:max (third its)
                   #:on-change (lambda (n) (choose! (exact-round n))))]
    [(memq (first its) '(choice choice-of))
     (define all (if (eq? (first its) 'choice) (rest its) ((second its))))
     (define options (map car all))
     (choice (map cdr all) #:name label #:selection (signal-map (lambda (v) (index-of options v)) now)
             #:on-change (lambda (i) (choose! (list-ref options i))))]
    [else (button (second its) #:name (string-append label ": " (second its)) #:action (lambda () ((third its) shown)))]))
