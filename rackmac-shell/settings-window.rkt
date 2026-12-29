#lang racket/base
;; The Settings window: a line for each settings-item of the registry (settings.rkt), in its section, or those with the words that are typed. The
;; lines of a part come and go with it. What is chosen applies at once and there is nothing to confirm; a button takes one setting back.
(require racket/contract/base racket/list racket/math racket/path racket/string
         (only-in "../rally/rally/main.rkt" action action? button choice column computed element? focus! has-the-words? list-source list-view number-field open-window row scroll-area set-property! signal
                  signal-map signal-peek signal-ref signal-set! signal-view
                  switch text text-field theme-families theme-family-id theme-family-name window-closed? window-content window-to-front! window?)
         (only-in "../rally/rally-kit/theme-picker.rkt" theme-picker)
         "../rackmac-kernel/main.rkt" (only-in "files.rkt" kinds-in-settings) "folders.rkt" "look.rkt" "registry-changes.rkt" "settings.rkt" "stop.rkt" "surface-text.rkt" "workspace.rkt")
(provide (contract-out [settings-action (-> (-> window?) action?)]      ; Settings…, given what opens the window it is in front of
                       [open-settings! (-> (-> window?) window?)]))

(define shown #f)
(define (settings-action owner)
  (action 'settings "Settings\u2026" #:keys '((meta #\,)) #:run (lambda () (void (open-settings! owner)))))
(define (open-settings! owner)
  (if (and shown (not (window-closed? shown)))
      (window-to-front! shown)
      (begin
        (set! shown (open-window (hear-stop! (settings-page)) #:title "Settings" #:width 520 #:height 620 #:min-width 380 #:min-height 240
                                 #:menu-bar? #f #:follow-appearance window-theme #:owner (owner)))
        (focus! (named-in (window-content shown) "Find a Setting"))))      ; so a screen reader says more than the window's name, and a setting is found by typing
  shown)

(define (items)
  (define entries (remove-duplicates (registry-entries 'settings-item) #:key entry-key))   ; the newest of a name is first
  (sort entries < #:key (lambda (e) (settings-item-order (entry-value e)))))
;; The places that can have values of their own, as settings.rkt has them: (cons place words). A folder is offered when it is one of the notes', when the document in front
;; is in it, when it has values already, and while it is the one that is shown.
(define (places-offered shown)
  (define record (let ([w (signal-ref workspace-signal)]) (and (active-view w) (view-record w (active-view w)))))
  (define source (and record (document-record-source record)))
  (define folders
    (remove-duplicates
     (map path->directory-path (append (all-notes-folders) (if source (list (path-only source)) '()) (folders-with-settings) (if (path? shown) (list shown) '())))))
  (append '((#f . "All documents"))
          (kinds-in-settings)
          (for/list ([f (in-list folders)]) (cons f (folder-words f folders)))))
;; Its name, and where it is when another has that name too.
(define (folder-words folder folders)
  (define (name f) (let-values ([(_above its _dir?) (split-path f)]) (path->string (if (path? its) its f))))
  (format "Folder ~a" (if (> (count (lambda (f) (equal? (name f) (name folder))) folders) 1) (path->string folder) (name folder))))
(define (for-place? e place)
  (define spec (registry-lookup 'setting (entry-key e)))
  (and spec (not (button-item? (entry-value e))) (memq (cond [(not place) 'everywhere] [(symbol? place) 'kind] [else 'folder]) (setting-spec-scopes (entry-value spec))) #t))

(define (settings-page)
  (define changes (registry-signal))      ; what is set is a change of the registry too, and then the lines stay as they are
  (define words (signal ""))
  (define place (signal #f))
  (define places (computed (lambda () (signal-ref changes) (places-offered (signal-ref place))) #:equal? equal?))
  (define found
    (computed (lambda ()
                (signal-ref changes)
                (define typed (signal-ref words))
                (define its (signal-ref place))
                (cons its (filter (lambda (e) (and (or (not its) (for-place? e its)) (has-the-words? typed (words-of e)))) (items))))
              #:equal? (lambda (a b) (and (equal? (car a) (car b)) (equal? (map entry-id (cdr a)) (map entry-id (cdr b)))))))
  (define (use-usual!)
    (define its (signal-peek place))
    (reset-settings! (for/list ([e (in-list (items))] #:when (if its (for-place? e its) (not (button-item? (entry-value e))))) (entry-key e)) its))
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
               (signal-view places (lambda (all)
                                     (choice (map cdr all) #:name "Settings For" #:selection (signal-map (lambda (p) (index-where all (lambda (o) (equal? (car o) p)))) place)
                                             #:on-change (lambda (i) (signal-set! place (car (list-ref all i))))))))
          (list-view #:source lines #:name "Shown Settings" #:selection 'many #:height 140 #:empty "No setting has these words.")
          (scroll-area #:grow 1 (signal-view found (lambda (now) (settings-found (cdr now) (car now)))))
          (row #:padding 20 (button "Use the Usual Settings" #:action use-usual!))))
;; The text of one setting: its name, and its value when it has one.
(define (setting-line e place)
  (define item (entry-value e))
  (define label (settings-item-label item))
  (if (button-item? item)
      label
      (string-append label ": " (value-words (settings-item-control item) (signal-peek (setting-signal (entry-key e) place))))))
;; As its line below has it.
(define (value-words its value)
  (cond [(eq? its 'switch) (if value "On" "Off")]
        [(eq? its 'themes) (or (for/first ([f (in-list theme-families)] #:when (eq? (theme-family-id f) value)) (theme-family-name f)) (format "~a" value))]
        [(and (pair? its) (memq (first its) '(choice choice-of))) (cond [(assoc value (choices-of its)) => cdr] [else (format "~a" value)])]
        [else (format "~a" value)]))
(define (choices-of its) (if (eq? (first its) 'choice) (rest its) ((second its))))
(define (button-item? item) (and (pair? (settings-item-control item)) (eq? (car (settings-item-control item)) 'button)))
(define (settings-found entries place)
  (apply column #:padding 20 #:gap 24 #:align 'stretch
         (and (path? place) (text "For what is in this folder. What is set for a kind of document goes before it." #:font 'caption #:foreground 'text-2 #:wrap? #t))
         (if (null? entries)
             (list (text "No setting has these words." #:foreground 'text-2))
             (for/list ([its (in-list (group-by (lambda (e) (settings-item-section (entry-value e))) entries))]) (section its place)))))

;; What a setting is found by: all that its line says, what it does, and the choices there are.
(define (words-of e)
  (define item (entry-value e))
  (define its (settings-item-control item))
  (define spec (registry-lookup 'setting (entry-key e)))
  (define choices
    (cond [(eq? its 'themes) (map theme-family-name theme-families)]
          [(and (pair? its) (eq? (first its) 'choice)) (map cdr (rest its))]
          [else '()]))
  (string-join (append (list (settings-item-section item) (settings-item-label item) (or (settings-item-help item) "")
                             (if spec (setting-spec-doc (entry-value spec)) ""))
                       choices)
               " "))

(define (section entries place)
  (apply column #:gap 12 #:align 'stretch
         (text (settings-item-section (entry-value (first entries))) #:style-class 'heading)
         (for/list ([e (in-list entries)]) (line (entry-key e) (entry-value e) place))))
(define (line name item place)
  (define label (settings-item-label item))
  (define help (settings-item-help item))
  (define explained (and help (text help #:font 'caption #:foreground 'text-2 #:wrap? #t)))
  (define words (column #:grow 1 #:gap 2 #:align 'stretch (text label) explained))
  (define back
    (and (not (button-item? item))
         (button (if place "As in All" "Usual") #:name (string-append (if place "As in All Documents: " "Back to Usual: ") label) #:style-class 'subtle
                 #:visible? (changed-signal name place) #:action (lambda () (reset-settings! (list name) place)))))
  ;; a part's may not fit its setting, such as a switch for a number, and the other lines are there all the same
  (define its
    (with-handlers ([exn:fail? (lambda (_) (text "This cannot be shown." #:foreground 'text-2))])
      (control name item place)))
  (when explained (set-property! its 'described-by (list explained)))    ; a screen reader says it after the control's name
  (if (eq? (settings-item-control item) 'themes)      ; too wide to stand beside its words
      (column #:gap 8 #:align 'stretch (row #:gap 16 #:align 'center words back) its)
      (row #:gap 16 #:align 'center words back its)))
;; Whether it is another than when nobody has set it, or for a place, whether that has a value of its own.
(define (changed-signal name place)
  (define changes (registry-signal))
  (define now (setting-signal name))
  (computed (lambda ()
              (signal-ref changes)
              (define spec (registry-lookup 'setting name))
              (and spec
                   (if place
                       (setting-set-in? name place)
                       (not (equal? (signal-ref now) (setting-spec-default (entry-value spec)))))))))

(define (control name item place)
  (define label (settings-item-label item))
  (define (choose! value) (set-setting! name value place))
  (define now (setting-signal name place))
  (define its (settings-item-control item))
  (cond
    [(eq? its 'switch) (switch "" #:name label #:checked? now #:on-change choose!)]
    [(eq? its 'themes) (theme-picker #:value now #:on-change choose!)]
    [(eq? its 'text) (text-field now #:name label #:width 200 #:on-change (lambda (s) (choose! (string->immutable-string s))))]
    [(eq? (first its) 'number)
     (number-field (signal-map exact-round now) #:name label #:width 90 #:min (second its) #:max (third its)
                   #:on-change (lambda (n) (choose! (exact-round n))))]
    [(memq (first its) '(choice choice-of))
     (define all (choices-of its))
     (define options (map car all))
     (choice (map cdr all) #:name label #:selection (signal-map (lambda (v) (index-of options v)) now)
             #:on-change (lambda (i) (choose! (list-ref options i))))]
    [else (button (second its) #:name (string-append label ": " (second its)) #:action (lambda () ((third its) shown)))]))
