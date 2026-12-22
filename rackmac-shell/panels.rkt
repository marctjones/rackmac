#lang racket/base
;; The panels service (docs/SERVICES.md §7.7; rackmac #894): draws the panels of panel.rkt, and shows and hides them.
;;
;; A panel's rows are its value's parts, in a list, or a tree where some have parts of their own. What a person can do with them is the
;; same in every panel: choose one or several, copy them, find a row by its words, run the commands that take such a value, and open
;; one, which runs its type's default command. While a panel has the focus its chosen rows are subject-signal.
;;
;; Where a panel goes and how it is drawn is the service 'panels.
(require racket/contract/base racket/list racket/set racket/string racket/treelist
         (only-in "../rally/main.rkt" action column computed focus! has-the-words? list-source list-view set-property! signal signal-map
                  signal-observe! signal-peek signal-ref signal-set! text-field tree-source while-attached!)
         "../rackmac-kernel/main.rkt" "keys.rkt" "menus.rkt" "panel.rkt" "registry-changes.rkt" "workspace.rkt")
(provide show-panel
         (contract-out
          [panel-pane (-> symbol? #:on-open (-> view-id? any) any/c)]
          [panel-focused! (-> (or/c #f symbol?) void?)]))

;; ---- the service ------------------------------------------------------------------------------------

(define (current-chain) (context-scope (front-context (signal-peek workspace-signal))))
(define (front-context w) (make-context w #:view (active-view w) #:source 'menu))

;; The element of a panel's pane. on-open: called with the front view once a row was opened, by Return or a click, so that the
;; keyboard can go to the document it acted in. Moving along the rows opens none.
(define (panel-pane name #:on-open on-open) ((hash-ref (service-ref 'panels (current-chain)) 'view) name on-open))

(define-command (show-panel [panel symbol-type])
  #:title "Show or Hide Panel" #:help "Shows a panel beside the documents, or hides it."
  (let* ([w (context-workspace ctx)] [layout (shown-layout w)] [found (panel-named panel)])
    (unless found (raise-arguments-error 'show-panel "there is no such panel" "panel" panel))
    (make-transaction 'workspace
                      (layout-change (if (panel-in-front? layout panel)
                                         (take-panel-away panel layout)
                                         ((hash-ref (service-ref 'panels (context-scope ctx)) 'place) panel (panel-place found) layout)))
                      #:base (workspace-version w) #:undoable? #f)))

;; ---- the rows ---------------------------------------------------------------------------------------

;; key: its own among all the rows, also where two parts have one key. path: the parts' keys from the panel's value down to it.
(struct part (key path value children) #:transparent)
(define (parts-of value [parent-key '()] [parent-path '()])
  (for/fold ([seen (hash)] [parts '()] #:result (reverse parts)) ([v (in-treelist (present-parts value))])
    (define k (present-key v))
    (define nth (hash-ref seen k 0))
    (define key (list* nth k parent-key))
    (define path (append parent-path (list k)))
    (values (hash-set seen k (add1 nth)) (cons (part key path v (parts-of v key path)) parts))))

(define (cells v) (if (presentable-implements? v 'present-cells) (present-cells v) (list (present-title v))))
(define (label p) (let ([cs (cells (part-value p))]) (if (null? cs) "" (first cs))))
(define (more-cells p) (let ([cs (cells (part-value p))]) (if (null? cs) '() (rest cs))))

;; The parts with the words, and those that such a part is in.
(define (with-words parts words)
  (for*/list ([p (in-list parts)]
              [children (in-value (with-words (part-children p) words))]
              #:when (or (pair? children) (has-the-words? words (string-join (cells (part-value p)) " "))))
    (struct-copy part p [children children])))
;; Every part, in the order of the rows.
(define (all-parts parts) (append-map (lambda (p) (cons p (all-parts (part-children p)))) parts))

;; What the procedure of a panel says, or otherwise when it fails, which the kernel has reported.
(define (ask proc ctx otherwise) (with-handlers ([exn:fail? (lambda (_) otherwise)]) (proc ctx)))

;; ---- opening a row ----------------------------------------------------------------------------------

;; The command that opens a value of the type: its own default, or its nearest parent's.
(define (default-command type)
  (define (type-named name) (let ([e (registry-lookup 'presentation-type name)]) (and e (entry-value e))))
  (define t (and type (type-named type)))
  (and t (for/or ([name (in-list (cons type (presentation-type-ancestors t (current-registry))))])
           (define its (type-named name))
           (and its (presentation-type-default its)))))

;; ---- the element ------------------------------------------------------------------------------------

;; The panel that has the focus, or had it last; #f while that is a document.
(define front-panel (signal #f))
(define (panel-focused! name)
  (signal-set! front-panel name)
  (unless name (void (signal-set! subject-signal no-subject))))

(define (default-view name on-open)
  (define p (or (panel-named name) (raise-arguments-error 'panel-pane "there is no such panel" "panel" name)))
  (define changes (registry-signal))
  (define parts     ; none once the panel is gone from the registry
    (computed (lambda ()
                (signal-ref changes)
                (define now (panel-named name))
                (define ctx (front-context (signal-ref workspace-signal)))
                (if now (parts-of (ask (panel-value now) ctx '())) '()))))

  (define finding? (signal #f))
  (define words (signal ""))
  (define shown (signal-map (lambda (parts words) (if (string=? (string-trim words) "") parts (with-words parts words))) parts words))
  (define rows (signal-map all-parts shown))
  (define closed (signal (set)))        ; the keys of the rows a person closed; finding opens every row
  (define expanded
    (signal-map (lambda (rows closed words)
                  (for/hash ([r (in-list rows)]
                             #:when (and (pair? (part-children r)) (or (not (string=? words "")) (not (set-member? closed (part-key r))))))
                    (values (part-key r) #t)))
                rows closed words))

  (define at (signal #f))               ; the key of the row the keyboard is at
  (define chosen (signal (set)))        ; the keys of the chosen rows
  (define chosen-values
    (computed (lambda ()
                (define keys (signal-ref chosen))
                (define version (workspace-version (signal-ref workspace-signal)))
                (for/list ([r (in-list (signal-ref rows))] #:when (set-member? keys (part-key r)))
                  (presented (part-value r) (address 'workspace (cons name (part-path r))) version (panel-type p))))))
  (define (choose! key)
    (signal-set! at key)
    (signal-set! chosen (set key)))
  (define (open! r)
    (define command (default-command (panel-type p)))
    (when command
      (choose! (part-key r))
      (define outcome (run! (active-view (signal-peek workspace-signal)) command #:subject (chosen-subject (signal-peek chosen-values))))
      (define view (active-view (signal-peek workspace-signal)))
      (when (and view (eq? outcome 'done)) (on-open view))))
  ;; the key of the row that is current by what the panel says, such as the heading the caret is under
  (define current
    (computed (lambda ()
                (define it (and (panel-current p) (ask (panel-current p) (front-context (signal-ref workspace-signal)) #f)))
                (and it (for/first ([r (in-list (signal-ref rows))] #:when (equal? (part-value r) it)) (part-key r))))))

  (define rows-view
    (list-view #:name (panel-title p) #:grow 1 #:columns (panel-columns p)
               #:source (signal-map source-of shown) #:expanded expanded
               #:on-expand (lambda (r open?)
                             (define key (part-key r))
                             (signal-set! closed ((if open? set-remove set-add) (signal-peek closed) key)))
               #:selected at #:on-select (lambda (r) (signal-set! at (part-key r)))
               #:selection 'many #:selected-keys chosen #:on-select-keys (lambda (keys) (signal-set! chosen keys))
               #:activate-on (panel-activate-on p) #:on-activate open!
               #:empty (panel-empty p)))
  (define (stop-finding!)
    (signal-set! words "")
    (signal-set! finding? #f)
    (focus! rows-view))
  (define find-field
    (text-field words #:name (string-append "Find in " (panel-title p)) #:placeholder "Find" #:visible? finding?
                #:on-change (lambda (typed) (signal-set! words typed))
                #:on-enter (lambda (_field _typed) (focus! rows-view))))
  (define (find!)
    (signal-set! finding? #t)
    (focus! find-field))

  (define pane (column #:grow 1 #:align 'stretch find-field rows-view))
  (set-property! rows-view 'context-menu
                 (lambda () (value-menu (signal-peek chosen-values)
                                        #:more (list (list (action 'find-in-panel "Find\u2026" #:keys '((meta #\f)) #:run find!))))))
  (follow-keys! pane active-view #:also (hash '(meta #\f) find! '(escape) (lambda () (when (signal-peek finding?) (stop-finding!)))))
  (while-attached! pane
    (lambda ()
      (define subject-here (computed (lambda () (and (eq? (signal-ref front-panel) name) (chosen-subject (signal-ref chosen-values))))))
      (define (tell! s) (when s (signal-set! subject-signal s)))
      (define (follow! key) (when key (choose! key)))
      (tell! (signal-peek subject-here))
      (follow! (signal-peek current))
      (define stops (list (signal-observe! subject-here tell!) (signal-observe! current follow!)))
      (lambda ()
        (for ([stop (in-list stops)]) (stop))
        ;; hidden, what is chosen in it is no longer what a menu's Copy means
        (when (eq? (signal-peek front-panel) name) (panel-focused! #f)))))
  pane)

(define (source-of parts)
  (define-values (value-of text-of) (values part-value (lambda (r) (string-join (cells (part-value r)) "\t"))))
  (if (ormap (lambda (r) (pair? (part-children r))) parts)
      (tree-source parts part-children #:key part-key #:label label #:cells more-cells #:presents value-of #:text text-of)
      (list-source parts #:key part-key #:label label #:cells more-cells #:presents value-of #:text text-of)))

(define slot-doc "Says where a panel goes in the layout, and draws it.")
(void
 (register! 'service-slot 'panels
            (service-slot 'panels (hash/c symbol? procedure? #:immutable #t) (hasheq 'place place-panel 'view default-view) 20 '(everywhere)
                          slot-doc)
            #:doc slot-doc)
 (register! 'setting 'services.panels
            (make-setting-spec 'services.panels symbol? 'default #:doc "Which provider the service panels uses."))
 ;; the shell's own panel: what the kernel and the extensions told the person
 (register! 'panel 'activity
            (panel "Activity Log" 'bottom (lambda (ctx) (workspace-messages (context-workspace ctx))) #:empty "Nothing to report")))
