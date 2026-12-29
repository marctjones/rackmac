#lang racket/base
;; The panels of panel.rkt in the window (docs/SERVICES.md §7.7; rackmac #894): shown, hidden, and what a person does with their rows.
;;
;; A panel's rows are its value's parts, in a list, or a tree where some have parts of their own. What a person can do with them is the
;; same in every panel: choose one or several, copy them, find a row by its words, run the commands that take such a value, and open
;; one, which runs its type's default command. While a panel has the focus its chosen rows are subject-signal.
;;
;; A panel may have a view instead (#975), which a part draws or describes: then it is that view's own what is in it.
;;
;; Where a panel goes and how its rows are drawn is the service 'panels, whose provider is a part. It is given the rows' words, never
;; what they stand for, so whatever it draws, every panel can be copied and searched as text.
(require racket/contract/base racket/list racket/set racket/string racket/treelist
         (only-in "../rally/rally/main.rkt" action call-soon column computed focus! has-the-words? list-source list-view-row-rect list-view-rows list-view-scroll-to! list-view? popup set-property! signal signal-map
                  signal-observe! signal-peek signal-ref signal-set! signal-view text text-field text-field-select-all! tree-source)
         (only-in "../rally/rally/dock.rkt" dock-find dock-layout?)
         (only-in "../rally/rally/draw.rkt" rect rect-h rect-w rect-x rect-y)
         (only-in "../rally/rally/element.rkt" element-absolute-bounds element-descendants element-focusable? element-root-of perform rows-index)
         (only-in "../rackmac-elements/kinds.rkt" view?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "entries.rkt" "keys.rkt" "menus.rkt" "panel.rkt" "registry-changes.rkt" "views.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" element-after-layout! while-attached!))
(provide show-panel
         (contract-out
          [panel-pane (-> symbol? #:on-open (-> view-id? any) any/c)]
          [on-panel-shown! (-> (-> (or/c #f symbol?) any) void?)]   ; for the window, once
          [panel-focused! (-> (or/c #f symbol?) void?)]
          ;; Whether the name that the command asks for is typed in the row of its subject, in the panel that has the focus: then finish is given
          ;; it, or #f, once the rows have the focus again. For the asker.
          [name-in-row! (-> symbol? subject? string? (-> (or/c #f string?) any) boolean?)]))

;; ---- the service ------------------------------------------------------------------------------------

(define slot-doc "Says where a panel goes in the layout, and draws its rows.")
(void
 (register! 'service-slot 'panels
            (make-service-slot 'panels
                               (flat-named-contract "the operations place and view"
                                 (lambda (v)
                                   (and (hash? v) (immutable? v)
                                        (for/and ([o (in-list '((place . 3) (view . 1)))])
                                          (define f (hash-ref v (car o) #f))
                                          (and (procedure? f) (procedure-arity-includes? f (cdr o)))))))
                               #f #:deadline 200 #:doc slot-doc)
            #:doc slot-doc)
 (register! 'setting 'services.panels
            (make-setting-spec 'services.panels symbol? 'default #:doc "Which provider the service panels uses.")))

(define (current-chain) (context-scope (front-context (signal-peek workspace-signal))))
(define (front-context w) (make-context w #:view (active-view w) #:source 'menu))

;; The layout with the panel in it, where the service says.
;; A provider that gives it none is passed over, and the next one asked.
(define (placed name place layout chain)
  (let ask ([more 2])
    (define new ((hash-ref (service-ref 'panels chain) 'place) name place layout))
    (cond [(and (dock-layout? new) (dock-find new name)) new]
          [(zero? more) (raise-arguments-error 'show-panel "the panel was given no place" "panel" name)]
          [else (set-provider-aside! 'panels chain "it gave the panel no place")
                (ask (sub1 more))])))

;; What the window does once a panel is shown, or with #f hidden: it moves the keyboard. A panel that comes back with the session, or with its
;; part, does not take it.
(define panel-shown void)
(define (on-panel-shown! proc) (set! panel-shown proc))

;; stays?: one that shows already stays, for a command that puts something new into it.
(define-command (show-panel [panel symbol-type] [stays? boolean-type #:optional])
  #:title "Show or Hide Panel" #:help "Shows a panel beside the documents, or hides it."
  ;; The layout is the window's, since a context that came through a part has only the part's document and no layout.
  (let* ([layout (shown-layout (current-workspace))] [found (panel-named panel)])
    (unless found (raise-arguments-error 'show-panel "there is no such panel" "panel" panel))
    (define hide? (and (not (eq? stays? #t)) (panel-in-front? layout panel)))
    (arrange! (layout-change (if hide? (take-panel-away panel layout) (placed panel (panel-place found) layout (context-scope ctx)))))
    (call-soon (lambda () (panel-shown (and (not hide?) panel))))))

;; ---- the rows ---------------------------------------------------------------------------------------

;; Whether the value is what the command takes first, as for a box or a new name in its row.
(define (takes? command value)
  (define found (and command (registry-lookup 'command command)))
  (define arguments (if found (command-arguments (entry-value found)) '()))
  (and (pair? arguments) (presentation-type-accepts? (argument-type (first arguments)) value)))
;; key: its own among all the rows, also where two parts have one key. path: the parts' keys from the panel's value down to it.
;; value: what commands are given for it. opens?: whether opening it runs one.
(struct part (key path value type cells children open? opens? box?) #:transparent)
(define (parts-of p value [parent-key '()] [parent-path '()])
  (for/fold ([seen (hash)] [parts '()] #:result (reverse parts)) ([v (in-treelist (present-parts value))])
    (define k (present-key v))
    (define nth (hash-ref seen k 0))
    (define key (list* nth k parent-key))
    (define path (append parent-path (list k)))
    (define its (or (and (panel-item? v) (panel-item-value v)) v))
    (define type (ask panel-type-of (list p its) #f))
    (values (hash-set seen k (add1 nth))
            (cons (part key path its type (cells v) (parts-of p v key path) (if (panel-item? v) (panel-item-open? v) #t)
                        (and (default-command type) #t) (and (panel-ticks p) (takes? (panel-ticks p) its) #t))
                  parts))))

(define (cells v) (if (presentable-implements? v 'present-cells) (present-cells v) (list (present-title v))))

;; The parts with the words, and those that such a part is in.
(define (with-words parts words)
  (for*/list ([p (in-list parts)]
              [children (in-value (with-words (part-children p) words))]
              #:when (or (pair? children) (has-the-words? words (string-join (part-cells p) " "))))
    (struct-copy part p [children children])))
;; Every part, in the order of the rows.
(define (all-parts parts) (append-map (lambda (p) (cons p (all-parts (part-children p)))) parts))

;; What the view is given of them. The words change less often than what they stand for: a key typed above a heading moves the heading.
(define (rows-of parts)
  (for/list ([p (in-list parts)]) (panel-row (part-key p) (part-cells p) (rows-of (part-children p)) (part-open? p) (part-opens? p) (part-box? p))))
;; value-of: gives what the row of a key stands for now.
(define (source-of rows value-of)
  (define (label r) (let ([cs (panel-row-cells r)]) (if (null? cs) "" (first cs))))
  (define (more-cells r) (let ([cs (panel-row-cells r)]) (if (null? cs) '() (rest cs))))
  (define (its-value r) (value-of (panel-row-key r)))
  (define (text-of r) (string-join (panel-row-cells r) "\t"))
  (if (ormap (lambda (r) (pair? (panel-row-children r))) rows)
      (tree-source rows panel-row-children #:key panel-row-key #:label label #:cells more-cells #:presents its-value #:text text-of)
      (list-source rows #:key panel-row-key #:label label #:cells more-cells #:presents its-value #:text text-of)))

;; What the procedure of a panel says, or otherwise when it fails, which the kernel has reported.
(define (ask proc arguments otherwise) (with-handlers ([exn:fail? (lambda (_) otherwise)]) (apply proc arguments)))

;; ---- the element ------------------------------------------------------------------------------------

;; The panel that has the focus, or had it last; #f while that is a document.
(define front-panel (signal #f))
;; What asks in a row of the rows that show, by the panel's name.
(define namers (make-hasheq))
(define (name-in-row! command subject initial finish)
  (define ask-there (hash-ref namers (signal-peek front-panel) #f))
  (and ask-there (ask-there command subject initial finish)))
(define (panel-focused! name)
  (focus-commands (hasheq))   ; a panel of rows says its own, and then what is chosen in it
  (unless (and name (eq? name (signal-peek front-panel))) (signal-set! subject-signal no-subject))
  (void (signal-set! front-panel name)))

;; The element of a panel's pane. on-open: called with the front view once a row was opened, by Return or a click, so that the
;; keyboard can go to the document it acted in. Moving along the rows opens none. The panel, and the part that draws it, may be
;; replaced or gone while the pane is there.
(define (panel-pane name #:on-open on-open)
  (define changes (registry-signal))
  (define the-panel (computed (lambda () (signal-ref changes) (panel-named name)) #:equal? eq?))
  ;; its view, 'rows, or #f when it is gone
  (define shows (signal-map (lambda (p) (and p (if (view? (panel-content p)) (panel-content p) 'rows))) the-panel #:equal? eq?))
  (signal-view #:grow 1 shows
               (lambda (it)
                 (cond [(not it) (text "The part that shows this is not loaded.")]
                       [(eq? it 'rows) (rows-pane name the-panel on-open)]
                       [else (view-pane name it)]))))

;; The keys that are bound go on working in it, where the view does not take them.
(define (view-pane name view)
  (define el (view-element view))
  (follow-keys! el active-view)
  (while-attached! el (lambda () (lambda () (leave! name))))
  el)
;; What is hidden has the focus no more, and what is chosen in it is no longer what a menu's Copy means.
(define (leave! name) (when (eq? (signal-peek front-panel) name) (panel-focused! #f)))

(define (rows-pane name the-panel on-open)
  (define (rows-panel) (let ([p (signal-ref the-panel)]) (and p (not (view? (panel-content p))) p)))
  (define value
    (computed (lambda ()
                (define p (rows-panel))
                (define ctx (front-context (signal-ref workspace-signal)))
                (if p (ask (panel-content p) (list ctx) '()) '()))
              #:equal? eq?))
  (define parts (computed (lambda () (let ([p (rows-panel)] [v (signal-ref value)]) (if p (ask parts-of (list p v) '()) '()))) #:equal? eq?))

  (define finding? (signal #f))
  (define words (signal ""))
  (define shown (signal-map (lambda (parts words) (if (string=? (string-trim words) "") parts (with-words parts words))) parts words #:equal? eq?))
  (define flat (signal-map all-parts shown #:equal? eq?))
  (define by-key (signal-map (lambda (ps) (for/hash ([p (in-list ps)]) (values (part-key p) p))) flat #:equal? eq?))
  (define (part-now key) (hash-ref (signal-peek by-key) key #f))
  (define rows (signal-map rows-of shown #:equal? equal?))
  (define (value-now key) (let ([p (part-now key)]) (and p (part-value p))))
  (define source (signal-map (lambda (rows) (source-of rows value-now)) rows #:equal? eq?))

  (define at (signal #f))               ; the key of the row the keyboard is at
  (define chosen (signal (set)))        ; the keys of the chosen rows
  (define chosen-values
    (computed (lambda ()
                (define keys (let ([keys (signal-ref chosen)]) (if (set? keys) keys (set))))
                (define version (workspace-version (signal-ref workspace-signal)))
                (for/list ([p (in-list (signal-ref flat))] #:when (set-member? keys (part-key p)))
                  (presented (part-value p) (address 'workspace (cons name (part-path p))) version (part-type p))))))
  (define (choose! key)
    (signal-set! at key)
    (signal-set! chosen (set key)))
  (define (open! key)
    (define p (part-now key))
    (define command (and p (default-command (part-type p))))
    (when command
      (choose! key)
      (define outcome (run-from-window! (active-view (signal-peek workspace-signal)) command #:subject (chosen-subject (signal-peek chosen-values))))
      (define view (active-view (signal-peek workspace-signal)))
      (when (and view (eq? outcome 'done)) (on-open view))))
  ;; A box shows its tick at once, and the rows as they are then bring what the command made of it.
  (define ticked (signal (set)))
  (define (tick! key)
    (define p (part-now key))
    (define command (let ([its (signal-peek the-panel)]) (and its (panel-ticks its))))
    (when (and p command (part-box? p) (not (set-member? (signal-peek ticked) key)))
      (signal-set! ticked (set-add (signal-peek ticked) key))
      (define it (presented (part-value p) (address 'workspace (cons name (part-path p))) (workspace-version (signal-peek workspace-signal)) (part-type p)))
      (define outcome (run-from-window! (active-view (signal-peek workspace-signal)) command #:subject (chosen-subject (list it))))
      (unless (eq? outcome 'done) (signal-set! ticked (set-remove (signal-peek ticked) key)))))
  ;; the key of the row that is current by what the panel says, such as the heading the caret is under
  (define current
    (computed (lambda ()
                (define p (rows-panel))
                (define ctx (front-context (signal-ref workspace-signal)))
                (define it (and p (panel-current p) (ask (panel-current p) (list ctx) #f)))
                (and it (for/first ([r (in-list (signal-ref flat))] #:when (equal? (part-value r) it)) (part-key r))))))

  (define (title) (let ([p (signal-peek the-panel)]) (if p (panel-title p) (symbol->string name))))
  (define (drawing p)
    (view-element
     ((hash-ref (service-ref 'panels (current-chain)) 'view)
      (panel-request (panel-title p) (panel-columns p) (panel-activate-on p) (panel-empty p) rows source at chosen finding?
                     ;; what a part calls runs on a thread of the kernel's
                     (kernels-own (lambda (key) (call-soon (lambda () (open! key)))))
                     ticked (and (panel-ticks p) (kernels-own (lambda (key) (call-soon (lambda () (tick! key))))))))))
  (define provider (following (lambda (chain) (provider-of 'panels chain)) active-view))
  ;; Again when another part provides the service. When none does, asking for it brings back the one Rackmac ships.
  (define drawn
    (signal-view #:grow 1 (computed (lambda () (list (signal-ref the-panel) (signal-ref provider))) #:equal? equal?)
                 (lambda (now)
                   (define p (first now))
                   (cond [(not p) (text "The part that shows this is not loaded.")]
                         [else (or (ask drawing (list p) #f) (text "This panel could not be shown."))]))))
  (define (focus-rows!)
    (define el (findf element-focusable? (element-descendants drawn)))
    (when el (focus! el)))

  (define (stop-finding!)
    (signal-set! words "")
    (signal-set! finding? #f)
    (focus-rows!))
  (define find-field
    (text-field words #:name (string-append "Find in " (title)) #:placeholder "Find" #:visible? finding?
                #:on-change (lambda (typed) (signal-set! words typed))
                #:on-enter (lambda (_typed) (focus-rows!))))
  (define (find!)
    (signal-set! finding? #t)
    (focus! find-field))

  ;; ---- another name, typed in the row
  (struct naming (box initial finish))          ; box: where the row is in the window
  (define named (signal #f #:equal? eq?))
  (define (end-naming! n answer)
    (when (eq? n (signal-peek named))
      (signal-set! named #f)
      (define (finish) (perform (naming-finish n) answer))
      (if (element-root-of layer) (element-after-layout! layer (lambda () (call-soon finish))) (finish))))
  (define (field-over n)
    (define its (naming-box n))
    (define from (element-absolute-bounds layer))
    (define field
      (text-field (naming-initial n) #:name "New name" #:width (rect-w its) #:height (rect-h its)
                  #:on-enter (lambda (typed) (end-naming! n typed))))
    (while-attached! field (lambda () (text-field-select-all! field) void))
    (popup #:open? #t #:on-dismiss (lambda () (end-naming! n #f)) #:anchor (rect (- (rect-x its) (rect-x from)) (- (rect-y its) (rect-y from)) (rect-w its) 0)
           field))
  (define layer (signal-view named (lambda (n) (if n (field-over n) (column)))))
  (define (renaming) (let ([p (signal-peek the-panel)]) (if p (renaming-commands p) '())))
  (define (ask-in-row! command subject initial finish)
    (define chosen (signal-peek chosen-values))
    (define list-of-rows (findf list-view? (element-descendants drawn)))
    (define key (signal-peek at))
    (define i (and list-of-rows (rows-index (list-view-rows list-of-rows) key)))
    (cond
      [(and i (memq command (renaming)) (= (length chosen) 1) (equal? (map presented-value (subject-selection subject)) (map presented-value chosen))
            (let ([p (part-now key)]) (and p (equal? (part-value p) (presented-value (first chosen))))))
       (list-view-scroll-to! list-of-rows key)
       (define all (element-absolute-bounds list-of-rows))
       (define row (list-view-row-rect list-of-rows i))
       (define before (signal-peek named))
       (when before (end-naming! before #f))
       (signal-set! named (naming (rect (+ (rect-x all) (rect-x row)) (+ (rect-y all) (rect-y row)) (rect-w row) (rect-h row)) initial finish))
       #t]
      [else #f]))
  (define (rename!)
    (define values (signal-peek chosen-values))
    (define command (and (= (length values) 1) (findf (lambda (c) (takes? c (presented-value (first values)))) (renaming))))
    (when command
      (void (run-from-window! (active-view (signal-peek workspace-signal)) command #:subject (chosen-subject values)))))

  (define pane (column #:grow 1 #:align 'stretch find-field drawn layer))
  (set-property! pane 'context-menu
                 (lambda () (value-menu (signal-peek chosen-values)
                                        #:more (list (list (action 'find-in-panel "Find\u2026" #:keys '((meta #\f)) #:run find!))))))
  (follow-keys! pane active-view #:also (hash '(meta #\f) find! '(f2) rename! '(escape) (lambda () (when (signal-peek finding?) (stop-finding!)))))
  (while-attached! pane
    (lambda ()
      (define subject-here (computed (lambda () (and (eq? (signal-ref front-panel) name) (chosen-subject (signal-ref chosen-values))))))
      (define (tell! s)
        (when s
          (focus-commands (hasheq 'find-in-text find!))
          (signal-set! subject-signal s)))
      (define (follow! key) (when key (choose! key)))
      (tell! (signal-peek subject-here))
      (follow! (signal-peek current))
      ;; Rows that change under the field would leave it over another one.
      (define (give-up! _rows) (let ([n (signal-peek named)]) (when n (end-naming! n #f))))
      (define stops (list (signal-observe! subject-here tell!) (signal-observe! current follow!) (signal-observe! rows give-up!)
                          (signal-observe! value (lambda (_) (signal-set! ticked (set))))))
      (hash-set! namers name ask-in-row!)
      (lambda ()
        (when (eq? (hash-ref namers name #f) ask-in-row!) (hash-remove! namers name))
        (for ([stop (in-list stops)]) (stop))
        (leave! name))))
  pane)

;; A panel goes with its part, also from the window. When a part is loaded again the new copy has its panel before the old one's goes.
(define (forget-lost-panels!)
  (define layout (shown-layout (signal-peek workspace-signal)))
  (define lost (lost-panels layout))
  (unless (null? lost) (change-workspace! (layout-change (foldl take-panel-away layout lost)))))
;; at the loop's next turn, since what shows them hears of the same change
(void (signal-observe! (registry-signal) (lambda (_) (call-soon forget-lost-panels!))))

