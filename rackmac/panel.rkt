#lang racket/base
;; Panel descriptions (docs/TEXT-FIRST-SURFACES-DESIGN.md §6; DESIGN.md §1, Shared foundations
;; item 6): an extension or a Language describes a panel as data -- a title, where it goes, a view
;; of rows, and actions on the selected row -- and rackmac/ui/panel-view.rkt draws it with native
;; controls. rackmac/ui/* stays private: the description is the API, not the widgets.
;;
;; Pure (no GUI), so a description can be built and checked headless. Registrations go through
;; register-undo!, so a panel unloads with the extension that added it. Panels go in the window's
;; right-hand slot ('right), a dialog of their own ('dialog), or the Library sidebar ('sidebar),
;; hosted there by library/sidebar.rkt: a list view becomes a section between Folders and the Outline
;; (PLATFORM-DESIGN §3, G2's smallest host). Other views register and are listed but are not drawn
;; yet; rackmac/panels.rkt's make-sidebar-panel-view (the bench-table.rkt drawing) is not used by it.
;;
;; Views: a list, a table or a tree of rows; a form of fields (check boxes, choices, text and
;; number fields); or a document view, the text-first loop offered to extensions: the rows are
;; parsed from a file, and an action that returns `edit`s (rackmac/patch.rkt) patches the file,
;; or its open tab, and nothing else (the renderer does the writing).
(require racket/list racket/string racket/file syntax/location (for-syntax racket/base)
         "owner.rkt" "hook.rkt" "definition-site.rkt")
(provide define-panel register-panel! unregister-panel! find-panel all-panels panels-for-place
         panel? panel-name panel-title panel-place panel-view panel-actions panel-site
         list-view table-view tree-view
         view? view-kind view-columns view-rows view-detail view-note view-empty view-refresh-on
         view-on-select view-filters view-filter-list view-fields view-path view-parse
         form-view document-view document-text-reader
         panel-field panel-field? field-key field-label field-kind field-get field-set! field-choices
         row row? row-key row-cells row-data row-children
         panel-action panel-action? panel-action-label panel-action-proc panel-action-default?
         panel-action-enabled? panel-action-shown?
         panel-places flatten-rows row-line view-lines make-document-panel)

;; Where a panel can go.
(define panel-places '(right dialog sidebar))

(struct panel (name title place view actions site) #:transparent)

;; kind: 'list (one column), 'table (columns), or 'tree (columns; rows with children, drawn
;; indented). rows: a thunk returning the rows now. detail: row -> string shown below the rows,
;; or #f. note: a thunk returning a line shown above the actions (a read-only reason, a count),
;; or #f. empty: what the list says when there are no rows. refresh-on: hook names after which
;; the rows are asked for again. on-select: row -> void, called when the person selects a row.
;; filters: (listof (cons label predicate)), shown as a choice above the rows, the first chosen
;; to begin with; a predicate keeps the top-level rows it accepts (with their children). Or a thunk
;; returning such a list, asked again on each refresh, for filters that depend on what is shown (one
;; per author of a document's changes); view-filter-list reads either.
;; fields: a form's fields. path, parse: a document view's file (a thunk) and grammar.
(struct view (kind columns rows detail note empty refresh-on on-select filters fields path parse) #:transparent)
(define (view-filter-list v) (let ([f (view-filters v)]) (if (procedure? f) (f) f)))

(define (make-view kind columns rows detail note empty refresh-on on-select filters
                   [fields '()] [path #f] [parse #f])
  (unless (procedure? rows) (raise-argument-error 'panel-view "a thunk returning rows" rows))
  (unless (and (list? refresh-on) (andmap symbol? refresh-on))
    (raise-argument-error 'panel-view "a list of hook names" refresh-on))
  (unless (or (and (procedure? filters) (procedure-arity-includes? filters 0))
              (and (list? filters) (andmap (lambda (f) (and (pair? f) (string? (car f)) (procedure? (cdr f)))) filters)))
    (raise-argument-error 'panel-view "a list of (cons label predicate), or a thunk returning one" filters))
  (view kind columns rows detail note empty refresh-on on-select filters fields path parse))

(define (list-view #:rows rows #:title [title ""] #:detail [detail #f] #:note [note #f]
                   #:empty [empty ""] #:refresh-on [refresh-on '()] #:on-select [on-select #f]
                   #:filters [filters '()])
  (make-view 'list (list title) rows detail note empty refresh-on on-select filters))

(define (table-view #:columns columns #:rows rows #:detail [detail #f] #:note [note #f]
                    #:empty [empty ""] #:refresh-on [refresh-on '()] #:on-select [on-select #f]
                    #:filters [filters '()])
  (unless (and (pair? columns) (andmap string? columns))
    (raise-argument-error 'table-view "a non-empty list of column titles" columns))
  (make-view 'table columns rows detail note empty refresh-on on-select filters))

(define (tree-view #:columns columns #:rows rows #:detail [detail #f] #:note [note #f]
                   #:empty [empty ""] #:refresh-on [refresh-on '()] #:on-select [on-select #f]
                   #:filters [filters '()])
  (unless (and (pair? columns) (andmap string? columns))
    (raise-argument-error 'tree-view "a non-empty list of column titles" columns))
  (make-view 'tree columns rows detail note empty refresh-on on-select filters))

;; A form: fields, each read with get and changed with set!. Actions apply to the form (no row).
(define (form-view #:fields fields #:note [note #f] #:refresh-on [refresh-on '()])
  (unless (and (list? fields) (andmap panel-field? fields))
    (raise-argument-error 'form-view "a list of panel-field" fields))
  (make-view 'form '() (lambda () '()) #f note "" refresh-on #f '() fields))

;; A document view: rows parsed from the file `path` names (parse: text -> rows), drawn as a list,
;; a table or a tree. Its actions may return a patch for that text.
(define (document-view #:path path #:parse parse #:kind [kind 'table] #:columns [columns '("")]
                       #:detail [detail #f] #:note [note #f] #:empty [empty ""]
                       #:refresh-on [refresh-on '()] #:on-select [on-select #f] #:filters [filters '()])
  (unless (memq kind '(list table tree)) (raise-argument-error 'document-view "(or/c 'list 'table 'tree)" kind))
  (unless (procedure? path) (raise-argument-error 'document-view "a thunk returning the file's path" path))
  (unless (procedure? parse) (raise-argument-error 'document-view "a function from text to rows" parse))
  (make-view kind (if (eq? kind 'list) (list (car columns)) columns)
             (lambda () (parse (or ((document-text-reader) (path)) "")))
             detail note empty refresh-on on-select filters '() path parse))

;; path -> the text now, or #f; the renderer makes it read an open tab first (rackmac/text-first.rkt).
(define document-text-reader
  (make-parameter (lambda (p) (and (file-exists? p) (file->string p)))))

;; A form field. kind: 'check, 'choice (choices: (value . label) pairs), 'text or 'number.
(struct field* (key label kind get set! choices) #:transparent)
(define (panel-field key label #:kind [kind 'text] #:get get #:set! set! #:choices [choices '()])
  (unless (memq kind '(check choice text number))
    (raise-argument-error 'panel-field "(or/c 'check 'choice 'text 'number)" kind))
  (field* key label kind get set! choices))
(define panel-field? field*?)
(define field-key field*-key) (define field-label field*-label) (define field-kind field*-kind)
(define field-get field*-get) (define field-set! field*-set!) (define field-choices field*-choices)

;; key: stable across refreshes (equal?), so the selection survives one. cells: the strings
;; drawn, one per column. data: what actions receive. children: rows under this one (tree only).
(struct row* (key cells data children) #:transparent)
(define (row key cells [data #f] #:children [children '()])
  (unless (and (list? cells) (andmap string? cells)) (raise-argument-error 'row "a list of strings" cells))
  (row* key cells data children))
(define row? row*?)
(define row-key row*-key)
(define row-cells row*-cells)
(define row-data row*-data)
(define row-children row*-children)

;; proc: row-or-#f -> any, run on the selected row. default?: what a double-click or Return runs.
;; enabled?: row-or-#f -> boolean; by default an action needs a selected row.
;; shown?: -> boolean; #f hides the action's button altogether. The two say different things: an
;; action the document cannot do now is disabled (#:when), with the reason in the view's #:note
;; (a read-only document); an action the document's format can never store is hidden (#:shown?),
;; since a button that can never be enabled there only says "not here".
(struct panel-action* (label proc default? enabled? shown?) #:transparent)
(define (panel-action label proc #:default? [default? #f] #:when [enabled? (lambda (r) (and r #t))]
                      #:shown? [shown? (lambda () #t)])
  (unless (and (procedure? shown?) (procedure-arity-includes? shown? 0))
    (raise-argument-error 'panel-action "a thunk" shown?))
  (panel-action* label proc default? enabled? shown?))
(define panel-action? panel-action*?)
(define panel-action-label panel-action*-label)
(define panel-action-proc panel-action*-proc)
(define panel-action-default? panel-action*-default?)
(define panel-action-enabled? panel-action*-enabled?)
(define panel-action-shown? panel-action*-shown?)

;; ---- the registry ---------------------------------------------------------------------------

(define registry (make-hasheq))    ; name -> panel
(define order '())                 ; names, first registration first

(define (register-panel! name #:title title #:place [place 'right] #:view v
                         #:actions [actions '()] #:site [site #f])
  (unless (symbol? name) (raise-argument-error 'register-panel! "symbol?" name))
  (unless (memq place panel-places)
    (raise-argument-error 'register-panel! (format "one of ~a" panel-places) place))
  (unless (view? v) (raise-argument-error 'register-panel! "a view (list-view, table-view, tree-view)" v))
  (unless (and (list? actions) (andmap panel-action? actions))
    (raise-argument-error 'register-panel! "a list of panel-action" actions))
  (define old (hash-ref registry name #f))
  (define old-order order)
  (define p (panel name title place v actions site))
  (hash-set! registry name p)
  (unless old (set! order (append order (list name))))
  (define old-site (set-site! 'panel name site))
  (register-undo! 'panel
                  (lambda ()
                    (restore-site! 'panel name old-site)
                    (if old (hash-set! registry name old) (hash-remove! registry name))
                    (set! order old-order)
                    (run-hook 'panels-changed)))
  (run-hook 'panels-changed)
  p)

(define-syntax (define-panel stx)
  (syntax-case stx ()
    [(_ name kw ...) #`(void (register-panel! 'name kw ... #:site (quote-srcloc #,stx)))]))

(define (unregister-panel! name)
  (when (hash-ref registry name #f)
    (hash-remove! registry name)
    (set! order (remq name order))
    (run-hook 'panels-changed)))

(define (find-panel name) (hash-ref registry name #f))

;; A panel that is not registered: a document provider's view (basic-document.rkt), drawn by
;; panel-view% in the canvas's place, not in a slot of the window.
(define (make-document-panel name title v actions)
  (unless (view? v) (raise-argument-error 'make-document-panel "a view (list-view, table-view, tree-view, form-view)" v))
  (unless (and (list? actions) (andmap panel-action? actions))
    (raise-argument-error 'make-document-panel "a list of panel-action" actions))
  (panel name title 'right v actions #f))
(define (all-panels) (for/list ([n (in-list order)] #:when (hash-ref registry n #f)) (hash-ref registry n)))
(define (panels-for-place place) (filter (lambda (p) (eq? (panel-place p) place)) (all-panels)))

;; ---- the text a view shows (its projection, pure) -------------------------------------------

;; Every row with its depth, in display order (children follow their parent).
(define (flatten-rows rows [depth 0])
  (append* (for/list ([r (in-list rows)])
             (cons (cons depth r) (flatten-rows (row-children r) (add1 depth))))))

;; One row as a line of text: two spaces per level, then the cells joined by a tab, so a paste
;; into Word or Excel makes a table.
(define (row-line r [depth 0])
  (string-append (make-string (* 2 depth) #\space) (string-join (row-cells r) "\t")))

(define (view-lines v)
  (for/list ([d+r (in-list (flatten-rows ((view-rows v))))]) (row-line (cdr d+r) (car d+r))))
