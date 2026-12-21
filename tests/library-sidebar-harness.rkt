#lang racket/base
;; The Library's sidebar on Rally for a test that requires the Library's modules itself (not through
;; the extension loader): one sidebar, built on first use and never shown in a window, and what its
;; lists show, read as labels. Require tests/headless-host.rkt first.
(require racket/contract racket/list
         "../rackmac/ext/library/ui/sidebar.rkt" "../rackmac/ext/library/rows.rkt"
         (only-in "../rally/signal.rkt" signal-ref)
         (only-in "../rally/element.rkt" property element-children element-visible?)
         (only-in "../rally/elements/list-view.rkt" list-view-rows list-view?)
         (only-in "../rally/item-source.rkt" rows-count rows-ref source-label source-row-item source-key)
         (only-in "../rally/host/window.rkt" run-host-step!))
(provide (contract-out
          [test-sidebar (-> library-sidebar?)]
          [refresh-sidebar! (-> void?)]
          [outline-labels (-> (listof string?))]
          [outline-rows (-> (listof outline-row?))]
          [outline-selected-row (-> (or/c #f outline-row?))]
          [list-labels (-> symbol? (listof string?))]
          [list-items (-> symbol? list?)]
          [activate-row! (-> symbol? (-> string? any/c) void?)]
          [select-row! (-> symbol? (-> string? any/c) void?)]
          [selected-label (-> symbol? (or/c #f string?))]
          [shown-list-names (-> (listof string?))]
          [press-named! (-> string? void?)]
          [run-event-loops! (-> void?)]))

(define the-sidebar #f)
(define (test-sidebar)
  (unless the-sidebar (set! the-sidebar (make-library-sidebar)))
  the-sidebar)

;; Everything the sidebar shows, read again (what a window activation does).
(define (refresh-sidebar!) ((library-sidebar-refresh! (test-sidebar))) (void))

;; The Outline's rows, flat, in document order.
(define (outline-labels) (map outline-row-label (outline-rows)))

;; The Outline's rows, and the one selected (the caret's section), as the sidebar holds them.
(define (outline-rows) (signal-ref (library-sidebar-outline (test-sidebar))))
(define (outline-selected-row)
  (define i (property ((library-sidebar-lists (test-sidebar)) 'outline) 'selected))   ; the signal's value
  (and i (list-ref (outline-rows) i)))

;; The rows a list shows now ('folders, 'recent, 'outline, 'linked-from or an extension's section).
(define (the-list name) ((library-sidebar-lists (test-sidebar)) name))
(define (list-labels name)
  (define l (the-list name))
  (for/list ([it (in-list (list-items name))]) (source-label (property l 'source) it)))
;; The rows' items, as the list's source gives them to its actions.
(define (list-items name)
  (define rs (list-view-rows (the-list name)))
  (for/list ([i (in-range (rows-count rs))]) (source-row-item (rows-ref rs i))))

;; Activate (a click, or Return) the first row whose label `pick?` accepts, as the list does.
(define (activate-row! name pick?)
  (define l (the-list name))
  (define it (for/first ([it (in-list (list-items name))] #:when (pick? (source-label (property l 'source) it))) it))
  (unless it (raise-arguments-error 'activate-row! "no such row" "list" name))
  ((property l 'on-activate) it)
  (void))

;; Select (a click's first half, or the arrows) the first row whose label `pick?` accepts.
(define (select-row! name pick?)
  (define l (the-list name))
  (define it (for/first ([it (in-list (list-items name))] #:when (pick? (source-label (property l 'source) it))) it))
  (unless it (raise-arguments-error 'select-row! "no such row" "list" name))
  ((property l 'on-select) it)
  (void))

;; The label of the row the list shows selected, or #f.
(define (selected-label name)
  (define l (the-list name))
  (define src (property l 'source))
  (define sel (property l 'selected))
  (and sel (for/first ([it (in-list (list-items name))] #:when (equal? (source-key src it) sel)) (source-label src it))))

;; Every element of the sidebar, depth first, in the order the window shows them.
(define (elements e) (cons e (append* (map elements (element-children e)))))
(define (named e) (let ([n (property e 'name)]) (and (string? n) n)))

;; The names of the lists shown, top to bottom ("Recent", "Folders", an extension's, "Outline", ...).
(define (shown-list-names)
  (for/list ([e (in-list (elements (library-sidebar-element (test-sidebar))))]
             #:when (and (list-view? e) (named e) (element-visible? e)))
    (named e)))

;; Press the button with this name (a section's header is "<title> section").
(define (press-named! name)
  (define b (for/first ([e (in-list (elements (library-sidebar-element (test-sidebar))))] #:when (equal? (named e) name)) e))
  (unless b (raise-arguments-error 'press-named! "no such element" "name" name))
  ((property b 'action))
  (void))

;; One turn of each event loop that can hold the Library's call-soon work: Rally's host, and racket/gui's
;; while it is loaded. tests/builtins.rkt loads the built-ins as plain modules, and the base extension's
;; gui-host.rkt then routes host.rkt's call-soon to racket/gui (set-event-loop!). That route goes with
;; racket/gui itself (#793); then this is run-host-step! alone. racket/gui is never loaded here.
(define (run-event-loops!)
  (run-host-step! #:timeout 0)
  (when (module-declared? 'racket/gui/base #f)
    ((dynamic-require 'racket/gui/base 'yield)))
  (void))
