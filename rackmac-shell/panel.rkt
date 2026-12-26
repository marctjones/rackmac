#lang racket/base
;; Panels as data (docs/SERVICES.md §7.7; rackmac #894, #975): a panel is a title, a place beside the documents and what to show there, a value
;; as rows or a view of a part's own. The struct is in entries.rkt, for parts.
;;
;;   (register! 'panel 'open-files (panel "Open Files" 'right (lambda (ctx) (hash-values (workspace-documents (context-workspace ctx))))
;;                                        #:empty "No file is open"))
;;
;; The value is asked, with the context of the front view, after each change while the panel shows. Its parts (present-parts) are the
;; rows, theirs the rows below them, and each row shows its part's title, or its cells. Since a row presents a value, Find, Copy,
;; Select All and the commands that take such a value work in every panel, with nothing said here: panels.rkt does them.
;;
;; A panel that shows is a pane of the dock whose id is the panel's name, a symbol; a document's is a view's, a number. So which
;; panels show, where and how large is a part of the workspace's layout, and is kept with the session.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" dock-apply dock-close-edit dock-find dock-layout-sides dock-layout? dock-panes dock-selected? dock-side-open?
                  dock-side-side)
         (only-in "../rackmac-elements/kinds.rkt" element-view?)
         "../rackmac-kernel/main.rkt"
         (only-in "entries.rkt" panel panel? panel-title panel-place panel-content panel-type panel-current panel-activate-on panel-columns panel-empty panel-renames panel-ticks))
(provide
 panel panel? panel-title panel-place panel-content panel-current panel-activate-on panel-columns panel-empty panel-renames panel-ticks
 (contract-out
  [panel-type-of (-> panel? any/c (or/c #f symbol?))]
  [default-command (-> (or/c #f symbol?) (or/c #f symbol?))]
  [renaming-commands (-> panel? (listof symbol?))]
  [panel-named (-> symbol? (or/c #f panel?))]
  [panel-pane? (-> any/c boolean?)]
  [panel-in-front? (-> dock-layout? symbol? boolean?)]
  [take-panel-away (-> symbol? dock-layout? dock-layout?)]
  [lost-panels (-> dock-layout? (listof symbol?))]))   ; those in the layout that no part which is loaded has

;; What a part needs for its panel. Elements take their grant. A row is opened by its type's command, and renamed or ticked by the panel's, with the person's power, on a value that
;; the part chose, so that has to be one it may run; and what a procedure will say a type is cannot be known.
(define (access r e)
  (define p (entry-value e))
  (define type (panel-type p))
  (define runs (filter values (list* (and (symbol? type) (default-command type)) (panel-ticks p) (renaming-commands p))))
  (cond [(element-view? (panel-content p)) '(view elements)]
        [(procedure? type) 'kernel]
        [(pair? runs) (access-to-run r runs (entry-owner e))]
        [else 'anyone]))
(define-registry-kind panel #:key symbol? #:value panel? #:access access #:doc "Something beside the documents: values as rows, or a view.")
(define (panel-named name)
  (define found (registry-lookup 'panel name))
  (and found (entry-value found)))

;; The commands that give another name to what a row stands for: the first that takes it.
(define (renaming-commands p) (let ([its (panel-renames p)]) (cond [(not its) '()] [(symbol? its) (list its)] [else its])))

;; What a row stands for has this type, or #f.
(define (panel-type-of p value)
  (define type (panel-type p))
  (if (procedure? type) (type value) type))

;; The command that opens a value of the type: its own default, or its nearest parent's.
(define (default-command type)
  (define (type-named name) (let ([e (registry-lookup 'presentation-type name)]) (and e (entry-value e))))
  (define t (and type (type-named type)))
  (and t (for/or ([name (in-list (cons type (presentation-type-ancestors t (current-registry))))])
           (define its (type-named name))
           (and its (presentation-type-default its)))))

;; ---- in the layout ----------------------------------------------------------------------------------

(define (panel-pane? pane) (symbol? pane))

(define (side-in layout side) (for/first ([s (in-list (dock-layout-sides layout))] #:when (eq? (dock-side-side s) side)) s))

;; Whether a person sees it: it is there, in front of its group, and its side is not closed.
(define (panel-in-front? layout name)
  (define path (dock-find layout name))
  (and path (dock-selected? layout name)
       (or (eq? (car path) 'center) (dock-side-open? (side-in layout (car path))))))

(define (take-panel-away name layout) (dock-apply layout (dock-close-edit name)))
(define (lost-panels layout) (filter (lambda (pane) (and (panel-pane? pane) (not (panel-named pane)))) (dock-panes layout)))
