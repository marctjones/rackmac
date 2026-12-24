#lang racket/base
;; Panels as data (docs/SERVICES.md §7.7; rackmac #894): a panel is a title, a place beside the documents and a value to show there.
;;
;;   (register! 'panel 'activity (panel "Activity Log" 'bottom (lambda (ctx) (workspace-messages (context-workspace ctx)))
;;                                      #:empty "Nothing has happened yet"))
;;
;; The value is asked, with the context of the front view, after each change while the panel shows. Its parts (present-parts) are the
;; rows, theirs the rows below them, and each row shows its part's title, or its cells. Since a row presents a value, Find, Copy,
;; Select All and the commands that take such a value work in every panel, with nothing said here: panels.rkt does them.
;;
;; A panel that shows is a pane of the dock whose id is the panel's name, a symbol; a document's is a view's, a number. So which
;; panels show, where and how large is a part of the workspace's layout, and is kept with the session.
(require racket/contract/base
         (only-in "../rally/main.rkt" computed dock-apply dock-close-edit dock-find dock-layout-sides dock-layout? dock-selected? dock-side-open?
                  dock-side-side signal-ref signal?)
         "../rackmac-kernel/main.rkt" "registry-changes.rkt" "settings.rkt")

(define place/c (or/c 'sidebar 'right 'bottom))
(define columns/c (listof (list/c string? (or/c #f (>/c 0)))))
(provide
 (contract-out
  [rename make-panel panel
          (->* (string? place/c (-> context? presentable?))
               (#:type (or/c #f symbol? (-> any/c (or/c #f symbol?))) #:current (or/c #f (-> context? any/c)) #:activate-on (or/c 'double 'click)
                #:columns (or/c #f columns/c) #:empty string?)
               panel?)]
  [panel? (-> any/c boolean?)]
  [panel-title (-> panel? string?)]
  [panel-place (-> panel? place/c)]
  [panel-value (-> panel? procedure?)]
  [panel-type-of (-> panel? any/c (or/c #f symbol?))]
  [panel-current (-> panel? (or/c #f procedure?))]
  [panel-activate-on (-> panel? (or/c 'double 'click))]
  [panel-columns (-> panel? (or/c #f columns/c))]
  [panel-empty (-> panel? string?)]
  [panel-named (-> symbol? (or/c #f panel?))]
  [panel-pane? (-> any/c boolean?)]
  [panel-in-front? (-> dock-layout? symbol? boolean?)]
  [take-panel-away (-> symbol? dock-layout? dock-layout?)]
  ;; Changes when another part provides the service: '() while none does.
  [providers-signal (-> symbol? signal?)]))

;; type: the presentation type of the rows, or a procedure that gives it for a row's value; a row that is opened runs its default command. current: gives the value whose row is
;; the current one, such as the heading the caret is under, or #f. activate-on: whether one click opens a row, or two.
(struct panel (title place value type current activate-on columns empty) #:transparent)
(define (make-panel title place value #:type [type #f] #:current [current #f] #:activate-on [activate-on 'double]
                    #:columns [columns #f] #:empty [empty "Nothing to show"])
  (panel title place value type current activate-on columns empty))

(define-registry-kind panel #:key symbol? #:value panel? #:doc "A view of values beside the documents.")
(define (panel-named name)
  (define found (registry-lookup 'panel name))
  (and found (entry-value found)))

;; What a row stands for has this type, or #f.
(define (panel-type-of p value)
  (define type (panel-type p))
  (if (procedure? type) (type value) type))

;; ---- in the layout ----------------------------------------------------------------------------------

(define (panel-pane? pane) (symbol? pane))

(define (side-in layout side) (for/first ([s (in-list (dock-layout-sides layout))] #:when (eq? (dock-side-side s) side)) s))

;; Whether a person sees it: it is there, in front of its group, and its side is not closed.
(define (panel-in-front? layout name)
  (define path (dock-find layout name))
  (and path (dock-selected? layout name)
       (or (eq? (car path) 'center) (dock-side-open? (side-in layout (car path))))))

(define (take-panel-away name layout) (dock-apply layout (dock-close-edit name)))

;; ---- who provides a service ---------------------------------------------------------------------------

(define (providers-signal service)
  (define changes (registry-signal))
  (define chosen (setting-signal (string->symbol (format "services.~a" service))))
  (computed (lambda ()
              (signal-ref changes)
              (define ids (map entry-id (registry-entries 'service service)))
              (if (null? ids) '() (cons (signal-ref chosen) ids)))
            #:equal? equal?))
