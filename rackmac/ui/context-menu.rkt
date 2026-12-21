#lang racket/base
;; Native popup-menu%s built from command names: labeled and shortcut-suffixed like the
;; menu bar (command-menu-label), disabled per command-enabled?. `build-popup-menu` only
;; builds the menu% (so tests can inspect its items without ever showing anything);
;; `popup-menu-at!` pops it up in a window. Used both for the editor's right-click menu
;; (from the context-item registry) and the tab strip's fixed menu. A tab in the new text engine
;; gets the same menu from its view (text-engine/view.rkt's set-view-context-handler!, set below).
(require racket/class racket/gui/base
         "../command.rkt" "../context-menu.rkt" "../platform.rkt" "../hook.rkt" "controls/popup-pool.rkt"
         (only-in "../editor.rkt" all-buffers)
         (only-in "../text-engine/document.rkt" engine-document-of)
         (only-in "../text-engine/view-core.rkt" set-view-context-handler!))
(provide build-popup-menu popup-menu-at! editor-menu-groups context-click-event?
         engine-view-menu-groups)

;; A right-click, or (macOS only) a Ctrl-click, per docs/UI-DESIGN.md section 4's "Context
;; menu" row. Factored out so the click detection itself is testable without ever calling
;; popup-menu (which would block/show something even on a hidden frame).
(define (context-click-event? e)
  (or (send e button-down? 'right) (and (mac?) (send e button-down? 'left) (send e get-control-down))))

;; groups: a list of (list entry ...); a separator sits between non-empty groups. An entry is a
;; command name or, from a context provider, (label . thunk).
(define (build-popup-menu groups)
  (define menu (fresh-popup-menu))
  (let loop ([gs (filter pair? groups)] [first? #t])
    (unless (null? gs)
      (unless first? (new separator-menu-item% [parent menu]))
      (for ([entry (car gs)])
        (cond
          [(pair? entry)                    ; (label . thunk) from a provider; #f thunk: disabled
           (define thunk (cdr entry))
           (define item (new menu-item% [label (car entry)] [parent menu]
                             [callback (lambda (i e)
                                         (when thunk
                                           (with-handlers ([exn:fail? (lambda (x) (report-error! 'context-menu x))])
                                             (thunk))))]))
           (send item enable (and thunk #t))]
          [else
           (define c (find-command entry))
           (define item (new menu-item% [label (command-menu-label entry)] [parent menu]
                             [callback (lambda (i e) (run-command/safe entry))]))
           (send item enable (and c (command-enabled? c)))]))
      (loop (cdr gs) #f)))
  menu)

;; The editor context menu's groups for `mode`, from the registry (RM-055, RM-057), after
;; the providers' groups for document `doc` when one is given (#351: spelling suggestions).
(define (editor-menu-groups mode [doc #f])
  (append (if doc (context-provider-groups doc) '())
          (map (lambda (g) (map context-item-command g)) (context-items-for mode))))

(define (popup-menu-at! window menu x y) (send window popup-menu menu x y))

;; The engine view's right-click (the view has already selected the word under the pointer): the
;; menu for the tab the view shows, as the editor canvas pops up for a text% tab (frame.rkt).
(define (engine-view-tab view)
  (for/first ([b (in-list (all-buffers))]
              #:when (let ([d (engine-document-of b)]) (and d (eq? (send d current-view) view))))
    b))
;; The groups that menu shows, or #f when the view shows no tab (tests build the menu from these).
(define (engine-view-menu-groups view)
  (define b (engine-view-tab view))
  (and b (editor-menu-groups (send b get-mode) b)))
(set-view-context-handler!
 (lambda (view x y)
   (define groups (engine-view-menu-groups view))
   (when groups (popup-menu-at! view (build-popup-menu groups) x y))))
