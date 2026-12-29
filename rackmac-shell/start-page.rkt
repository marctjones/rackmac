#lang racket/base
;; The start screen (docs/PRODUCT.md): what the middle of the window shows while no document is open. It is a pane of the dock that is in no
;; layout which is kept: start-shown puts it where there is no document, and start-left-out takes it away from what the dock says.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" action? button column element? recent-files row scroll-area
                  signal-peek signal-view text)
         (only-in "../rally/rally/dock.rkt" dock-apply dock-close-edit dock-insert dock-layout? dock-panes)
         "../rackmac-kernel/main.rkt" "panel.rkt" "files.rkt" "workspace.rkt")
(provide start-pane
         (contract-out
          [start-shown (-> dock-layout? dock-layout?)]
          [start-left-out (-> dock-layout? dock-layout?)]
          [start-page (->* () #:rest (listof action?) element?)]))      ; with a button for each action

(define start-pane 'start-page)       ; a pane that is no document has a symbol, as the panels have
(define (start-shown layout) (if (andmap panel-pane? (dock-panes layout)) (dock-insert layout start-pane '(center)) layout))
(define (start-left-out layout) (if (memq start-pane (dock-panes layout)) (dock-apply layout (dock-close-edit start-pane)) layout))

(define most 8)
(define (start-page . actions)
  (scroll-area #:grow 1
               (column #:padding 40 #:gap 24 #:align 'start
                       (text application-name #:style-class 'title)
                       (apply row #:gap 8
                              (append (for/list ([a (in-list actions)]) (button #:action a))
                                      (list (button "Add Folder\u2026" #:action (lambda () (void (run-from-window! #f 'add-notes-folder)))))))
                       (signal-view recent-files recent))))
(define (recent paths)
  (define there (filter file-exists? paths))
  (apply column #:gap 4 #:align 'start
         (if (null? there)
             '()
             (cons (text "Recent" #:style-class 'heading)
                   (for/list ([p (in-list (take there (min most (length there))))])
                     (define-values (folder name _dir?) (split-path p))
                     (button (path->string name) #:style-class 'subtle #:tooltip (path->string p) #:action (lambda () (void (open-file! p)))))))))
