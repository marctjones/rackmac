#lang racket/base
;; The rows above and below the document that features register (fast path, §2 rule 8): Find's bar
;; (below), the file-change banner (above), later Word's banner. GUI-free: this module keeps the
;; registry and each window's shown state; the window shell (rally-app.rkt) draws the rows, so a
;; feature names no window system.
;;
;; A feature registers a builder, run once per window: it gives a window-bar, the view the shell
;; shows (a Rally element on Rally) and the controller the feature drives (main-bar's answer). A
;; bar starts hidden; its owner shows it with set-bar-shown!. `refresh`, when given, runs as the tab
;; or the window changes (the banner says what is true of the tab now). Registered while an
;; extension loads, a bar goes when it unloads (owner.rkt).
;;
;; The shell side: (make-bars-window #:on-change #:refresh-tabs) builds every
;; registered bar for one window; (bars-window-shown w where) is what to draw there now, and
;; #:on-change runs whenever that may have changed. set-current-bars-window! names the window the
;; feature-facing procedures (main-bar, set-bar-shown!, focus-editor!...) act on.
;;
;;   (register-bar! 'find (lambda () (window-bar (find-bar-view fb) fb)) #:where 'below)
;;   (set-bar-shown! 'find #t)   (main-bar 'find) -> fb
(require racket/contract/base "owner.rkt" (only-in "hook.rkt" run-hook add-hook!))

(struct window-bar (view controller))
(struct bar-spec (key builder where order refresh))
;; built: key -> window-bar; shown-keys: key -> #t while shown
(struct bars-window (built shown-keys on-change refresh-tabs))

(define where/c (or/c 'above 'below))

(provide
 (contract-out
  [struct window-bar ([view any/c] [controller any/c])]
  [register-bar! (->* (symbol? (-> window-bar?)) (#:where where/c #:order real? #:refresh (or/c #f (-> any))) void?)]
  [unregister-bar! (-> symbol? void?)]
  [registered-bars (-> (listof symbol?))]
  [main-bar (-> symbol? any/c)]
  [bar-shown? (-> symbol? boolean?)]
  [set-bar-shown! (-> symbol? any/c void?)]
  [refresh-bars! (-> void?)]
  [register-tab-note! (-> (-> any/c (or/c #f string?)) void?)]
  [tab-note (-> any/c (or/c #f string?))]
  [refresh-tabs! (-> void?)]
  [focus-editor! (-> void?)]
  ;; the shell's side
  [bars-window? (-> any/c boolean?)]
  [make-bars-window (->* () (#:on-change (-> any) #:refresh-tabs (-> any)) bars-window?)]
  [close-bars-window! (-> bars-window? void?)]
  [current-bars-window (-> (or/c #f bars-window?))]
  [set-current-bars-window! (-> (or/c #f bars-window?) void?)]
  [bars-window-shown (-> bars-window? where/c (listof (cons/c symbol? any/c)))]))

;; ---- the registry -------------------------------------------------------------------------------

(define bar-specs '())   ; ordered by `order`, then by when registered
(define windows '())     ; every open bars-window
(define current #f)      ; the one the feature-facing procedures act on

(define (registered-bars) (map bar-spec-key bar-specs))

(define (register-bar! key builder #:where [where 'above] #:order [order 50] #:refresh [refresh #f])
  (unregister-bar! key)
  (define spec (bar-spec key builder where order refresh))
  (set! bar-specs (sort (append bar-specs (list spec)) < #:key bar-spec-order))
  (for ([w (in-list windows)]) (build-bar! w spec) (changed! w))
  (register-undo! 'bar (lambda () (unregister-bar! key)))
  (void))

(define (unregister-bar! key)
  (when (memq key (registered-bars))
    (set! bar-specs (filter (lambda (s) (not (eq? (bar-spec-key s) key))) bar-specs))
    (for ([w (in-list windows)])
      (hash-remove! (bars-window-built w) key)
      (hash-remove! (bars-window-shown-keys w) key)
      (changed! w)))
  (void))

(define (build-bar! w spec)
  (hash-set! (bars-window-built w) (bar-spec-key spec) ((bar-spec-builder spec))))

(define (changed! w) ((bars-window-on-change w)))

;; ---- the current window's bars --------------------------------------------------------------------

(define (main-bar key)
  (define b (and current (hash-ref (bars-window-built current) key #f)))
  (and b (window-bar-controller b)))

(define (bar-shown? key)
  (and current (hash-has-key? (bars-window-built current) key) (hash-ref (bars-window-shown-keys current) key #f)))

(define (set-bar-shown! key on?)
  (when current
    (define on (and on? (hash-has-key? (bars-window-built current) key)))
    (unless (eq? on (hash-ref (bars-window-shown-keys current) key #f))
      (if on (hash-set! (bars-window-shown-keys current) key #t) (hash-remove! (bars-window-shown-keys current) key))
      (changed! current)))
  (void))

;; Each bar's refresh, as the tab or the window changes: another tab became the current one here;
;; the shell calls it when another window does.
(define (refresh-bars!)
  (for ([s (in-list bar-specs)] #:when (bar-spec-refresh s)) ((bar-spec-refresh s)))
  (void))
(add-hook! 'current-buffer-changed (lambda (b) (refresh-bars!)))

;; ---- the tab's note and the window's focus ---------------------------------------------------------

;; A word after the tab's name ("deleted", "renamed": #81), from the first note that has one.
(define tab-notes '())
(define (register-tab-note! f)
  (set! tab-notes (append tab-notes (list f)))
  (register-undo! 'tab-note (lambda () (set! tab-notes (remq f tab-notes)) (refresh-tabs!)))
  (void))
(define (tab-note b) (for/or ([f (in-list tab-notes)]) (f b)))

(define (refresh-tabs!) (when current ((bars-window-refresh-tabs current))) (void))

;; The keyboard back to the document (a bar closing, a banner answered): the window shell's
;; 'focus-editor hook, the one the sidebar and the toolbar run too.
(define (focus-editor!) (run-hook 'focus-editor) (void))

;; ---- the shell's side --------------------------------------------------------------------------------

(define (make-bars-window #:on-change [on-change void] #:refresh-tabs [refresh-tabs void])
  (define w (bars-window (make-hasheq) (make-hasheq) on-change refresh-tabs))
  (for ([s (in-list bar-specs)]) (build-bar! w s))
  (set! windows (append windows (list w)))
  w)

(define (close-bars-window! w)
  (set! windows (remq w windows))
  (when (eq? w current) (set! current #f))
  (void))

(define (current-bars-window) current)
(define (set-current-bars-window! w) (set! current w))

;; The bars shown at `where`, in order: (key . view).
(define (bars-window-shown w where)
  (for/list ([s (in-list bar-specs)]
             #:when (eq? (bar-spec-where s) where)
             #:when (hash-ref (bars-window-shown-keys w) (bar-spec-key s) #f)
             #:when (hash-ref (bars-window-built w) (bar-spec-key s) #f))
    (cons (bar-spec-key s) (window-bar-view (hash-ref (bars-window-built w) (bar-spec-key s))))))
