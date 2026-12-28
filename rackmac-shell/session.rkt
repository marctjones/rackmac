#lang racket/base
;; The session: the files that are open, where their tabs are, and each view's selection and scroll, kept in Rally's settings
;; file while the shell runs, so that a crash loses at most the last second or two. The next start brings them back. It is
;; computed from the workspace alone. A document that was never saved has no file to come back from: Rally's recovery has it.
;;
;; Which files are kept, which come back and where in them, says the service `session`, whose provider is a part. It sees places
;; (entries.rkt) and no layout, and can add no file. Where it fails every file is kept.
(require racket/contract/base racket/list racket/match
         (only-in "../rally/rally/main.rkt" call-after datum->placement dock-apply dock-close-edit dock-layout dock-layout-center
                  dock-layout-sides dock-layout? dock-panes dock-selected? dock-side dock-side-content dock-side-open? dock-side-side dock-side-size
                  dock-split dock-split-axis dock-split-children dock-split-weights dock-tabs dock-tabs-panes dock-tabs-selected
                  dock-tabs? placement->datum placement? setting signal-observe! signal-peek signal-set! window-placement window?
                  with-transaction)
         (only-in "../rally/rally/editor.rkt" make-selection sel-range-anchor sel-range-head selection-length-ok? selection-main-index
                  selection-ranges selection-single selection?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text rope-length [document? text?])
         "entries.rkt" "files.rkt" "folding.rkt" "panel.rkt" "workspace.rkt")
(provide
 (contract-out
  [restore-session! (-> void?)]                      ; opens what the last run had open
  [restore-place! (-> (or/c #f view-id?) void?)]     ; the selection and scroll its file had, where the text has that place
  [saved-placement (-> (or/c #f placement?))]        ; where the window was
  [keep-session! (-> void?)]                         ; from now on the session is kept
  [end-session! (-> window? void?)]))                ; keeps everything as it is now, as the window closes, and nothing after it

;; As it is written.
(struct session (layout focus places) #:prefab)

(define saved (setting 'session #f #:contract (or/c #f session?)))
;; What each view folds (folding.rkt), as (list view path folds) for each that folds something. Beside the session, whose provider does not deal with it.
(define saved-folds (setting 'folds '() #:contract list?))
(define saved-window (setting 'window #f #:contract (or/c #f list?)))
(define (saved-placement) (datum->placement (signal-peek saved-window)))

;; ---- the layout as data -----------------------------------------------------------------------------

(define (layout->datum l)
  (cons (node->datum (dock-layout-center l))
        (for/list ([s (in-list (dock-layout-sides l))])
          (list (dock-side-side s) (node->datum (dock-side-content s)) (dock-side-size s) (dock-side-open? s)))))
(define (node->datum n)
  (if (dock-tabs? n)
      (list 'tabs (dock-tabs-panes n) (dock-tabs-selected n))
      (list 'split (dock-split-axis n) (map node->datum (dock-split-children n)) (dock-split-weights n))))

;; view-for: the view that shows now what a view of the last run did.
(define (datum->layout d view-for)
  (define (node d)
    (match d
      [(list 'tabs panes selected) (dock-tabs (map view-for panes) (and selected (view-for selected)))]
      [(list 'split axis children weights) (dock-split axis (map node children) weights)]))
  (match-define (cons center sides) d)
  (apply dock-layout (node center)
         (for/list ([s (in-list sides)])
           (match-define (list side content size open?) s)
           (dock-side side (node content) #:size size #:open? open?))))
(define (without layout panes) (for/fold ([l layout]) ([pane (in-list panes)]) (dock-apply l (dock-close-edit pane))))

;; ---- the service ------------------------------------------------------------------------------------

;; (keep places) is asked as they change, and (bring-back places) at the start; each gives those that stay.
(define session-doc "Chooses which open files come back at the next start.")
(register! 'service-slot 'session
           (make-service-slot 'session
                              (flat-named-contract "the operations keep and bring-back"
                                (lambda (v)
                                  (and (hash? v) (immutable? v)
                                       (for/and ([o (in-list '(keep bring-back))])
                                         (define f (hash-ref v o #f))
                                         (and (procedure? f) (procedure-arity-includes? f 1))))))
                              #f #:deadline 200 #:doc session-doc)
           #:doc session-doc)
(register! 'setting 'services.session
           (make-setting-spec 'services.session symbol? 'default #:doc "Which provider the service session uses."))

;; The places that the provider leaves, each of a file and a view it was given.
(define (asked operation places)
  (define answer
    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the session's ~a failed: ~a" operation (exn-message e)) places)])
      (call-service 'session operation places)))
  (define (given? p)
    (for/or ([q (in-list places)]) (and (equal? (place-view p) (place-view q)) (equal? (place-path p) (place-path q)))))
  (if (and (list? answer) (andmap place? answer))
      (remove-duplicates (filter given? answer) #:key place-view)
      places))

;; ---- keeping it -------------------------------------------------------------------------------------

(define (session-of w)
  (define places
    (for*/list ([view (in-list (dock-panes (shown-layout w)))]
                [path (in-value (let ([r (view-record w view)]) (and r (document-record-source r))))] #:when (path? path))
      (define v (view-of w view))
      (define s (view-state-selection v))
      (place view (path->string path)
             (if (selection? s) (for/list ([r (in-list (selection-ranges s))]) (cons (sel-range-anchor r) (sel-range-head r))) '((0 . 0)))
             (if (selection? s) (selection-main-index s) 0)
             (view-state-scroll v))))
  (define chosen (asked 'keep places))
  (define kept (map place-view chosen))
  (define gone (filter-not panel-pane? (remove* kept (dock-panes (shown-layout w)))))
  (session (layout->datum (without (shown-layout w) gone))
           (and (memv (workspace-focus w) kept) (workspace-focus w))
           chosen))
(define (folds-of w places)
  (for*/list ([p (in-list places)] [folds (in-value (kept-folds (view-of w (place-view p)) (document-record-value (view-record w (place-view p)))))] #:when (pair? folds))
    (list (place-view p) (place-path p) folds)))
(define (save!)
  (define w (signal-peek workspace-signal))
  (define s (session-of w))
  (signal-set! saved s)
  (signal-set! saved-folds (folds-of w (session-places s)))
  (void))

(define pause 1000)      ; ms: the session is written at most this often
(define keeping? #f)
(define waiting? #f)
(define (save-soon!)
  (when (and keeping? (not waiting?))
    (set! waiting? #t)
    (void (call-after pause (lambda () (set! waiting? #f) (when keeping? (save!)))))))
(void (signal-observe! workspace-signal (lambda (_) (save-soon!))))

(define (keep-session!) (set! keeping? #t))
(define (end-session! window)
  (signal-set! saved-window (placement->datum (window-placement window)))
  (save!)
  (set! keeping? #f))

;; ---- bringing it back -------------------------------------------------------------------------------

(define last-folds '())  ; what they folded, as saved-folds has it
(define last-run '())    ; the places of the session this run began with

(define (restore-session!)
  (define s (signal-peek saved))
  (when s
    ;; A session that is not as this version writes it opens what it can.
    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the last session was not restored: ~a" (exn-message e)))])
      (with-transaction (restore! s)))))

(define (restore! s)
  ;; Another version may have written them otherwise. What is not a place is left out here, since restore-place! reads last-run too.
  (define written (session-places s))
  (set! last-run (asked 'bring-back (if (list? written) (filter place? written) '())))
  (set! last-folds (signal-peek saved-folds))
  (define views   ; of the last run -> of this one
    (for*/hasheqv ([p (in-list last-run)] #:when (file-exists? (place-path p)) [view (in-value (open-file! (place-path p)))] #:when view)
      (put! view p)
      (values (place-view p) view)))
  (define old (datum->layout (session-layout s) values))
  (define gone (filter-not (lambda (pane) (if (panel-pane? pane) (panel-named pane) (hash-has-key? views pane))) (dock-panes old)))
  (define layout (datum->layout (layout->datum (without old gone)) (lambda (pane) (if (panel-pane? pane) pane (hash-ref views pane)))))
  ;; Nothing had the focus when the one that did is not kept, such as a new document that was not saved: then a tab in front has it.
  (define focus
    (or (hash-ref views (session-focus s) #f)
        (findf (lambda (pane) (and (not (panel-pane? pane)) (dock-selected? layout pane))) (dock-panes layout))))
  (change-workspace! (layout-change layout) (focus-change focus)))

(define (restore-place! view)
  (define record (and view (view-record (current-workspace) view)))
  (define path (and record (document-record-source record)))
  (define p (and (path? path) (findf (lambda (p) (equal? (place-path p) (path->string path))) last-run)))
  (when p (put! view p)))
(define (put! view p)
  (define value (document-record-value (view-record (current-workspace) view)))
  ;; a view of a part's own reads this once it has the file, and looks whether it can be
  (when (and (not (text? value)) (place-scroll p)) (update-view! view #:scroll (place-scroll p)))
  (define ranges (for/list ([r (in-list (place-ranges p))]) (car (selection-ranges (selection-single (car r) (cdr r))))))
  (define selection (make-selection ranges (place-main p)))
  (when (and (text? value) (selection-length-ok? selection (rope-length (document-text value))))
    (update-view! view #:selection selection #:scroll (place-scroll p)))
  (define folds (findf (lambda (f) (and (list? f) (= (length f) 3) (equal? (first f) (place-view p)) (equal? (second f) (place-path p)) (list? (third f)))) last-folds))
  (when folds (fold-again! view (third folds))))
