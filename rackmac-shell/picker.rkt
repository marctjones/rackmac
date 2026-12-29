#lang racket/base
;; Picking one of many (docs/SERVICES.md §7.2): the service `picker`, whose provider is a part, and the place in the window where it
;; shows. The part is given titles and gives a view; what they stand for, and what is done with the one picked, it never sees. Which titles go with what
;; is typed is said here (matching.rkt), and so is what else can be done with the one that is highlighted: the commands that take what it stands for.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" button call-soon column element? focus! list-view-rows list-view? menu popup signal signal-peek signal-set! signal-view text-field-select-all! text-field-text text-field?)
         (only-in "../rally/rally/element.rkt" element-absolute-bounds element-descendants element-focusable? element-root-of element-theme perform property root-add-key-hook! root-focused root-height root-open-overlay! root-overlays root-remove-key-hook! root-width rows-index theme-color)
         (only-in "../rally/rally/draw.rkt" fill-rounded-rect! rect rect-bottom rect-x rect-y shadow stroke-rounded-rect!)
         "../rackmac-elements/main.rkt" "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "entries.rkt" "matching.rkt" "menus.rkt" "surface-text.rkt" "views.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" element-after-layout!))

(define answer/c (or/c #f candidate? string?))
(provide
 (contract-out
  ;; On the interface thread. finish is given one of the request's candidates, or what was typed, or #f, once the window has the focus
  ;; back where it was. One pick shows at a time: another ends the one before. values: what each candidate stands for, as a presented, for the
  ;; menu of its row; without one a row has none. back: with it there is a button Back, which ends the pick and calls it instead of finish.
  [pick! (->* (pick-request? (-> answer/c any)) (#:values (listof (or/c #f presented?)) #:back (or/c #f (-> any))) void?)]
  ;; Shows an element of the shell's own in the same place, under this title. What it gives takes the answer, on the window's thread; finish is given that, or #f
  ;; when it is closed without one.
  [show-over! (->* (string? (-> element?) (-> any/c any)) (#:back (or/c #f (-> any))) (-> any/c any))]
  [picker-layer (-> element?)]))   ; for the window, once, last in its column: it takes no room there

;; The answer may come from any thread. Loading the part again, when it was ended, is not in the deadline.
(register! 'service-slot 'picker
           (make-service-slot 'picker (-> picking? (-> answer/c any) view?) #f #:deadline 200
                              #:doc "Shows candidates and has the person pick one.")
           #:doc "Shows candidates and has the person pick one.")
(register! 'setting 'services.picker
           (make-setting-spec 'services.picker symbol? 'default #:doc "Which provider the service picker uses."))

(struct open-pick (title make finish highlighted back) #:authentic)   ; make: gives the element. highlighted: gives the presented of the row that is, or #f
(define shown (signal #f #:equal? eq?))
(define layer #f)

(define (pick! request finish #:values [values #f] #:back [back #f])
  (define (answered answer)
    (define its
      (if (candidate? answer)
          (for/first ([c (in-list (pick-request-candidates request))] #:when (eqv? (candidate-key c) (candidate-key answer))) c)
          answer))
    (unless (or (not answer) (candidate? its) (and (string? its) (pick-request-typed? request)))
      (raise-arguments-error 'picker "that is no answer to what was asked" "answer" answer))
    (call-soon (lambda () (give! its))))   ; it may answer before there is a give!
  (define choose (service-ref 'picker (context-scope (make-context (signal-peek workspace-signal) #:source 'menu))))
  (define candidates (list->vector (pick-request-candidates request)))
  (define titles (map candidate-title (pick-request-candidates request)))
  (define at #f)
  (define asked
    (picking (pick-request-title request) (pick-request-prompt request) (pick-request-problem request) (pick-request-candidates request)
             (pick-request-typed? request) (pick-request-initial request)
             (kernels-own (lambda (typed) (for/list ([i (in-list (matching typed titles))]) (vector-ref candidates i))))
             (kernels-own (lambda (c) (set! at (and c (for/first ([(its i) (in-indexed candidates)] #:when (eqv? (candidate-key its) (candidate-key c))) i)))))))
  (define view (choose asked (kernels-own answered)))
  (define give! (show! (view-title view) (lambda () (view-element view #:on-described focus-first!)) finish (lambda () (and values at (list-ref values at))) back))
  (void))
(define (show-over! title make finish #:back [back #f]) (show! title make finish (lambda () #f) back))
;; What is given takes the answer, on the window's thread.
(define (show! title make finish highlighted back)
  (define before (signal-peek shown))
  (define now (open-pick title make finish highlighted back))
  (when before (end! before #f))
  (void (signal-set! shown now))
  (lambda (answer) (end! now answer)))

;; An answer that comes again, or late, is nothing.
(define (end! p answer) (close! p (lambda () (perform (open-pick-finish p) answer))))
(define drop-keys #f)
(define (close! p finish)
  (when (eq? p (signal-peek shown))
    (signal-set! shown #f)
    (when drop-keys (drop-keys) (set! drop-keys #f))
    ;; At the turn after the frame that closes it is laid out, the focus is where it was.
    (if (and layer (element-root-of layer)) (element-after-layout! layer (lambda () (call-soon finish))) (finish))))

(define widest 560)
(define highest 380)
(define from-top 48)

(define (picker-layer)
  (set! layer (signal-view shown (lambda (p) (if p (overlay p) (column)))))
  layer)

;; Near the top of the window and in the middle, as wide as that allows. A part's popup can reach past its place, and so it can here.
(define (overlay p)
  (define root (element-root-of layer))
  (define at (element-absolute-bounds layer))
  (define width (min widest (max 0 (- (root-width root) 24))))
  (define height (max 60 (min highest (- (root-height root) from-top 24))))
  (define all? #f)          ; Select All chose every row that Find now shows
  (define field-all? #f)    ; the field's own text is what Select All last chose
  (define chosen-text "")
  (define mod (shortcut-mod))
  (define (field-now)
    (define dialog (picker-dialog))
    (and dialog (findf text-field? (cons dialog (element-descendants dialog)))))
  (when drop-keys (drop-keys))
  (define (hear type key mods)
    (cond
      [(not (and (eq? type 'key-down) (picker-dialog))) #f]
      [(and (char? key) (null? mods)) (set! all? #f) (set! field-all? #f) #f]
      [(and (equal? key #\f) (equal? mods (list mod))) (find-in-picker!) #t]
      [(and (equal? key #\a) (equal? mods (list mod)))
       (define field (field-now))
       (cond
         [(and field (text-field? (root-focused root)) (positive? (string-length (text-field-text field)))
               (not (and field-all? (equal? chosen-text (text-field-text field)))))
          (text-field-select-all! field)
          (set! field-all? #t)
          (set! chosen-text (text-field-text field))
          (set! all? #f)]
         [else (set! all? #t) (set! field-all? #f)])
       #t]
      [(and (equal? key #\c) (equal? mods (list mod)))
       (cond [all? (copy-picker! p #t)]
             [(and field-all? (field-now)) (copy-lines! (list (text-field-text (field-now))))]
             [else (copy-picker! p #f)])
       #t]
      [else #f]))
  (root-add-key-hook! root hear)
  (set! drop-keys (lambda () (root-remove-key-hook! root hear)))
  (popup #:open? #t #:on-dismiss (lambda () (end! p #f))
         #:anchor (rect (- (/ (- (root-width root) width) 2) (rect-x at)) (- from-top (rect-y at)) width 0)
         (column #:role 'dialog #:name (open-pick-title p) #:width width #:height height #:padding 8
                 #:backdrop ground
                 #:shadow (shadow #:y 8 #:blur 16) #:shadow-radius 8
                 #:context-menu (lambda () (row-menu p))
                 #:keys (for/hash ([key (in-list menu-keys)]) (values key (lambda () (open-row-menu! p))))
                 ((open-pick-make p))
                 ;; under it, since a popup gives the keyboard to the first that takes it
                 (and (open-pick-back p) (button "Back" #:align-self 'start #:action (lambda () (close! p (open-pick-back p))))))))
;; The popup is not a child of the layer, so the rows and the field are found from the window's root.
(define (picker-dialog)
  (define root (and layer (element-root-of layer)))
  (and root
       (for/or ([over (in-list (root-overlays root))])
         (findf (lambda (el) (eq? (property el 'role) 'dialog)) (cons over (element-descendants over))))))
(define (find-in-picker!)
  (define dialog (picker-dialog))
  (define field (and dialog (findf element-focusable? (element-descendants dialog))))
  (when field (focus! field)))
(define (copy-picker! p all?)
  (define dialog (picker-dialog))
  (define el (and dialog (findf list-view? (element-descendants dialog))))
  (cond
    [el (copy-lines! (if all? (list-lines el) (highlighted-lines p el)))]
    [else (void)]))
(define (highlighted-lines _p el)
  (define lines (list-lines el))
  (define key (property el 'selected))
  (define i (and key (rows-index (list-view-rows el) key)))
  (cond [(and i (< i (length lines))) (list (list-ref lines i))]
        [(pair? lines) (list (car lines))]
        [else '()]))

;; What can be done with the highlighted row beside picking it. The picker stays, so that several can be done, one after another.
(define (row-menu p)
  (define its ((open-pick-highlighted p)))
  (and its (value-menu (list its) #:standard '(copy))))
;; The field with the focus has a menu of its own for these keys; here they are for the row. Control-Return is the Mac's.
(define menu-keys '((menu) (shift f10) (control enter)))
(define (open-row-menu! p)
  (define entries (row-menu p))
  (define root (element-root-of layer))
  (define field (root-focused root))
  (when (and entries field)
    (define its (menu entries))
    (define under (element-absolute-bounds field))
    (root-open-overlay! root its #:anchor (rect (rect-x under) (rect-bottom under) 0 0) #:placement 'pointer #:focus its #:from field)))
;; A popup gives the focus to what is in it when it opens, and a described view comes later.
(define (focus-first! el)
  (define field (findf element-focusable? (element-descendants el)))
  (when (and field (element-root-of el)) (focus! field)))
(define (ground el g w h)
  (define (color name) (theme-color (element-theme el) name))
  (fill-rounded-rect! g (color 'surface) 0 0 w h 8)
  (stroke-rounded-rect! g (color 'stroke) 1 0.5 0.5 (- w 1) (- h 1) 8))
