#lang racket/base
;; Picking one of many (docs/SERVICES.md §7.2): the service `picker`, whose provider is a part, and the place in the window where it
;; shows. The part is given titles and gives a view; what they stand for, and what is done with the one picked, it never sees.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" call-soon column element? focus! popup signal signal-peek signal-set! signal-view)
         (only-in "../rally/rally/element.rkt" element-absolute-bounds element-after-layout! element-descendants element-focusable? element-root-of element-theme perform root-height root-width theme-color)
         (only-in "../rally/rally/draw.rkt" fill-rounded-rect! rect rect-x rect-y shadow stroke-rounded-rect!)
         "../rackmac-elements/main.rkt" "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "entries.rkt" "views.rkt" "workspace.rkt")

(define answer/c (or/c #f candidate? string?))
(provide
 (contract-out
  ;; On the interface thread. finish is given one of the request's candidates, or what was typed, or #f, once the window has the focus
  ;; back where it was. One pick shows at a time: another ends the one before.
  [pick! (-> pick-request? (-> answer/c any) void?)]
  [picker-layer (-> element?)]))   ; for the window, once, last in its column: it takes no room there

;; The answer may come from any thread. Loading the part again, when it was ended, is not in the deadline.
(register! 'service-slot 'picker
           (make-service-slot 'picker (-> pick-request? (-> answer/c any) view?) #f #:deadline 200
                              #:doc "Shows candidates and has the person pick one.")
           #:doc "Shows candidates and has the person pick one.")
(register! 'setting 'services.picker
           (make-setting-spec 'services.picker symbol? 'default #:doc "Which provider the service picker uses."))

(struct picking (view finish) #:authentic)
(define shown (signal #f #:equal? eq?))
(define layer #f)

(define (pick! request finish)
  (define before (signal-peek shown))
  (when before (end! before #f))
  (define (answered answer)
    (define its
      (if (candidate? answer)
          (for/first ([c (in-list (pick-request-candidates request))] #:when (eqv? (candidate-key c) (candidate-key answer))) c)
          answer))
    (unless (or (not answer) (candidate? its) (and (string? its) (pick-request-typed? request)))
      (raise-arguments-error 'picker "that is no answer to what was asked" "answer" answer))
    (call-soon (lambda () (end! now its))))
  (define choose (service-ref 'picker (context-scope (make-context (signal-peek workspace-signal) #:source 'menu))))
  (define now (picking (choose request (kernels-own answered)) finish))
  (void (signal-set! shown now)))

;; An answer that comes again, or late, is nothing.
(define (end! p answer)
  (when (eq? p (signal-peek shown))
    (signal-set! shown #f)
    (define (finish) (perform (picking-finish p) answer))
    ;; Once the frame that closes it is laid out the focus is where it was.
    (if (and layer (element-root-of layer)) (element-after-layout! layer finish) (finish))))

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
  (popup #:open? #t #:on-dismiss (lambda () (end! p #f))
         #:anchor (rect (- (/ (- (root-width root) width) 2) (rect-x at)) (- from-top (rect-y at)) width 0)
         (column #:role 'dialog #:name (view-title (picking-view p)) #:width width #:height height #:padding 8
                 #:backdrop ground
                 #:shadow (shadow #:y 8 #:blur 16) #:shadow-radius 8
                 (view-element (picking-view p) #:on-described focus-first!))))
;; A popup gives the focus to what is in it when it opens, and a described view comes later.
(define (focus-first! el)
  (define field (findf element-focusable? (element-descendants el)))
  (when (and field (element-root-of el)) (focus! field)))
(define (ground el g w h)
  (define (color name) (theme-color (element-theme el) name))
  (fill-rounded-rect! g (color 'surface) 0 0 w h 8)
  (stroke-rounded-rect! g (color 'stroke) 1 0.5 0.5 (- w 1) (- h 1) 8))
