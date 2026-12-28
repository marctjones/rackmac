#lang racket/base
;; What comes into a text from outside, by Paste or by being dropped on it: files, a picture, or words. A kind of document says what it does with
;; them, and what it leaves the text view pastes as it always does (rackmac #963).
;;
;;   (register! 'text-arrivals 'markdown (lambda (view form value from to version) (and (eq? form 'picture) (keep-it! ...) #t)) #:scope (in-kind 'markdown))
;;
;; Paste goes from what has the keyboard outwards, so the layer hears it when the editor's own keys leave it alone, as those of rackmac-parts/editor do.
(require racket/contract/base racket/file racket/list
         (only-in "../rally/rally/main.rkt" request-clipboard signal-peek theme-color)
         (only-in "../rally/rally/element.rkt" define-element drag-data-files drag-data-forms drop-event-actions drop-event-data drop-event-x drop-event-y drop-target
                  element-absolute-bounds element-children element-data element-root-of element-theme element? event-type intrinsic-size invalidate! key-event-key key-event-mods layout-child! place-child!
                  properties property request-drag-data root-focused shortcut? takes/c)
         (only-in "../rally/rally/draw.rkt" fill-rect! rect-h rect-w rect-x rect-y)
         (only-in "../rally/rally/editor.rkt" sel-range-from sel-range-to selection-main selection-ranges text-view-position-at text-view-position-rect text-view-run! text-view-state-of
                  text-view-state-selection text-view?)
         "../rackmac-kernel/main.rkt" "inside.rkt" "workspace.rkt")
(provide text-arrivals-kind arrival-layer
         (contract-out [taker-in (-> view-id? (or/c #f procedure?))]))

;; 'promised: files too, which another program, such as Mail or Photos, had only promised and wrote for this into a new folder. Who takes them has to keep them
;; somewhere else and delete that folder.
(define form/c (or/c 'files 'promised 'text 'picture))
(define-registry-kind text-arrivals
  #:key symbol?
  ;; What came, as Rally's clipboard gives that form, the place it is for, from and to, and the version of the document that they are of. On the window's
  ;; thread; gives whether it takes it.
  #:value (-> view-id? form/c any/c exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer? any/c)
  #:access '(documents change)
  #:doc "What a kind of document does with files, pictures and words that are pasted or dropped into it.")

(define (taker-in view)
  (define w (signal-peek workspace-signal))
  (define record (view-record w view))
  (define all (if record (resolve-every 'text-arrivals (scope-chain w (current-registry) view)) '()))
  (and (pair? all)
       (let ([version (document-record-version record)] [take (entry-value (first all))])
         (lambda (form value from to) (take view form value from to version)))))

;; The first of these that there is. A program that copies words may give a picture of them too, and one that copies a file its name.
(define in-order '(files text picture))

(define-element arrival-layer
  #:properties (properties [view #f #:contract (or/c #f view-id?)]
                           [text-element #f #:contract (or/c #f element?)])
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:layout (lambda (el c)
             (define inside (car (element-children el)))
             (define its (layout-child! inside c))
             (place-child! inside 0 0)
             its)
  #:edits (lambda (el) (if (typed-in el) (hasheq 'paste #t) (hasheq)))
  #:on-event (lambda (el e)
               (case (event-type e)
                 [(focus) (heard-focus el) #f]
                 [(paste) (and (typed-in el) (paste! el))]
                 [(key-down) (and (memv (key-event-key e) '(#\v #\V)) (shortcut? e) (null? (remq* '(meta control) (key-event-mods e))) (typed-in el) (paste! el))]
                 [else #f]))
  #:paint-over (lambda (el g _w _h) (paint-mark el g))
  #:drop (lambda (el) (drop-target #:over (lambda (e) (define place (drop-place el e)) (mark! el place) (and place 'copy))
                                   #:on-leave (lambda () (mark! el #f))
                                   #:on-drop (lambda (e _action) (dropped! el e)))))

(define (writable el)
  (define text (property el 'text-element))
  (and text (text-view? text) (not (property text 'read-only?)) text))
;; The text, while it is what has the keyboard, and not a field beside it or something in it.
(define (typed-in el)
  (define text (writable el))
  (and text (eq? (root-focused (element-root-of el)) text) text))

;; The text has the keyboard again, and not something in it.
(define (heard-focus el)
  (define text (property el 'text-element))
  (when (and text (property el 'view) (eq? (root-focused (element-root-of el)) text))
    (back-outside! (property el 'view) (text-view-state-selection (text-view-state-of text)))
    (outside-focused! (property el 'view))))

(define (paste! el)
  (define text (typed-in el))
  (define (plainly!) (void (text-view-run! text 'paste)))
  (define (selected) (text-view-state-selection (text-view-state-of text)))
  (if (and (property el 'view) (taker-in (property el 'view)) (null? (rest (selection-ranges (selected)))))
      (request-clipboard in-order
                         (lambda (form value)
                           (when (and form (eq? (writable el) text) (element-root-of text))
                             (define take (taker-in (property el 'view)))   ; the document may have changed while the clipboard's owner took its time
                             (define at (selection-main (selected)))
                             (unless (and take (take form value (sel-range-from at) (sel-range-to at))) (plainly!)))))
      (plainly!))
  #t)

;; Where what is dragged would go, as a caret there.
(define (mark! el place)
  (unless (equal? place (hash-ref (element-data el) 'mark #f))
    (hash-set! (element-data el) 'mark place)
    (invalidate! el '(paint))))
(define (paint-mark el g)
  (define place (hash-ref (element-data el) 'mark #f))
  (define text (and place (writable el)))
  (define r (and text (text-view-position-rect text place)))
  (when r
    (define-values (mine its) (values (element-absolute-bounds el) (element-absolute-bounds text)))
    (fill-rect! g (theme-color (element-theme el) 'accent) (- (+ (rect-x its) (rect-x r)) (rect-x mine) 1) (- (+ (rect-y its) (rect-y r)) (rect-y mine)) 2 (rect-h r))))

;; Files and pictures are all that is taken here: words the text view takes itself.
(define (takes? forms) (or (memq 'files forms) (and (memq 'picture forms) (not (memq 'text forms)))))
(define (drop-place el e)
  (define text (writable el))
  (and text (property el 'view) (memq 'copy (drop-event-actions e)) (takes? (drag-data-forms (drop-event-data e))) (taker-in (property el 'view))
       (let* ([mine (element-absolute-bounds el)] [its (element-absolute-bounds text)]
              [x (- (+ (drop-event-x e) (rect-x mine)) (rect-x its))] [y (- (+ (drop-event-y e) (rect-y mine)) (rect-y its))])
         (and (< -1 x (rect-w its)) (< -1 y (rect-h its)) (text-view-position-at text x y)))))
(define (dropped! el e)
  (define place (drop-place el e))
  (define take (and place (taker-in (property el 'view))))
  (define d (drop-event-data e))
  (cond
    [(not take) (void)]
    [(pair? (drag-data-files d)) (void (take 'files (drag-data-files d) place place))]
    [(memq 'files (drag-data-forms d))
     (define folder (make-temporary-directory "rackmac~a"))
     (request-drag-data d '(files) #:folder folder
                        (lambda (form files)
                          (unless (and form (pair? files) (take 'promised files place place)) (delete-directory/files folder #:must-exist? #f))))]
    [else (request-drag-data d '(picture) (lambda (form picture) (when form (void (take 'picture picture place place)))))]))
