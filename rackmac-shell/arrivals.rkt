#lang racket/base
;; What comes into a text from outside, by Paste or by being dropped on it: files, a picture, or words. A kind of document says what it does with
;; them, and what it leaves the text view pastes as it always does (rackmac #963).
;;
;;   (register! 'text-arrivals 'markdown (lambda (view form value from to version) (and (eq? form 'picture) (keep-it! ...) #t)) #:scope (in-kind 'markdown))
;;
;; Paste goes from what has the keyboard outwards, so the layer hears it when the editor's own keys leave it alone, as those of rackmac-parts/editor do.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" request-clipboard signal-peek)
         (only-in "../rally/rally/element.rkt" define-element drag-data-files drop-event-actions drop-event-data drop-event-x drop-event-y drop-target
                  element-absolute-bounds element-children element-root-of element? event-type intrinsic-size key-event-key key-event-mods layout-child! place-child!
                  properties property root-focused shortcut? takes/c)
         (only-in "../rally/rally/draw.rkt" rect-h rect-w rect-x rect-y)
         (only-in "../rally/rally/editor.rkt" sel-range-from sel-range-to selection-main selection-ranges text-view-position-at text-view-run! text-view-state-of
                  text-view-state-selection text-view?)
         "../rackmac-kernel/main.rkt" "inside.rkt" "workspace.rkt")
(provide text-arrivals-kind arrival-layer
         (contract-out [taker-in (-> view-id? (or/c #f procedure?))]))

(define form/c (or/c 'files 'text 'picture))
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
  #:drop (lambda (el) (drop-target #:over (lambda (e) (and (drop-place el e) 'copy)) #:on-drop (lambda (e _action) (dropped! el e)))))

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

;; Files are all that is taken here: words the text view takes itself.
(define (drop-place el e)
  (define text (writable el))
  (and text (property el 'view) (memq 'copy (drop-event-actions e)) (pair? (drag-data-files (drop-event-data e))) (taker-in (property el 'view))
       (let* ([mine (element-absolute-bounds el)] [its (element-absolute-bounds text)]
              [x (- (+ (drop-event-x e) (rect-x mine)) (rect-x its))] [y (- (+ (drop-event-y e) (rect-y mine)) (rect-y its))])
         (and (< -1 x (rect-w its)) (< -1 y (rect-h its)) (text-view-position-at text x y)))))
(define (dropped! el e)
  (define place (drop-place el e))
  (define take (and place (taker-in (property el 'view))))
  (when take (void (take 'files (drag-data-files (drop-event-data e)) place place))))
