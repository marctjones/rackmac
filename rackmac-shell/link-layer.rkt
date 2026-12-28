#lang racket/base
;; What a pointer does with links in a text: resting on one says where it goes, and a click with Mod follows it. A pressed-link, such as the
;; box of a task, needs no Mod, and nothing is said about it. It lies round the editor,
;; which is a part's and may be another one, and hears what the text does not use. So every editor with a text view has it.
(require racket/contract/base "on-paper.rkt"
         (only-in "../rally/rally/main.rkt" set-property!)
         (only-in "../rally/rally/element.rkt" define-element element-absolute-bounds element-ancestors element-children element-data element? event-type event-x event-y
                  intrinsic-size layout-child! place-child! pointer-event-button pointer-event-clicks pointer-event? properties property
                  run-callback! shortcut? takes/c)
         (only-in "../rally/rally/draw.rkt" rect-contains? rect-h rect-w rect-x rect-y)
         (only-in "../rally/rally/editor.rkt" sel-range-empty? selection-main text-view-position-at text-view-range-rects text-view-state-of
                  text-view-state-selection text-view?)
         (only-in "../rackmac-kernel/main.rkt" view-id?) "entries.rkt")
(provide link-layer
         (contract-out
          ;; The view whose text an element is in, or #f: for what stands in the text, such as a picture.
          [view-round (-> element? (or/c #f view-id?))]
          ;; A signal of the decoration sources that this text is shown with, or #f where it is not in a pane.
          [marks-round (-> element? any/c)]))

;; text-element: that of the editor there now. link-at: a place in the text -> document-link or #f. on-follow: is given such a place.
(define-element link-layer
  #:properties (properties [view #f #:contract (or/c #f view-id?)]
                           [text-element #f #:contract (or/c #f element?)]
                           [marks-of-text (lambda () #f) #:contract (takes/c (-> any/c))]          ; gives that signal
                           [link-at void #:contract (takes/c (-> exact-nonnegative-integer? any/c))]
                           [on-follow #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))])
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:layout (lambda (el c)
             (define inside (car (element-children el)))
             (define its (layout-child! inside c))
             (place-child! inside 0 0)
             its)
  #:on-event (lambda (el e)
               (case (and (pointer-event? e) (event-type e))
                 [(pointer-move) (rest-on! el (under el e) (shortcut? e)) #f]
                 [(pointer-leave) (rest-on! el #f #f) #f]
                 [(click)
                  (define at (and (eq? (pointer-event-button e) 'left) (under el e)))
                  (define again? (> (pointer-event-clicks e) 1))     ; and so a word is selected, by the click and not by a drag
                  (define follows? (and at (if (pressed-link? (cdr at)) (or again? (nothing-selected? el)) (and (shortcut? e) (not again?) (nothing-selected? el)))))
                  (when follows? (run-callback! el 'on-follow (car at)))
                  follows?]
                 [else #f])))

;; (cons place document-link) for the link whose words are under the pointer, or #f.
(define (under el e)
  (define text (property el 'text-element))
  (and text (text-view? text)
       (let* ([mine (element-absolute-bounds el)] [its (element-absolute-bounds text)]
              [x (- (+ (event-x e) (rect-x mine)) (rect-x its))]
              [y (- (+ (event-y e) (rect-y mine)) (rect-y its))]
              [place (and (< -1 x (rect-w its)) (< -1 y (rect-h its)) (text-view-position-at text x y))]
              ;; the nearest place to the right half of its last letter is after it
              [link (and place (or ((property el 'link-at) place) (and (> place 0) ((property el 'link-at) (sub1 place)))))])
         (and (document-link? link)
              (for/or ([r (in-list (text-view-range-rects text (document-link-from link) (document-link-to link)))]) (rect-contains? r x y))
              (cons (document-link-from link) link)))))
(define (nothing-selected? el)
  (sel-range-empty? (selection-main (text-view-state-selection (text-view-state-of (property el 'text-element))))))

(define (view-round el) (let ([its (findf link-layer? (element-ancestors el))]) (cond [its (property its 'view)] [(current-paper) => for-paper-view] [else #f])))

(define (marks-round el) (let ([its (findf link-layer? (element-ancestors el))]) (and its ((property its 'marks-of-text)))))

(define longest-shown 300)
(define how-to (if (eq? (system-type) 'macosx) "Command-click to open" "Ctrl+click to open"))
(define (rest-on! el found mod?)
  (define pressed? (and found (pressed-link? (cdr found))))
  (define target (and found (not pressed?) (document-link-target (cdr found))))
  (define hint
    (and target (format "~a\n~a" (if (> (string-length target) longest-shown) (string-append (substring target 0 longest-shown) "\u2026") target) how-to)))
  (unless (equal? hint (property el 'tooltip)) (set-property! el 'tooltip hint))
  (define text (property el 'text-element))
  (define hand? (and found (or mod? pressed?) #t))
  (define its-own (hash-ref (element-data el) 'its-own #f))   ; while the hand shows, (cons text cursor): what is to be put back
  (cond [(and text hand? (not its-own))
         (hash-set! (element-data el) 'its-own (cons text (property text 'cursor)))
         (set-property! text 'cursor 'pointer)]
        [(and its-own (not hand?))
         (hash-remove! (element-data el) 'its-own)
         (set-property! (car its-own) 'cursor (cdr its-own))]))
