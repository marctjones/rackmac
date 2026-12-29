#lang racket/base
;; A picture in a text, in place of the words that name its file (rackmac #963). A look gives it as an inline-view of picture-in-text's inputs:
;;
;;   (replace-range from to (inline-view (inputs picture-in-text-type #:key (list 'picture "plan.png" 0) #:target "plan.png" #:words "The plan")))
;;
;; The look is worked out from the text alone, away from the window. So the file is looked for here, once the picture is in view: from the folder of
;; the document that the text is in, by the rules for links (links.rkt), so that nothing is fetched and no other computer is asked for anything.
;; Reading and decoding are on a thread of their own. A large picture is kept no larger than it can show.
(require racket/contract/base racket/list racket/match racket/math
         (only-in "../rally/rally/main.rkt" call-soon signal signal-map signal-observe! signal-peek signal-set!)
         (only-in "../rally/rally/draw.rkt" fill-rect! size size-h size-w stroke-rounded-rect! text-size)
         (only-in "../rally/rally/element.rkt" constraints-max-w define-element element-ancestors element-data draw-text! element-look element-type? event-type
                  invalidate! look-properties look-ref pointer-event-button pointer-event-clicks pointer-event? properties property semantics)
         (only-in "../rally/rally/editor.rkt" text-view-select! text-view?)
         (only-in "../rackmac-kernel/main.rkt" document-record-source) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "elsewhere.rkt" "files.rkt" "link-layer.rkt" "links.rkt" "on-paper.rkt" "shown-picture.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" as-rackmacs while-attached!))
(provide (contract-out
          [picture-in-text-type element-type?]
          [picture-in-text? (-> any/c boolean?)]
          ;; What it shows: 'waiting, a sentence that says why there is no picture, or its size in pixels.
          [picture-in-text-state (-> picture-in-text? (or/c 'waiting string? (cons/c exact-positive-integer? exact-positive-integer?)))]
          ;; Looks at the files of all that show, since another program may have changed one while the person was there. For the window's thread.
          [pictures-again! (-> void?)]
          ;; Whether a target can name a picture on this computer, by its spelling.
          [names-local-picture? (-> string? boolean?)]))

(define (names-local-picture? target)
  (and (not (string=? target "")) (not (regexp-match? #px"^(?!(?i:file):)[A-Za-z][A-Za-z0-9+.-]+:" target))))

(define most-high 640)         ; a tall picture leaves room for the text round it
(define most-wide 1600)        ; the widest pane that a large one is kept sharp for
(define most-bytes (* 100 1024 1024))

;; ---- reading ----------------------------------------------------------------------------------------

;; What was decoded last, the newest first, so that one that is scrolled back into view is there at once: (cons (list path date bytes) decoded).
(struct decoded (shown density))      ; a shown-picture, and how many of its pixels are one of the window's units (picture-density)
(define recent '())
(define most-recent 12)
(define (remembered stamp) (let ([found (assoc stamp recent)]) (and found (cdr found))))
(define (remember! stamp its) (set! recent (let ([all (cons (cons stamp its) (remf (lambda (r) (equal? (car r) stamp)) recent))]) (take all (min most-recent (length all))))))

;; done: is given (list decoded path) or a sentence, on the window's thread. Nothing on any disk is looked at on that thread.
(define read-for
  (kernels-own
   (lambda (target source done)
     (define place (link-place target source))
     (match place
       [(list 'path path _)
        (void (thread (lambda ()
                        (define got (elsewhere 'read-picture #:parallel? #f (lambda () (read-at path))))
                        (call-soon (lambda ()
                                     (match got
                                       [(cons stamp its) (remember! stamp its) (done (list its path))]
                                       [why (done why)]))))))]
       [(list 'refused why) (done why)]
       [_ (done "This is not a picture on this computer.")]))))
(define (read-at path)
  (unless (file-exists? path) (raise-user-error "The picture is not there."))
  (define bytes (file-size path))       ; 0 for a device, which has no end
  (when (zero? bytes) (raise-user-error "The file is empty."))
  (when (> bytes most-bytes) (raise-user-error "The file is too large to be shown here."))
  (define stamp (list path (file-or-directory-modify-seconds path) bytes))
  (cons stamp (or (remembered stamp)
                  (let ([its (call-with-input-file path (lambda (in) (read-bytes bytes in)))]) (decoded (no-larger (read-shown its)) (picture-density its))))))
;; Without the levels that are finer than anything it is drawn at.
(define (no-larger p)
  (define-values (wide high) (values (shown-picture-width p) (shown-picture-height p)))
  (define scale (min 1 (/ most-wide wide) (/ most-high high)))
  (define finest (max 0 (exact-floor (/ (log (/ 1 (* 2.0 scale))) (log 2)))))
  (define levels (vector->list (shown-picture-levels p)))
  (if (null? levels) p (shown-picture-with-levels p (list->vector (drop levels (min finest (sub1 (length levels))))))))

;; ---- the element ------------------------------------------------------------------------------------

;; In its data: state, what there is to show; extent, how large the picture is, which stays while it is out of view so that the text does not move; path.
(define (its el key [default #f]) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (picture-in-text-state el)
  (define s (its el 'state 'waiting))
  (if (shown-picture? s) (cons (shown-picture-width s) (shown-picture-height s)) s))

(define again (signal 0))
(define (pictures-again!) (void (signal-set! again (add1 (signal-peek again)))))

;; When it is laid out, which it is first and when it gets another target.
(define (follow! el)
  (define asked (its el 'asked))
  (when (and asked (its el 'source) (not (equal? (first asked) (property el 'target)))) (call-soon (lambda () (look! el))))
  (unless (its el 'followed?)
    (put! el 'followed? #t)
    (while-attached! el
      (lambda ()
        (define view (view-round el))
        (define source (signal-map (lambda (w) (let ([r (view-record w view)]) (and r (document-record-source r)))) workspace-signal))
        (put! el 'source source)
        (look! el)
        (define stops (for/list ([s (in-list (list source again))]) (signal-observe! s (lambda (_) (look! el)))))
        (lambda ()
          (for ([stop (in-list stops)]) (stop))
          (put! el 'source #f)
          (when (shown-picture? (its el 'state)) (put! el 'state 'waiting)))))))
(define (look! el)
  (define source (its el 'source))
  (when source
    (define asked (list (property el 'target) (signal-peek source)))
    (put! el 'asked asked)
    (define (ask done) (read-for (first asked) (second asked) done))
    (define (say got)
      (when (and (its el 'source) (eq? (its el 'asked) asked))
        (define before (its el 'state))
        (match got
          [(list (decoded shown density) path) #:when (and (eq? shown (its el 'state)) (equal? path (its el 'path))) (void)]
          [(list (decoded shown density) path)
           (put! el 'state shown)
           (put! el 'extent (cons (/ (shown-picture-width shown) density) (/ (shown-picture-height shown) density)))
           (put! el 'path path)]
          [why (put! el 'state why) (put! el 'extent #f) (put! el 'path #f)])
        (unless (eq? before (its el 'state)) (invalidate! el '(measure paint accessibility)))))
    (define p (current-paper))
    (cond [p (put! el 'unit 3/4)
             (define got (paper-answer p (cons 'picture asked) ask))
             (when got (say got))]
          [else (ask say)])))

;; Its own size where there is room, a pixel for each of the window's units, 96 to the inch, or two or three where the file says so; on paper there are 72 of them. While there is none its words are shown.
(define (natural el)
  (define extent (its el 'extent))
  (cond [extent (define k (min (its el 'unit 1) (/ most-high (cdr extent)))) (values (* k (car extent)) (* k (cdr extent)))]
        [else (define-values (w h) (text-size (words-of el) (look-ref (element-look el) 'font))) (values (+ w 16) (+ h 6))]))
(define (words-of el)
  (define words (property el 'words))
  (define name (if (string=? words "") (property el 'target) words))
  (if (string? (its el 'state)) (string-append "Picture not shown: " name) name))
(define (paint el g w h)
  (define s (its el 'state 'waiting))
  (cond
    [(shown-picture? s)
     (fill-rect! g "#ffffff" 0 0 w h)       ; what can be seen through is on white, in a dark window too
     (when (and (positive? w) (positive? h)) (draw-shown! g s 0 0 w h))]
    [(its el 'extent) (stroke-rounded-rect! g "#808080" 1 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)) 3)]
    [else
     (stroke-rounded-rect! g "#808080" 1 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)) 3)
     (draw-text! g w h (words-of el) (element-look el) #:align 'center)]))

;; A click puts the caret after the picture, and two open it in a tab.
(define (on-event el e)
  (and (pointer-event? e) (eq? (event-type e) 'click) (eq? (pointer-event-button e) 'left)
       (let ([text (findf text-view? (element-ancestors el))] [range (its el 'text-range)])   ; text-range: rally's, where the text has it
         (define path (its el 'path))
         (cond [(and path (= (pointer-event-clicks e) 2)) (void (open-file! path))]
               [(and text range) (text-view-select! text (cdr range) (cdr range))])
         #t)))

(define-element picture-in-text
  #:properties (append look-properties
                       (properties [target "" measure paint accessibility #:contract string?]
                                   [words "" measure paint accessibility #:contract string?]))
  #:intrinsic (lambda (el) (let-values ([(w h) (natural el)]) (size w h)))
  #:layout (lambda (el c)
             (follow! el)
             (define-values (w h) (natural el))
             (define wide (min w (constraints-max-w c)))
             (size wide (if (its el 'extent) (* h (/ wide w)) h)))
  #:paint paint
  #:hit (lambda (_el _x _y) #t)
  #:on-event (as-rackmacs on-event)
  #:semantics (lambda (el) (semantics #:role 'image #:name (words-of el) #:value (let ([s (its el 'state)]) (and (string? s) s)))))
