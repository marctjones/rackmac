#lang rackmac/part
;; Words typed where they stand on the slide, and when the keyboard has left an element (docs/SLIDES.md).
(require racket/list rackmac/elements rackmac/editor rackmac/slides "shown.rkt" "view.rkt")
(provide slide-editor slide-editor-show! slide-editor-select! slide-editor-relook! slide-editor-range leaving)

;; ---- who has the keyboard ---------------------------------------------------------------------------

(define-element leaving-element
  #:properties (properties [on-leave void] [on-enter void] [on-tab #f])
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:layout (lambda (el c)
             (define inside (car (element-children el)))
             (define its (layout-child! inside c))
             (place-child! inside 0 0)
             its)
  #:on-event (lambda (el e)
               (when (eq? (event-type e) 'focus) (run-callback! el 'on-enter))
               (when (eq? (event-type e) 'blur) (call-soon (lambda () (unless (slide-keyboard-in? el) (run-callback! el 'on-leave)))))
               (and (eq? (event-type e) 'key-down) (eq? (key-event-key e) 'tab) (member (event-mods e) '(() (shift)))
                    (property el 'on-tab) ((property el 'on-tab) (pair? (event-mods e))) #t))
  #:role 'group)
(define (leaving inside on-leave #:on-enter [on-enter void] #:grow [grow 0]) (leaving-element inside #:grow grow #:on-leave on-leave #:on-enter on-enter))

;; ---- words on the slide -----------------------------------------------------------------------------

(define-values (least-w least-h) (values 160 44))
(define-element stage
  #:properties (properties [where #f measure]        ; of the slide, in its points: a list, or #f
                           [needs 0 measure])        ; how many pixels high the words are, about: on a small slide they are larger than its own
  #:intrinsic (lambda (_el) (size 60 60))
  #:layout (lambda (el c)
             (define-values (w h) (values (constraints-max-w c) (constraints-max-h c)))
             (define-values (large box) (apply values (element-children el)))
             (layout-child! large (tight w h))
             (place-child! large 0 0)
             (define its (property el 'where))
             (define-values (left top fit) (slide-view-fit large w h))
             (cond
               [(and its fit)
                (define box-w (min w (max least-w (* fit (third its)))))
                (define box-h (min h (max least-h (property el 'needs) (* fit (fourth its)))))
                (layout-child! box (tight box-w box-h))
                (place-child! box (max 0 (min (- w box-w) (+ left (* fit (first its))))) (max 0 (min (- h box-h) (+ top (* fit (second its))))))]
               [else (layout-child! box (tight 0 0)) (place-child! box 0 0)])
             (size w h))
  #:role 'group)

(define (slide-editor large #:words words #:hint [hint "Words on the slide"] #:on-change on-change #:on-selection [on-selection void] #:on-tab [on-tab (lambda (_back?) #f)] #:on-leave on-leave #:on-return [on-return void] #:grow [grow 1])
  (define shown? (signal #f))
  (define its-font (signal (font #:size 16)))
  ;; how the words look, as the slide was read last; what is typed since moves it along
  (define looks (signal '()))
  (define before "")
  (define (typed s)
    ;; this is told before the caret moves
    (define above (line-pushed-down before s (let-values ([(caret _to) (text-view-selection field)]) caret)))
    (signal-set! looks (looks-moved (signal-peek looks) before s))
    (set! before s)
    (make-room! s)
    (on-change s above))
  (define field (text-area words #:name hint #:font its-font #:on-change typed #:decorations (signal-map looks->source looks) #:on-selection (lambda (_from _to) (on-selection)) #:keys (hash 'escape on-leave) #:grow 1))
  (define holder (leaving-element field #:visible? shown? #:on-leave on-leave #:on-enter (lambda () (unless (signal-peek shown?) (call-soon on-return))) #:on-tab on-tab))
  (define el (stage large holder #:grow grow))
  (hash-set! (element-data el) 'field field)
  (define (make-room! s) (set-property! el 'needs (+ 16 (* 1.5 (font-size (signal-peek its-font)) (add1 (for/sum ([c (in-string s)]) (if (char=? c #\newline) 1 0)))))))
  ;; not while the words are others than on the slide that was read
  (define (relook! place)
    (define v (property large 'shown))
    (define i (property large 'index))
    (define its (and place (shown-slide-words v i place)))
    (when (and its (string=? its (signal-peek words)))
      (set! before its)
      ;; its box may have grown with the words
      (set-property! el 'where (shown-slide-shape-box v i place))
      (signal-set! looks (shown-slide-stretches v i place))))
  (hash-set! (element-data el) 'relook! relook!)
  (hash-set! (element-data el) 'show! (lambda (place)
                          ;; the slide gets the keyboard back, unless the person has gone elsewhere with it
                          (when (and (not place) (slide-keyboard-in? holder)) (focus! large))
                          (when place
                            (signal-set! its-font (font-of large el place))
                            (relook! place)
                            (make-room! (signal-peek words)))
                          (signal-set! shown? (and place #t))
                          (set-property! el 'where (and place (shown-slide-shape-box (property large 'shown) (property large 'index) place)))
                          (when place
                            (focus! field)
                            ;; not where the caret was when these same words were last open
                            (let ([end (string-length (signal-peek words))]) (text-view-select! field end end)))))
  el)
(define (slide-editor-range el)      ; selected backwards too, from the one that comes first
  (define-values (a b) (text-view-selection (hash-ref (element-data el) 'field)))
  (cons (min a b) (max a b)))
(define (slide-editor-select! el range) (text-view-select! (hash-ref (element-data el) 'field) (car range) (cdr range)))
;; The slide was read again: the words may look otherwise now.
(define (slide-editor-relook! el place)
  ((hash-ref (element-data el) 'relook!) place))
(define (looks->source looks)
  (define usual (if (pair? looks) (hash-ref (third (car looks)) 'size 18.0) 18.0))
  (define all
    (for/list ([l (in-list looks)])
      (define marks (third l))
      (list (first l) (second l)
            (text-style #:weight (and (hash-ref marks 'bold #f) 'bold) #:slant (and (hash-ref marks 'italic #f) 'italic) #:underline (and (hash-ref marks 'underline #f) 'line)
                        #:size (max 1/4 (min 4 (/ (hash-ref marks 'size usual) usual)))))))
  (lambda (_text from to) (for/list ([l (in-list all)] #:when (< (max from (first l)) (min to (second l)))) (style-range (max from (first l)) (min to (second l)) (third l)))))
;; Return at the start of a line with words, which puts an empty one above it: where that line begins now, or #f for any other change. The words alone do not say
;; whether it was that or Return at the end of the line before. caret: where it was before.
(define (line-pushed-down old new caret)
  (define (line-end? s i) (char=? (string-ref s i) #\newline))
  (and (= (string-length new) (add1 (string-length old))) (< caret (string-length old))
       (line-end? new caret) (not (line-end? old caret)) (or (zero? caret) (line-end? old (sub1 caret)))
       (string=? old (string-append (substring new 0 caret) (substring new (add1 caret))))
       (add1 caret)))
;; Where the two differ is one stretch. What was typed looks like the letter before it.
(define (looks-moved looks old new)
  (define-values (n m) (values (string-length old) (string-length new)))
  (define same (let on ([i 0]) (if (and (< i n) (< i m) (char=? (string-ref old i) (string-ref new i))) (on (add1 i)) i)))
  (define after (let on ([i 0]) (if (and (< i (- (min n m) same)) (char=? (string-ref old (- n i 1)) (string-ref new (- m i 1)))) (on (add1 i)) i)))
  (define-values (cut by) (values (- n after) (- m n)))
  (define (moved at end?) (cond [(or (< at same) (and (= at same) (not end?))) at] [(>= at cut) (+ at by)] [else (if end? (- m after) same)]))
  (for*/list ([l (in-list looks)] [from (in-value (if (and (= (first l) same) (> same 0) (= cut same)) (+ same by) (moved (first l) #f)))] [to (in-value (moved (second l) #t))] #:when (< from to))
    (list from to (third l))))
(define (slide-editor-show! el place)
  ((hash-ref (element-data el) 'show!) place))

;; About as large as the words on the slide are.
(define (font-of large el place)
  (define b (element-bounds el))
  (define-values (_left _top fit) (slide-view-fit large (rect-w b) (rect-h b)))
  (define points (shown-slide-font-size (property large 'shown) (property large 'index) place))
  (font #:size (max 11 (min 72 (* (or fit 1) points)))))
