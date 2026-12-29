#lang rackmac/part
;; The slides of a Markdown note in a pane, where they are changed as those of a file are (docs/SLIDES.md, "Changing a slide"): beside the note's text, or in its place, with small slides at the
;; left and the notes below.
;;
;; The slide is another view of the text. Each letter that is typed on it is in the note at once, and what is chosen on it is chosen in the note: so the commands of a note, such as Bold,
;; are about the words on the slide, and Undo has one order for both. The slides are made again from the text a moment later. Until then they are of the text of before, and what is
;; found on them is not looked up in the text of now.
(require racket/list racket/string rackmac/elements rackmac/shell rackmac/slides rackmac/text "edit.rkt" "note-changes.rkt" "shown.rkt" "show.rkt" "talk.rkt" "view.rkt" "writer.rkt")
(provide slides-of-note)

;; made: under which the slides are in what was worked out of the note.
(define (slides-of-note p caret go! alone? made)
  ;; while they are made again the ones of before stay
  (define last-read #f)
  (define read
    (signal-map (lambda (all)
                  (define now (and all (hash-ref all made #f)))
                  (when now (set! last-read now))
                  last-read)
                (document-pane-derived p)))
  (define state (signal-map (lambda (now) (cond [(string? now) now] [(not now) 'none] [(zero? (shown-slides-count now)) 'none] [else 'slides])) read))
  (signal-view #:grow 1 state
               (lambda (now)
                 (case now
                   [(slides) (slides-pane p read caret go! alone?)]
                   [(none) (column #:grow 1 #:padding 24 #:gap 12
                                   (text "This note has no slides yet. Each heading, and each line with --- between empty ones, begins one." #:wrap? #t #:live 'polite)
                                   (row #:gap 6 (button "New Slide" #:action (lambda () ((document-pane-run! p) 'note-slide-new)))))]
                   [else (column #:grow 1 #:padding 24 (text now #:wrap? #t #:live 'polite))]))))

(define thumb-width 144)
(define (slides-pane p read caret go! alone?)
  (define shown (signal (signal-peek read)))
  (define (now) (signal-peek shown))
  (define (count) (shown-slides-count (now)))
  (define (text-now) (let ([d (signal-peek (document-pane-value p))]) (if d (rope->string (document-text d)) "")))
  ;; whether the slides are those of the text as it is
  (define (current?) (string=? (shown-slides-text (now)) (text-now)))
  (define at (signal (min (shown-slide-at (now) (signal-peek caret)) (sub1 (count)))))
  (define (run! name . arguments) (apply (document-pane-run! p) name arguments))
  (define (done? outcome) (and (memq outcome '(done running)) #t))

  ;; ---- which slide
  ;; To go to a slide moves the caret there, and the slide that shows is the one whose text the caret is in.
  (define (go-to! i)
    (close-shape!)
    (go! (shown-slide-from (now) (max 0 (min (sub1 (count)) i)))))
  (define (go to) (go-to! (case to [(next) (add1 (signal-peek at))] [(previous) (sub1 (signal-peek at))] [(first) 0] [else (sub1 (count))])))
  (define (of-slide get) (computed (lambda () (let ([v (signal-ref shown)]) (get v (min (signal-ref at) (sub1 (shown-slides-count v))))))))
  (define (place v i) (format "Slide ~a of ~a" (add1 i) (shown-slides-count v)))
  (define heard (signal ""))      ; what is chosen on the slide, for who hears the window
  (define (follow-link! target words)
    (define to (shown-slide-link-place (now) (signal-peek at) target))
    (cond [to (go-to! to)] [(string? target) ((document-pane-follow-link! p) target words)]))

  ;; ---- words on the slide
  ;; source: what the shape is made of that is typed in, or #f, and base: its words as the note has them. words: as the field has them, which can be others only while the note could not have
  ;; them, as a paragraph from which all was deleted to type something else.
  (define words (signal ""))
  (define editing? (signal #f))
  (define-values (source base) (values #f ""))
  (define (index-now) (signal-peek at))
  (define (blank? s) (string=? (string-trim s) ""))
  (define (put-in-note! s)
    (define outcome (run! 'note-slide-words (index-now) source base s))
    (when (done? outcome) (set! base s))
    (done? outcome))
  (define (one-line?) (or (eq? (first source) 'cell) (shown-slide-title? (now) (index-now) (slide-view-chosen large))))
  (define (typed! s _above)
    (signal-set! words s)
    (cond
      [(or (not source) (string=? s base)) (void)]
      ;; Return in a title or a cell is done with it
      [(and (one-line?) (string=? (string-replace s "\n" "" #:all? #f) base)) (signal-set! words base) (call-soon (lambda () (unless (next-shape! #f) (close-shape!))))]
      [(blank? s) (void)]
      [(not (put-in-note! s)) (signal-set! words base)]
      [else (tell-chosen!)]))
  (define (finish-typing!) (or (not source) (string=? (signal-peek words) base) (put-in-note! (signal-peek words))))
  (define (words-at place) (and place (shown-slide-source (now) (index-now) place) (shown-slide-words (now) (index-now) place)))
  ;; place: of what was clicked, or #f. Words are opened to type in; anything else gets a frame round it.
  (define (open-shape! place)
    (define was (and place (shown-slide-source (now) (index-now) place)))
    (finish-typing!)
    ;; a change that was just made may not be on the slides yet
    (define its (words-at place))
    (set! source (and its was))
    (set! base (or its ""))
    (signal-set! words base)
    (slide-view-choose! large place)
    (signal-set! editing? (and its #t))
    (slide-editor-show! editor (and its place))
    (tell-chosen!))
  (define (close-shape!)
    (when source
      (finish-typing!)
      (set! source #f)
      (signal-set! editing? #f)
      (slide-editor-show! editor #f)))
  (define (choose! place)
    (close-shape!)
    (slide-view-choose! large place)
    (signal-set! heard (if place (shown-slide-thing-said (now) (index-now) place) ""))
    (tell-chosen!))
  ;; What is chosen here is chosen in the note, once it has what was typed.
  (define telling? #f)
  (define (tell-chosen!)
    (unless telling?
      (set! telling? #t)
      (call-soon (lambda ()
                   (set! telling? #f)
                   (tell-now!)))))
  (define (tell-now!)
    (define place (slide-view-chosen large))
    (define its-source (or source (and place (current?) (shown-slide-source (now) (index-now) place))))
    (when (and its-source (or (not source) (string=? base (signal-peek words))))
      (define range (if source (slide-editor-range editor) '(0 . 0)))
      (define its (deck-place (text-now) (index-now) its-source (and source base) (car range) (cdr range)))
      (when its (go! (car its) (cdr its)))))
  ;; In a table Tab goes to the next cell, and elsewhere to what comes next on the slide that has words.
  (define (next-shape! back?)
    (define chosen (slide-view-chosen large))
    (define cell (shown-slide-next-cell (now) (index-now) chosen back?))
    (define all (shown-slide-choosable (now) (index-now)))
    (define left (and chosen (member (take chosen 1) (if back? (reverse all) all))))
    (define to (cond [(and cell (not (equal? cell chosen))) cell] [left (findf words-at (rest left))] [else #f]))
    (and to (begin (open-shape! to) #t)))

  ;; ---- what the buttons and the menu do
  ;; opens: what is typed in once the slides were made again, 'title or 'words, where the keyboard is on the slide.
  (define opens #f)
  (define ((changes name #:opens [then #f]) . arguments)
    (define here? (or alone? (slide-keyboard-in? pane)))
    (close-shape!)
    (tell-now!)
    (define outcome (apply run! name arguments))
    (set! opens (and (done? outcome) here? then))
    outcome)
  (define new-slide! (changes 'note-slide-new #:opens 'title))
  (define add-text! (changes 'note-slide-add-text #:opens 'words))
  (define (remove-chosen!)
    (define chosen (slide-view-chosen large))
    (define its (and chosen (shown-slide-source (now) (index-now) chosen)))
    (cond [(not its) (void)]
          [(not (current?)) (void)]
          [else (define said (or (shown-slide-words (now) (index-now) chosen) ""))
                (slide-view-choose! large #f)
                (run! 'note-slide-remove (index-now) its said)]))
  ;; A drag. A note has no places on a slide, but a picture can have one half of it, and any width.
  (define (put-picture! m box)
    (define-values (was wide) (values (movable-box-list m) (shown-slides-width (now))))
    (tell-now!)
    (define middle (/ (+ (first box) (/ (third box) 2)) wide))
    (define side? (let ([f (deck-facts-at (text-now) (signal-peek caret))]) (and f (memq (deck-facts-picture f) '(left right)))))
    (define outcome
      (cond
        [(> (abs (- (third box) (third was))) 1) (run! 'note-slide-picture-width (max 1 (inexact->exact (round (* 4/3 (third box))))))]
        [(< middle 1/4) (run! 'note-slide-put-picture 'left)]
        [(> middle 3/4) (run! 'note-slide-put-picture 'right)]
        [side? (run! 'note-slide-put-picture 'in-text)]
        [else (tell-person! #:level 'info "A picture stands below the words, since Markdown has no places on a slide. Drag it to the left or the right edge to give it that half.") #f]))
    (unless (done? outcome) (slide-view-choose! large (slide-view-chosen large))))

  (define large
    (slide-view (now) #:index (signal-peek at) #:name (of-slide shown-slide-said) #:on-go go #:on-link follow-link!
                #:on-shape open-shape! #:on-choose choose! #:on-box put-picture! #:on-delete remove-chosen!))
  ((document-pane-attach! p) large)
  (define left #f)             ; which shape was typed in last, and what was selected
  (define editor
    (slide-editor large #:words words #:on-change typed! #:on-selection (lambda () (when source (tell-chosen!))) #:on-tab next-shape!
                  #:on-leave (lambda () (set! left (and source (cons (slide-view-chosen large) (slide-editor-range editor)))) (close-shape!))
                  ;; a question that a command asked is answered: the person goes on where they were
                  #:on-return (lambda ()
                                (cond [(and left (equal? (car left) (slide-view-chosen large)) (words-at (car left)))
                                       => (lambda (its)
                                            (define range (cdr left))
                                            (open-shape! (car left))
                                            (when (<= (cdr range) (string-length its)) (slide-editor-select! editor range)))]
                                      [else (focus! large)]))))

  (define facts (computed (lambda () (deck-facts-at (shown-slides-text (signal-ref shown)) (shown-slide-from (signal-ref shown) (min (signal-ref at) (sub1 (shown-slides-count (signal-ref shown)))))))))
  (define (layouts-of f) (if f (deck-facts-layouts f) '()))
  (define layout-choice
    (signal-view (computed (lambda () (let ([f (signal-ref facts)]) (cons (layouts-of f) (and f (index-of (layouts-of f) (deck-facts-layout f)))))) #:equal? equal?)
                 (lambda (its)
                   (if (null? (car its))
                       (row)
                       (choice #:name "Layout of this slide" #:selection (or (cdr its) 0)
                              #:on-change (lambda (i) (void ((changes 'note-slide-lay-out) (list-ref (car its) i)))) (map layout-title (car its)))))))
  (define remarks (of-slide (lambda (v i) (string-join (shown-slide-missing v i) " "))))
  (define (start from)
    (start-slide-show! (now) #:index (if (eq? from 'first) 0 (signal-peek at)) #:on-slide (lambda (i) (when (eq? (starter-of (document-pane-view p)) start) (go-to! i))) #:on-link follow-link!))
  (define buttons
    (wrap-row #:padding 6 #:gap 6 #:align 'center
              (icon-button 'chevron-left #:name "Previous Slide" #:enabled? (signal-map positive? at) #:action (lambda () (go 'previous)))
              (text (of-slide place) #:live 'polite)
              (text "" #:name heard #:live 'polite)
              (icon-button 'chevron-right #:name "Next Slide" #:enabled? (of-slide (lambda (v i) (< (add1 i) (shown-slides-count v)))) #:action (lambda () (go 'next)))
              (button "New Slide" #:action (lambda () (void (new-slide!))))
              layout-choice
              (button "Text" #:name "Add Text" #:action (lambda () (void (add-text!))))
              (button "Picture\u2026" #:name "Add Picture" #:action (lambda () (void ((changes 'note-slide-add-picture)))))
              (button "Slide Show" #:action (lambda () (start 'here)))
              (button (if alone? "Show Text" "Hide Text") #:action (lambda () (close-shape!) (run! 'only-note-slides)))))
  (define middle
    (list buttons
          (column #:visible? (signal-map (lambda (words) (not (string=? words ""))) remarks) #:padding 6 (text remarks #:wrap? #t #:foreground 'text-2))
          editor))

  ;; ---- without the text: the small slides, the notes and Find
  (define notes-writer (make-writer (lambda (i old new _above) (run! 'note-slide-notes i old new))))
  (define (open-notes!) (writer-open! notes-writer (index-now) (shown-slide-notes-words (now) (index-now))))
  (define find (and alone? (make-finder now index-now go-to! large)))
  (define small
    (and alone?
         (let ([thumb-height (/ thumb-width (shown-slide-ratio (now)))])
           (list-view #:source (signal-map (lambda (v)
                                             (list-source (for/list ([i (in-range (shown-slides-count v))]) (cons i v)) #:key car
                                                          #:label (lambda (r) (string-join (list (number->string (add1 (car r))) (shown-slide-title v (car r))) " "))))
                                           shown)
                      #:name "Slides" #:grow 1 #:copy #f #:selected at #:activate-on 'click #:row-height (+ thumb-height 14)
                      #:row (lambda (r _selected?)
                              (row #:gap 6 #:padding 7 (text (number->string (add1 (car r))) #:width 28 #:align 'end)
                                   (slide-thumb (cdr r) #:index (car r) #:width thumb-width #:height thumb-height)))
                      #:keys (let ([delete! (lambda () (void ((changes 'note-slide-delete))))]) (hash 'delete delete! 'backspace delete! 'enter (lambda () (void (new-slide!)))))
                      #:drag-row (lambda (r) (drag (drag-data #:value (cons 'note-slide (car r)) #:text (shown-slide-text (cdr r) (car r))) #:actions '(move) #:within-window? #t))
                      #:drop-row (row-drop #:over (lambda (e _r place) (and (dragged e) (not (eq? place 'on)) 'move))
                                           #:on-drop (lambda (e _action r place)
                                                       (define from (dragged e))
                                                       (define before (and r (+ (car r) (if (eq? place 'after) 1 0))))
                                                       (define to (and from before (if (< from before) (sub1 before) before)))
                                                       (when (and to (not (= from to)) (current?)) ((changes 'note-slide-move-to) from to))))
                      #:on-select (lambda (r) (go-to! (car r)))))))
  (define (dragged e) (let ([v (drag-data-value (drop-event-data e))]) (and (pair? v) (eq? (car v) 'note-slide) (cdr v))))
  (define pane
    (if alone?
        (split-pane #:grow 1 #:position (+ thumb-width 64) #:min 100 #:max 320
                    small
                    (column #:grow 1 #:align 'stretch
                            (finder-bar find) (first middle) (second middle) (third middle)
                            (column #:height 110 #:align 'stretch #:padding 6 #:gap 4
                                    (text "Notes" #:foreground 'text-2)
                                    (leaving (text-area (writer-words notes-writer) #:name "Notes" #:grow 1 #:on-change (lambda (s) (writer-typed! notes-writer s)))
                                             (lambda () (writer-flush! notes-writer)) #:on-enter (lambda () (choose! #f)) #:grow 1))))
        (apply column #:grow 1 #:align 'stretch middle)))

  ;; ---- the text has changed, or the caret is elsewhere
  (define (follow-caret!)
    (when (current?)
      (define to (min (shown-slide-at (now) (signal-peek caret)) (sub1 (count))))
      (unless (= to (signal-peek at))
        (writer-flush! notes-writer)
        (close-shape!)
        (slide-view-choose! large #f)
        (signal-set! at to)
        (show!))))
  (define (show!)
    (slide-view-show! large (index-now) (now))
    (when alone?
      (list-view-scroll-to! small (index-now))
      (open-notes!)))
  (define (same-words? a b) (let ([lines (lambda (s) (filter (lambda (l) (not (string=? l ""))) (map string-trim (string-split s "\n"))))]) (equal? (lines a) (lines b))))
  (define (read-again! v)
    (when (and (shown-slides? v) (positive? (shown-slides-count v)) (not (eq? v (now))))
      (define old (now))
      (define was (slide-view-chosen large))
      (define its-source (or source (and was (shown-slide-source old (index-now) was))))
      (define before (index-now))
      (shown-slides-changed! old v)
      (define its-text (shown-slides-text v))
      (define to (min (if (string=? its-text (text-now)) (shown-slide-at v (signal-peek caret)) before) (sub1 (shown-slides-count v))))
      (define place (and (= to before) its-source (shown-slide-place-of v to its-source)))
      (unless place (close-shape!))
      (slide-view-show! large to v)
      (with-transaction (signal-set! shown v) (signal-set! at to))
      ;; what is typed in or chosen may stand elsewhere among the others now
      (slide-view-choose! large place)
      (when (and source place (current?))
        (define its (or (shown-slide-words v to place) ""))
        (unless (same-words? its base)          ; as after Undo
          (define typing? (not (string=? base (signal-peek words))))
          (set! base its)
          (unless typing? (signal-set! words its)))
        (slide-editor-relook! editor place))
      (when alone?
        (cond [(= to before) (writer-read! notes-writer (shown-slide-notes-words v to))]
              [else (list-view-scroll-to! small to) (open-notes!)]))
      (when (and opens (current?))
        (define then opens)
        (set! opens #f)
        (define all (filter words-at (shown-slide-choosable v to)))
        (define open (cond [(null? all) #f] [(eq? then 'title) (first all)] [else (last all)]))
        (when open
          (open-shape! open)
          ;; a word that stands there only to be typed over
          (when (and (eq? then 'words) (string=? base "Subtitle")) (slide-editor-select! editor (cons 0 (string-length base))))))))
  (while-attached! pane
    (lambda ()
      (define forget! (starts-show! (document-pane-view p) start))
      (define (finish!) (let ([shape? (finish-typing!)] [notes? (writer-flush! notes-writer)]) (and shape? notes?)))
      ((document-pane-commands! p)
       (let ([its (hasheq 'finish-typing finish! 'note-slide-new new-slide! 'note-slide-add-text add-text!)])
         (if alone? (hash-set* its 'find-in-text (finder-show! find) 'find-next (finder-next! find) 'find-previous (finder-previous! find)) its)))
      (define stops (list (signal-observe! read read-again!) (signal-observe! caret (lambda (_) (follow-caret!)))))
      (show!)
      (call-soon (lambda () (run! 'note-slides-shown #t)))
      (lambda ()
        (for ([stop (in-list stops)]) (stop))
        (finish!)
        (forget!)
        (call-soon (lambda () (run! 'note-slides-shown #f))))))
  pane)
