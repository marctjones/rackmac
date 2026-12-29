#lang rackmac/part
;; Slides in a pane: small ones down the left, the chosen one large, and its notes below it. Words are typed where they stand on the slide. Find opens a bar above.
(require racket/list racket/match racket/string rackmac/documents rackmac/elements rackmac/shell rackmac/slides "change.rkt" "edit.rkt" "shown.rkt" "talk.rkt" "view.rkt" "writer.rkt")
(provide slides-in-pane follow-link-in! starts-show! starter-of add-show-commands! add-search! look-commands only-pptx-commands make-finder finder-bar finder-show! finder-next! finder-previous!)

;; name: under which the slides are in what was computed from the document; a string says why there are none. to-read?: nothing of them can be changed. without: the
;; commands of main.rkt that this kind of file does not have.
(define (slides-in-pane p name #:to-read? [to-read? #f] #:without [without '()])
  (element-view "Slides" (lambda () (slides p name to-read? without))))

;; applies: whether there are slides to show. start: what starts a show where no pane does, given the command's context and 'first or 'here.
(define (add-show-commands! here #:applies [applies #f] #:start [start void])
  ;; A command runs on the kernel's loop, and what it does here on the window's thread, after it.
  (define (add! name title help from order chord)
    (define (run ctx)
      (define view (context-view ctx))
      (call-soon (lambda () (if (starter-of view) (start-show! view from) (start ctx from)))))
    (register! 'command name (if applies (make-command name run #:title title #:help help #:applies applies) (make-command name run #:title title #:help help)) #:scope here)
    (register! 'menu-item name (menu-item name 'view 6 order) #:scope here)
    (register! 'key-binding (key-chord chord) (invocation-template name '()) #:scope here))
  (add! 'start-slide-show "Start S&lide Show" "Shows the slides full screen from the first, with the notes on a second display where there is one." 'first 10 "Mod+Shift+Enter")
  (add! 'start-slide-show-here "Start Slide Show from &This Slide" "Shows the slides full screen from the one that shows now." 'here 20 "Mod+Enter"))

;; name: that of the kind. computed: under which its slides are among what was worked out.
(define (add-search! here name computed)
  (register! 'searched-places name
             (lambda (record look!)
               (define v (hash-ref (document-record-derived record) computed #f))
               (and (shown-slides? v)
                    (for ([i (in-range (shown-slides-count v))])
                      (look! (list (shown-slide-name v i) i) (format "Slide ~a" (add1 i)) (string-append (shown-slide-text v i) "\n" (shown-slide-notes v i))))
                    #t))
             #:scope here #:doc "The words and the notes of the slides."))

;; view -> what starts a slide show of what it shows, from the slide it is at or from the first; and what follows a link there. Only the window's thread uses them.
(define-values (starters followers) (values (hash) (hash)))
(define (follow-link-in! view target words) (let ([follow! (hash-ref followers view #f)]) (when follow! (follow! target words))))
(define (starter-of view) (hash-ref starters view #f))
(define (starts-show! view start)            ; gives what ends that
  (set! starters (hash-set starters view start))
  (lambda () (when (eq? (starter-of view) start) (set! starters (hash-remove starters view)))))
(define (start-show! view from) (let ([start (hash-ref starters view #f)]) (when start (start from))))

(define (slides p name to-read? without)
  ;; While the file is read again after a change, the slides of before stay.
  (define last-read #f)
  (define read
    (signal-map (lambda (all)
                  (define now (and all (hash-ref all name #f)))
                  (when now (set! last-read now))
                  last-read)
                (document-pane-derived p)))
  (define at (signal 0))           ; the place of the slide that shows, for when the pane is made again too
  ;; At first the one where the person was when the file was closed: by its name in the file, where it has one, since others may have come before it.
  (define went-back? #f)
  (define (go-back! v)
    (unless went-back?
      (set! went-back? #t)
      (match ((document-pane-place-left p))
        [(list (? string? name) (? exact-nonnegative-integer? i)) (signal-set! at (or (and (not (string=? name "")) (index-of-name v name)) i))]
        [_ (void)])))
  ;; The pane stays as long as there are slides, so that nobody loses the keyboard while typing.
  ;; After another copy of this part took its place the slides are those of the one before, until they were read again.
  (define state (signal-map (lambda (now) (cond [(string? now) now] [(not (shown-slides? now)) 'reading] [(zero? (shown-slides-count now)) 'empty] [else 'slides])) read))
  (signal-view #:grow 1 state
               (lambda (now)
                 (case now
                   [(reading) (said-instead "Reading the slides\u2026")]
                   [(empty) (if to-read?
                                (said-instead "This presentation has no slides.")
                                (column #:grow 1 #:padding 24 #:gap 12 (text "This presentation has no slides." #:wrap? #t #:live 'polite)
                                        (row (button "New Slide" #:action (lambda () ((document-pane-run! p) 'slide-new))))))]
                   [(slides) (go-back! (signal-peek read)) (slides-pane p read at to-read? without)]
                   [else (said-instead now)]))))
(define (said-instead words) (column #:grow 1 #:padding 24 (text words #:wrap? #t #:live 'polite)))

;; The commands of main.rkt that change how the chosen words look.
(define look-commands
  '(slide-bold slide-italic slide-underline slide-larger slide-smaller slide-text-size slide-text-color slide-align-left slide-align-center slide-align-right
    slide-bullets slide-numbering slide-list-in slide-list-out slide-link slide-remove-link))

(define add-commands '(slide-add-text slide-add-picture slide-add-shape slide-add-table))
(define thing-commands
  '(slide-to-front slide-to-back slide-forward slide-backward slide-remove-thing slide-row-above slide-row-below slide-column-left slide-column-right slide-delete-row slide-delete-column
    slide-fill-color slide-line-color slide-line-width))

;; What an OpenDocument presentation has no command for here.
(define only-pptx-commands
  '(slide-new-with-layout slide-replace-picture slide-add-shape slide-add-table slide-row-above slide-row-below slide-column-left slide-column-right slide-delete-row slide-delete-column
    slide-bullets slide-numbering slide-list-in slide-list-out slide-link slide-remove-link slide-fill-color slide-line-color slide-line-width))

;; What was copied last, in whichever pane, with the mark that is on the clipboard as long as nothing else was copied since.
(define own-form "org.rackmac.slide-thing")
(define last-copied #f)

(define thumb-width 144)
(define (slides-pane p read at to-read? without)
  (define shown (signal (signal-peek read)))         ; with a slide at least
  (define (now) (signal-peek shown))
  (define (count) (shown-slides-count (now)))
  (when (>= (signal-peek at) (count)) (signal-set! at (sub1 (count))))
  (define (go! i)
    (flush-all!)
    (signal-set! at (max 0 (min (sub1 (count)) i))))
  (define (go to) (go! (case to [(next) (add1 (signal-peek at))] [(previous) (sub1 (signal-peek at))] [(first) 0] [else (sub1 (count))])))
  ;; something that is said of the slide that shows
  (define (of-slide get) (computed (lambda () (let ([v (signal-ref shown)]) (get v (min (signal-ref at) (sub1 (shown-slides-count v))))))))
  (define (place v i) (format "Slide ~a of ~a" (add1 i) (shown-slides-count v)))
  ;; what is chosen on the slide, for who hears the window and does not see it. The slide itself is said by its name
  (define heard (signal ""))

  ;; ---- changes: the words of a shape, and the notes
  (define (commit! target old new above)
    (apply (document-pane-run! p) 'slide-words (car target) (if (cdr target) (string-join (map number->string (cdr target)) " ") "notes") old new (if above (list above) '())))
  (define shape-writer (make-writer commit!))
  (define notes-writer (make-writer commit!))
  (define (flush-all!) (let ([shape? (writer-flush! shape-writer)] [notes? (writer-flush! notes-writer)]) (and shape? notes?)))
  (define (name-now) (shown-slide-name (now) (signal-peek at)))
  ;; place: of what was clicked on the slide, or #f. Words are opened to type in; anything else gets a frame round it.
  (define (open-shape! place)
    (writer-flush! shape-writer)
    (forget-empty!)
    ;; the file may have others than the slides that were read from it last, when these were typed a moment ago
    (define words
      (and place (not (string=? (name-now) "")) (shown-slide-words (now) (signal-peek at) place)
           (or (slide-file-words (kind-value-data (signal-peek (document-pane-value p))) (name-now) place) (shown-slide-words (now) (signal-peek at) place))))
    (writer-open! shape-writer (and words (cons (name-now) place)) (or words ""))
    (slide-editor-show! editor (and words place))
    (signal-set! editing? (and words #t))
    (choose! place))
  ;; A question that a command asked is answered, and the keyboard is back: the person goes on in the words that they were in.
  (define left #f)             ; which shape was last typed in, and what was selected
  (define (go-on!)
    (define place (slide-view-chosen large))
    (cond [(and left place (equal? (car left) place) (shown-slide-words (now) (signal-peek at) place))
           => (lambda (words)
                (define range (cdr left))
                (open-shape! place)
                (when (<= (cdr range) (string-length words)) (slide-editor-select! editor range)))]
          [else (focus! large)]))
  ;; In a table Tab goes to the next cell.
  (define (next-cell! back?)
    (define to (shown-slide-next-cell (now) (signal-peek at) (slide-view-chosen large) back?))
    (and to (begin (unless (equal? to (slide-view-chosen large)) (open-shape! to)) #t)))
  ;; No longer types in the shape, which stays the chosen one.
  (define (close-shape!) (when (signal-peek editing?) (writer-flush! shape-writer) (forget-empty!) (writer-open! shape-writer #f "") (slide-editor-show! editor #f) (signal-set! editing? #f) (tell-chosen!)))
  ;; A text box that was just made, as a slide-selection, until it is closed. One in which nothing was typed is taken out again, since nobody would see it.
  (define made #f)
  (define to-type? #f)         ; whether what comes next is to be one
  (define (forget-empty!)
    (define its made)
    (set! made #f)
    (when (and its (string=? (signal-peek (writer-words shape-writer)) "")) ((document-pane-run! p) 'slide-remove-thing its)))
  (define ((adds name))
    (flush-all!)
    (close-shape!)
    (tell-chosen!)
    (set! to-type? (eq? name 'slide-add-text))
    (define outcome ((document-pane-run! p) name))
    (unless (memq outcome '(done running)) (set! to-type? #f))
    outcome)
  ;; What was just taken off the slide, until the file was read again. An Undo before that brings it back unseen: the next reading has it still.
  (define taken #f)
  (define ((on-thing name))
    (flush-all!)
    (close-shape!)
    (tell-chosen!)
    (define outcome ((document-pane-run! p) name (slide-selection (now) (signal-peek at) #:place (slide-view-chosen large))))
    (when (or (eq? name 'slide-remove-thing) (and (eq? name 'slide-cut) (memq outcome '(done running))))
      (set! taken (slide-view-chosen large))
      (choose! #f))
    outcome)
  ;; Copy and Cut are about what is chosen, with its words for other programs; with nothing chosen Copy takes the words on the slide.
  (define (copy!)
    (flush-all!)
    (define chosen (slide-selection (now) (signal-peek at) #:place (slide-view-chosen large)))
    (define words (or (slide-selection-words chosen) (if (slide-view-chosen large) "" (shown-slide-text (now) (signal-peek at)))))
    (define its (slide-copied (kind-value-data (signal-peek (document-pane-value p))) chosen))
    (cond [its
           (define mark (string->bytes/utf-8 (format "~a-~a" (current-inexact-milliseconds) (random 1000000000))))
           (set! last-copied (cons mark its))
           (set-clipboard! (if (string=? words "") (clip (as-own own-form mark)) (clip (as-own own-form mark) (as-text words))))]
          [else (set-clipboard-text! words)])
    (and its #t))
  (define (cut!) (when (copy!) ((on-thing 'slide-cut))))
  (define (paste! form value)
    (define what
      (cond [(not (equal? form own-form)) (and (not (equal? value "")) value)]
            [(and last-copied (equal? (car last-copied) value)) (cdr last-copied)]
            [else #f]))
    (when what
      (flush-all!)
      (close-shape!)
      (tell-chosen!)
      ((document-pane-run! p) 'slide-paste (name-now) (slide-pasted what))))
  (define (choose! place) (slide-view-choose! large place) (tell-chosen!))
  (define (choose-frame! place)
    (close-shape!)
    (choose! place)
    (signal-set! heard (if place (shown-slide-thing-said (now) (signal-peek at) place) "")))
  ;; What commands are about: the slide, what is chosen on it, and while its words are typed in, which of them.
  (define (tell-chosen!)
    (define place (slide-view-chosen large))
    (define typing? (signal-peek editing?))
    ((document-pane-chosen! p)
     (slide-selection (now) (signal-peek at) #:place place #:words (if typing? (signal-peek (writer-words shape-writer)) (and place (shown-slide-words (now) (signal-peek at) place)))
                      #:range (and typing? (slide-editor-range editor)))))
  (define (put-in-box! m box)
    (flush-all!)
    (unless (memq ((document-pane-run! p) 'slide-put-in-box (name-now) (slide-thing-moved m box)) '(done running)) (slide-view-choose! large (slide-view-chosen large))))
  (define (follow-link! target words)
    (define to (shown-slide-link-place (now) (signal-peek at) target))
    (cond [to (go! to)]
          [(and (string? target) (not (regexp-match? #px"^\\s*#" target))) ((document-pane-follow-link! p) target words)]
          [else (tell-person! "This link leads to a place in the presentation that Rackmac does not find.")]))
  (define editing? (signal #f))
  (define (open-notes!) (writer-open! notes-writer (cons (name-now) #f) (shown-slide-notes-words (now) (signal-peek at))))

  (define large
    (slide-view (now) #:index (signal-peek at) #:name (of-slide shown-slide-said) #:on-go go #:on-shape open-shape! #:on-choose (and (not to-read?) choose-frame!) #:on-box (and (not to-read?) put-in-box!)
                #:on-link follow-link! #:on-delete (if to-read? void (on-thing 'slide-remove-thing)) #:on-copy copy! #:on-cut cut!))
  ((document-pane-attach! p) large)
  (define editor
    (slide-editor large #:words (writer-words shape-writer) #:on-change (lambda (s above) (writer-typed! shape-writer s above))
                  #:on-selection (lambda () (when (signal-peek editing?) (tell-chosen!)))
                  #:on-tab next-cell! #:on-leave (lambda () (set! left (and (signal-peek editing?) (cons (slide-view-chosen large) (slide-editor-range editor)))) (close-shape!))
                  #:on-return (lambda () (go-on!))))

  (define (add!) (flush-all!) ((document-pane-run! p) 'slide-new (name-now)))
  (define (delete!) (flush-all!) ((document-pane-run! p) 'slide-delete (name-now)))
  (define thumb-height (/ thumb-width (shown-slide-ratio (now))))
  ;; a row goes by its place, and has the reading it was made for
  (define small
    (list-view #:source (signal-map (lambda (v)
                                      (list-source (for/list ([i (in-range (shown-slides-count v))]) (cons i v)) #:key car
                                                   #:label (lambda (r) (string-join (list (number->string (add1 (car r))) (shown-slide-title v (car r))) " "))))
                                    shown)
               #:name "Slides" #:grow 1 #:copy #f #:selected at #:activate-on 'click #:row-height (+ thumb-height 14)
               #:row (lambda (r _selected?)
                       (row #:gap 6 #:padding 7
                            (text (number->string (add1 (car r))) #:width 28 #:align 'end)
                            (slide-thumb (cdr r) #:index (car r) #:width thumb-width #:height thumb-height)))
               #:keys (if to-read? (hash) (hash 'delete delete! 'backspace delete! 'enter add!))
               #:drag-row (and (not to-read?) (lambda (r) (drag (drag-data #:value (cons 'slide (shown-slide-name (cdr r) (car r))) #:text (shown-slide-text (cdr r) (car r)))
                                            #:actions '(move) #:within-window? #t)))
               #:drop-row (and (not to-read?) (row-drop #:over (lambda (e _r place) (and (dragged e) (not (eq? place 'on)) 'move))
                                    #:on-drop (lambda (e _action r place) (when r (move-to! (dragged e) (+ (car r) (if (eq? place 'after) 1 0)))))))
               #:on-select (lambda (r) (go! (car r)))))
  (define (dragged e) (let ([v (drag-data-value (drop-event-data e))]) (and (pair? v) (eq? (car v) 'slide) (index-of-name (now) (cdr v)) (cdr v))))
  (define (move-to! name before)
    (define from (index-of-name (now) name))
    (define to (if (< from before) (sub1 before) before))
    (flush-all!)
    (unless (= from to) ((document-pane-run! p) 'slide-move-to name to)))

  ;; The show goes on when this pane is gone, as when the document was closed. The place is then another pane's, whose slides may be fewer.
  (define (follow! i) (when (eq? (hash-ref starters (document-pane-view p) #f) start) (go! i)))
  (define (start from)
    (flush-all!)
    (start-slide-show! (now) #:index (if (eq? from 'first) (first-shown (now)) (signal-peek at)) #:on-slide follow! #:on-link follow-link!))

  (define find (make-finder now (lambda () (signal-peek at)) go! large))
  (define remarks
    (of-slide (lambda (v i)
                (string-join (append (if (shown-slide-hidden? v i) '("This slide is hidden: a slide show leaves it out.") '()) (shown-slide-missing v i)) " "))))
  (define pane
    (split-pane #:grow 1 #:position (+ thumb-width 64) #:min 100 #:max 320
                small
                (column #:grow 1 #:align 'stretch
                        (finder-bar find)
                        (wrap-row #:padding 6 #:gap 6 #:align 'center
                             (button "Previous Slide" #:enabled? (signal-map positive? at) #:action (lambda () (go 'previous)))
                             (button "Next Slide" #:enabled? (of-slide (lambda (v i) (< (add1 i) (shown-slides-count v)))) #:action (lambda () (go 'next)))
                             (text (of-slide place) #:live 'polite)
                             (text "" #:name heard #:live 'polite)
                             (column #:visible? (not to-read?) (button "New Slide" #:action add!))
                             (button "Slide Show" #:action (lambda () (start 'here))))
                        (column #:visible? (signal-map (lambda (words) (not (string=? words ""))) remarks) #:padding 6 (text remarks #:wrap? #t #:foreground 'text-2))
                        editor
                        (column #:height 110 #:align 'stretch #:padding 6 #:gap 4
                                (text "Notes" #:foreground 'text-2)
                                (if to-read?
                                    (text-area (of-slide shown-slide-notes) #:name "Notes" #:grow 1 #:read-only? #t)
                                    (leaving (text-area (writer-words notes-writer) #:name "Notes" #:grow 1 #:on-change (lambda (s) (writer-typed! notes-writer s)))
                                             (lambda () (writer-flush! notes-writer)) #:on-enter (lambda () (choose-frame! #f)) #:grow 1))))))
  (define (tell! i)
    (close-shape!)
    (set! taken #f)
    (slide-view-show! large i)
    (list-view-scroll-to! small i)
    (open-notes!)
    (tell-chosen!))
  ;; The file was read again. The slide that shows stays the one, wherever it is now; one that has come, as a copy, or one that Undo brought back, is gone to.
  (define (read-again! v)
    (when (and (shown-slides? v) (positive? (shown-slides-count v)) (not (eq? v (now))))
      (define old (now))
      (define name (name-now))
      (define new-ones (for/list ([i (in-range (shown-slides-count v))] #:unless (index-of-name old (shown-slide-name v i))) i))
      (define to (cond [(= (length new-ones) 1) (car new-ones)] [else (or (index-of-name v name) (min (signal-peek at) (sub1 (shown-slides-count v))))]))
      (define-values (from was) (values (signal-peek at) (slide-view-chosen large)))
      (define same? (equal? (shown-slide-name v to) name))
      (shown-slides-changed! old v)
      ;; what is chosen may stand elsewhere among the others now, and what has come, or came back, is chosen
      (define come (and same? (shown-slide-come old from v to)))
      (define back (and same? (not was) (= (length (shown-slide-movables old from)) (length (shown-slide-movables v to))) taken))
      (set! taken #f)
      (define moved (and same? (shown-slide-place-now old from v to (or was back))))
      ;; without its row or column, the table
      (define chosen (or come (and moved (if (shown-slide-shape v to moved) moved (take moved 1)))))
      (define type? (and come to-type?))
      (when come (set! to-type? #f))
      (unless (equal? chosen was) (close-shape!) (slide-view-choose! large #f))
      (slide-view-show! large to v)
      ;; the same slide may have another number now
      (when same? (slide-view-choose! large chosen))
      (with-transaction (signal-set! shown v) (signal-set! at to))
      (cond
        [same?
         (writer-read! notes-writer (shown-slide-notes-words v to))
         (when (signal-peek editing?)
           (define words (shown-slide-words v to (cdr (writer-target shape-writer))))
           (cond [words (writer-read! shape-writer words) (slide-editor-relook! editor (cdr (writer-target shape-writer)))] [else (close-shape!)]))]
        [else (list-view-scroll-to! small to) (open-notes!)])
      (cond [type? (open-shape! come) (set! made (slide-selection v to #:place come))]
            [else (tell-chosen!)])))
  (while-attached! pane
    (lambda ()
      ;; what was typed is in the document first, and then these are about the letters that are selected now
      (define ((on-words name)) (flush-all!) (tell-chosen!) ((document-pane-run! p) name))
      ((document-pane-commands! p)
       (for/fold ([its (let ([finds (hasheq 'find-in-text (finder-show! find) 'find-next (finder-next! find) 'find-previous (finder-previous! find))])
                         (if to-read? finds (hash-set* finds 'finish-typing flush-all! 'copy copy! 'cut cut! 'paste paste! 'paste-forms (lambda () (list own-form 'text 'picture)))))])
                 ([name (in-list (if to-read? '() (filter (lambda (n) (not (memq n without))) (append look-commands add-commands thing-commands))))])
         (hash-set its name
                   (cond [(memq name add-commands) (adds name)] [(memq name thing-commands) (on-thing name)] [else (on-words name)]))))
      (tell! (signal-peek at))
      ;; place: the slide's name in the file, where it has one, and its number when it was found
      ((document-pane-goes! p)
       (lambda (place)
         (go! (or (and (not (string=? (car place) "")) (index-of-name (now) (car place))) (cadr place)))
         (focus! large)))
      (define name (document-pane-view p))
      (set! starters (hash-set starters name start))
      (set! followers (hash-set followers name follow-link!))
      (define stops (list (signal-observe! at (lambda (i) ((document-pane-keep-place! p) (list (name-now) i))))
                          (signal-observe! at (lambda (i) (unless (= i (slide-view-index large)) (tell! i)))) (signal-observe! read read-again!)))
      (lambda ()
        (flush-all!)
        (for ([stop (in-list stops)]) (stop))
        (when (eq? (hash-ref starters name #f) start) (set! starters (hash-remove starters name)) (set! followers (hash-remove followers name))))))
  pane)
(define (index-of-name v name) (for/first ([i (in-range (shown-slides-count v))] #:when (equal? (shown-slide-name v i) name)) i))
;; The first slide that is not hidden; with none, the first.
(define (first-shown shown) (or (for/first ([i (in-range (shown-slides-count shown))] #:unless (shown-slide-hidden? shown i)) i) 0))

;; ---- Find -------------------------------------------------------------------------------------------

(struct finder (bar show! next! previous!))

;; Goes from slide to slide that has the words, on it or in its notes, and marks them on the slide.
(define (make-finder reading now go! large)
  (define open? (signal #f))
  (define words (signal ""))
  (define case? (signal #f))
  (define said (signal ""))
  (define any? (signal-map (lambda (w) (not (string=? w ""))) words))
  (define (mark!) (slide-view-find! large (if (signal-peek open?) (signal-peek words) "") (signal-peek case?)))
  (define (look! from back?)
    (mark!)
    (cond
      [(signal-peek any?)
       (define found (shown-slides-search (reading) (signal-peek words) #:from (modulo from (shown-slides-count (reading))) #:case? (signal-peek case?) #:back? back?))
       (signal-set! said (if found (format "Slide ~a" (add1 found)) "No match"))
       (when found (go! found))]
      [else (signal-set! said "")]))
  (define (next!) (if (signal-peek any?) (look! (add1 (now)) #f) (show!)))
  (define (previous!) (if (signal-peek any?) (look! (sub1 (now)) #t) (show!)))
  (define field
    (text-field words #:name "Find" #:placeholder "Find" #:width 200
                #:on-edit (lambda (w) (signal-set! words w) (look! (now) #f)) #:on-enter (lambda (_) (next!))))
  (define (show!)
    (signal-set! open? #t)
    (mark!)
    (focus! field)
    (text-field-select-all! field))
  (define (hide!)
    (signal-set! open? #f)
    (mark!)
    (focus! large))
  (finder (column #:visible? open? #:padding 6 #:align 'stretch #:keys (hash 'escape hide!)
                  (wrap-row #:gap 6
                            field
                            (button "Previous" #:enabled? any? #:action previous!)
                            (button "Next" #:enabled? any? #:action next!)
                            (checkbox "Match case" #:checked? case? #:on-change (lambda (on?) (signal-set! case? on?) (look! (now) #f)))
                            (text said #:live 'polite)
                            (icon-button 'dismiss #:name "Close Find" #:action hide!)))
          show! next! previous!))
