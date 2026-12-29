#lang rackmac/part
;; Slides that are written as a Markdown note (docs/SLIDES.md, "Slides from Markdown"): the ones beside its text, the slide show, and the PowerPoint file. The note stays a text, and all
;; changes are made there.
(require racket/list racket/string rackmac/documents rackmac/elements rackmac/shell rackmac/slides rackmac/text "show.rkt" "shown.rkt" "talk.rkt" "view.rkt")
(provide add-note-slides!)

(define here (in-kind 'markdown))
(define made 'note-slides)              ; its name among what is worked out of a document
(define hidden 'without-slides)         ; the mode in which they are not beside the text

(define (add-note-slides!)
  (register! 'derived made (derived (lambda (record) (let ([its (note-slides record)]) (and its (read->shown its)))) 120 #:of 'record #:paper? #f) #:scope here
             #:doc "The slides that a note makes, or nothing for a note that is no deck.")
  (register! 'mode hidden (mode-spec hidden "Without Slides" "Shows a note that makes slides without them." '(markdown)))
  (register! 'text-beside 'markdown (beside-view made hidden (lambda (p caret go!) (element-view "Slides of this note" (lambda () (slides-beside p caret go!))))) #:scope here
             #:doc "Shows the slides that a note makes beside its text.")
  (register! 'paper-slides 'markdown (lambda (record) (shown-slides-as-read (hash-ref (document-record-derived record) made #f))) #:scope here #:doc "The slides that a note makes.")
  (add-show-commands! here #:applies has-slides? #:start start-from-note!)
  (define (add! name title help run applies menu group order #:arguments [arguments '()])
    (register! 'command name (make-command name run #:title title #:help help #:applies applies #:repeatable? #f #:arguments arguments) #:scope here)
    (when menu (register! 'menu-item name (menu-item name menu group order) #:scope here)))
  (add! 'show-note-slides "Show Slides &Beside" "Shows the slides that this note makes beside its text, or hides them."
        (lambda (ctx) (void (run-named-command 'switch-mode ctx hidden))) has-slides? 'view 6 30)
  (add! 'note-to-slides "Make Slides of This &Note" "Has the note show as slides, a new one at each heading. It stays a note: one line at its top says that it is slides."
        make-deck! (lambda (ctx) (and (context-view ctx) (context-value ctx) (not (has-slides? ctx)) (not (read-only-here? ctx)))) 'view 6 40)
  (add! 'export-as-powerpoint "Export Slides as Power&Point\u2026" "Saves the slides that this note makes as a .pptx file, for PowerPoint, Keynote, Google Slides or LibreOffice. The note stays as it is."
        (lambda (ctx) (run-named-command 'choose-new-file ctx (string-append (or (document-name-now ctx) "Slides") ".pptx") "Export Slides as PowerPoint" "PowerPoint file" 'write-powerpoint-file))
        has-slides? 'file 40 14)
  (add! 'write-powerpoint-file "Write a PowerPoint File" "Makes the file that was chosen." write-powerpoint has-slides? #f #f #f #:arguments (list (make-argument 'file file-to-write-type))))

(define (slides-in ctx) (let ([its (and (context-view ctx) (context-derived ctx made))]) (and (shown-slides? its) (positive? (shown-slides-count its)) its)))
(define (has-slides? ctx) (and (slides-in ctx) #t))
(define (document-name-now ctx) (note-title ctx))

;; ---- the commands -----------------------------------------------------------------------------------

;; With the slides hidden there is no pane that starts it.
(define (start-from-note! ctx from)
  (define v (slides-in ctx))
  (define at (shown-slide-at v (first (or (context-selection ctx) '(0 0)))))
  (call-soon (lambda () (start-slide-show! v #:index (if (eq? from 'first) 0 at)))))

(define (make-deck! ctx)
  (define edit (deck-edit (rope->string (document-text (context-value ctx)))))
  (when edit
    (define number (context-document ctx))
    (define now (call-service 'documents 'read number))
    (unless (and (same-value? (snapshot-value now) (context-value ctx))
                 (call-service 'documents 'commit-one number (snapshot-version now) (text-change (snapshot-value now) (list edit)) (hasheq 'label "Make Slides")))
      (error "The note has changed since. Try it again.")))
  (void))

(define (write-powerpoint ctx file)
  (define file-of (note-slides-file ctx))
  (define name (last (regexp-split #rx"[/\\\\]" (cadr (grant-request file)))))
  (define (failed e) (log-warning (exn-message e)) (tell-person! (format "The PowerPoint file was not written. ~a" (exn-message e))))
  (void (start-work
         (lambda ()
           (with-handlers ([exn:fail? failed])
             (define its (file-of))
             (cond [(string? its) (tell-person! its)]
                   [else
                    (file-write! file (car its))
                    (tell-person! #:level 'info (string-append (format "\u201C~a\u201D is written." name)
                                                               (if (null? (cdr its)) "" (string-append " Not in it as the note has it: " (string-join (cdr its) " ")))))]))))))

;; ---- beside the text --------------------------------------------------------------------------------

;; The slide that shows is the one whose text the caret is in, and to go to another one moves the caret there.
(define (slides-beside p caret go!)
  (define first-read (hash-ref (signal-peek (document-pane-derived p)) made #f))
  (define last-read first-read)
  ;; while they are made again the ones of before stay
  (define read
    (signal-map (lambda (all)
                  (define now (and all (hash-ref all made #f)))
                  (when now (set! last-read now))
                  last-read)
                (document-pane-derived p)))
  (define state (signal-map (lambda (now) (cond [(string? now) now] [(zero? (shown-slides-count now)) "This note has no slides yet. Each heading, and each line with --- between empty ones, begins one."] [else 'slides])) read))
  (signal-view #:grow 1 state (lambda (now) (if (eq? now 'slides) (the-slides p read caret go!) (column #:grow 1 #:padding 24 (text now #:wrap? #t #:live 'polite))))))

(define (the-slides p read caret go!)
  (define shown (signal (signal-peek read)))
  (define (now) (signal-peek shown))
  (define at (computed (lambda () (shown-slide-at (signal-ref shown) (signal-ref caret)))))
  (define (count) (shown-slides-count (now)))
  (define (go-to! i) (go! (shown-slide-from (now) (max 0 (min (sub1 (count)) i)))))
  (define (go to) (go-to! (case to [(next) (add1 (signal-peek at))] [(previous) (sub1 (signal-peek at))] [(first) 0] [else (sub1 (count))])))
  (define (of-slide get) (computed (lambda () (let ([v (signal-ref shown)]) (get v (min (signal-ref at) (sub1 (shown-slides-count v))))))))
  (define (place v i) (format "Slide ~a of ~a" (add1 i) (shown-slides-count v)))
  (define (follow-link! target words)
    (define to (shown-slide-link-place (now) (signal-peek at) target))
    (cond [to (go-to! to)] [(string? target) ((document-pane-follow-link! p) target words)]))
  (define large
    (slide-view (now) #:index (min (signal-peek at) (sub1 (count))) #:name (of-slide (lambda (v i) (string-append (place v i) ". " (shown-slide-text v i)))) #:on-go go #:on-link follow-link!))
  ((document-pane-attach! p) large)
  (define remarks (of-slide (lambda (v i) (string-join (shown-slide-missing v i) " "))))
  (define (start from)
    (start-slide-show! (now) #:index (if (eq? from 'first) 0 (signal-peek at)) #:on-slide (lambda (i) (when (eq? (starter-of view) start) (go-to! i))) #:on-link follow-link!))
  (define view (document-pane-view p))
  (define pane
    (column #:grow 1 #:align 'stretch
            (row #:padding 6 #:gap 6 #:align 'center
                 (button "Previous Slide" #:enabled? (signal-map positive? at) #:action (lambda () (go 'previous)))
                 (button "Next Slide" #:enabled? (of-slide (lambda (v i) (< (add1 i) (shown-slides-count v)))) #:action (lambda () (go 'next)))
                 (text (of-slide place))
                 (button "Slide Show" #:action (lambda () (start 'here))))
            (column #:visible? (signal-map (lambda (words) (not (string=? words ""))) remarks) #:padding 6 (text remarks #:wrap? #t #:foreground 'text-2))
            large))
  (define (show!) (slide-view-show! large (min (signal-peek at) (sub1 (count))) (now)))
  (while-attached! pane
    (lambda ()
      (define forget! (starts-show! view start))
      (define stops
        (list (signal-observe! read (lambda (v)
                                      (when (and (shown-slides? v) (positive? (shown-slides-count v)) (not (eq? v (now))))
                                        (shown-slides-changed! (now) v)
                                        (signal-set! shown v)
                                        (show!))))
              (signal-observe! at (lambda (_i) (show!)))))
      (show!)
      (lambda () (for ([stop (in-list stops)]) (stop)) (forget!))))
  pane)
