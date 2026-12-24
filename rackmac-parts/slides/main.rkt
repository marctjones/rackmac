#lang rackmac/part
;; PowerPoint files (docs/SLIDES.md): shown, given as a talk, and changed in their words, their notes and the order of their slides.
(require racket/string rackmac/documents rackmac/elements rackmac/shell rackmac/slides "show.rkt")
(provide start)

(define here (in-kind 'powerpoint))
(define (start _grants)
  (register! 'document-kind 'powerpoint
             (make-document-kind 'powerpoint #:files '("*.pptx" "*.pptm" "*.ppsx" "*.ppsm" "*.potx" "*.potm") #:doc "A PowerPoint presentation: slides."
                                 #:keeps-file? #t #:round-trip 'lossy
                                 #:empty (empty-slide-file)
                                 #:present (lambda (p) (let ([n (slide-file-count p)]) (format "~a slide~a" n (if (= n 1) "" "s"))))
                                 #:apply slide-file-apply
                                 #:decode bytes->slide-file
                                 #:encode (lambda (p _file) (slide-file->bytes p))))
  (register! 'derived 'powerpoint-slides (derived (lambda (value) (read-shown-slides (kind-value-data value))) 0) #:scope here #:doc "The slides of a PowerPoint file.")
  (register! 'document-view 'powerpoint (lambda (p) (slides-in-pane p 'powerpoint-slides)) #:scope here #:doc "Shows a PowerPoint file as slides.")
  (add-show! 'start-slide-show "Start S&lide Show" "Shows the slides full screen from the first, with the notes on a second display where there is one." 'first 10 "Mod+Shift+Enter")
  (add-show! 'start-slide-show-here "Start Slide Show from &This Slide" "Shows the slides full screen from the one that shows now." 'here 20 "Mod+Enter")
  (add-changes!))

;; A command runs on the kernel's loop, and what it does here on the window's thread, after it.
(define (add-show! name title help from order chord)
  (define (run ctx)
    (define view (context-view ctx))
    (call-soon (lambda () (start-show! view from))))
  (register! 'command name (make-command name run #:title title #:help help) #:scope here)
  (register! 'menu-item name (menu-item name 'view 6 order) #:scope here)
  (register! 'key-binding (key-chord chord) (invocation-template name '()) #:scope here))

;; ---- changes ----------------------------------------------------------------------------------------

;; change: the file as it is -> the new one, or a string that says why not. One that changes nothing is no step of Undo.
(define (commit! ctx label change)
  (define s (call-service 'documents 'read (context-document ctx)))
  (define old (kind-value-data (snapshot-value s)))
  (define new (change old))
  (cond
    [(string? new) (error new)]
    [(equal? new old) (void)]
    [else (unless (call-service 'documents 'commit-one (context-document ctx) (snapshot-version s) (kind-change 'powerpoint (slide-file-difference old new)) (hasheq 'label label))
            (error "The slides have changed since. Try it again."))]))

;; A slide is the one that shows, which is what is chosen in the pane, or the one whose name the pane gives.
(define (add-changes!)
  (register! 'menu 'slides (menu-title "&Slide" 26) #:scope here)
  (define slide (make-argument 'slide value-type #:from-subject? #t))
  ;; after the slide that shows, or the first one of all
  (define (add-new! name title help arguments run group order #:key [key #f])
    (register! 'command name (make-command name run #:title title #:help help #:arguments arguments) #:scope here)
    (register! 'menu-item name (menu-item name 'slides group order) #:scope here)
    (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here)))
  (define after (make-argument 'slide value-type #:from-subject? #t #:optional? #t))
  (define ((adds slide layout) p) (slide-file-with-added p (and slide (slide-selection-name slide)) layout))
  (add-new! 'slide-new "&New Slide" "Puts an empty slide after this one, laid out like it." (list after)
            (lambda (ctx v) (commit! ctx "New Slide" (adds v #f))) 5 10 #:key "Mod+Alt+N")
  (add-new! 'slide-new-with-layout "New Slide with &Layout\u2026" "Puts an empty slide after this one, with the layout you pick."
            (list (make-argument 'layout slide-layout-type #:prompt "Layout") after)
            (lambda (ctx layout v) (commit! ctx "New Slide" (adds v layout))) 5 20)
  (define (named v) (or (slide-selection-name v) (error "Choose a slide first.")))
  (define (add! name title help label group order change #:key [key #f])
    (register! 'command name (make-command name (lambda (ctx v) (commit! ctx label (lambda (p) (change p (named v))))) #:title title #:help help #:arguments (list slide)) #:scope here)
    (register! 'menu-item name (menu-item name 'slides group order) #:scope here)
    (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here)))
  (add! 'slide-duplicate "&Duplicate Slide" "Puts a copy of this slide after it, with its notes." "Duplicate Slide" 10 10 slide-file-with-copied #:key "Mod+Shift+D")
  (add! 'slide-delete "D&elete Slide" "Takes this slide out, with its notes." "Delete Slide" 10 20 slide-file-without)
  (define ((moved by) p name)
    (define at (slide-file-place p name))
    (if at (slide-file-with-moved p name (max 0 (+ at by))) "The slides have changed since. Try it again."))
  (add! 'slide-move-up "Move Slide &Up" "Puts this slide before the one above it." "Move Slide" 20 10 (moved -1))
  (add! 'slide-move-down "Move Slide Do&wn" "Puts this slide after the one below it." "Move Slide" 20 20 (moved 1))

  ;; What is chosen on the slide.
  (define chosen (make-argument 'chosen value-type #:from-subject? #t))
  (define (of-chosen ctx) (slide-selection-in (context-subject ctx)))
  (define (picture? ctx) (let ([c (of-chosen ctx)]) (and c (slide-selection-picture? c))))
  (register! 'command 'slide-replace-picture
             (make-command 'slide-replace-picture (lambda (ctx c file) (commit! ctx "Replace Picture" (lambda (p) (slide-file-with-picture p c (file-read file)))))
                           #:title "Replace &Picture\u2026" #:help "Puts another picture in the place of the chosen one." #:applies picture?
                           #:arguments (list chosen (make-argument 'file file-to-read-type #:prompt "The new picture")))
             #:scope here)
  (register! 'menu-item 'slide-replace-picture (menu-item 'slide-replace-picture 'slides 30 10) #:scope here)
  (register! 'menu-item 'slide-replace-picture-here (menu-item 'slide-replace-picture 'context 6 10) #:scope here)

  ;; What the pane does as a person drags a slide or types.
  (define (from-pane! name title help arguments run) (register! 'command name (make-command name run #:title title #:help help #:arguments arguments) #:scope here))
  (define (string-argument name prompt) (make-argument name string-type #:prompt prompt))
  (from-pane! 'slide-move-to "Move Slide to a Place" "Puts a slide at another place." (list (string-argument 'slide "Slide") (make-argument 'to number-type #:prompt "Place"))
              (lambda (ctx name to) (commit! ctx "Move Slide" (lambda (p) (slide-file-with-moved p name to)))))
  (from-pane! 'slide-put-in-box "Move on a Slide" "Moves something on a slide, or makes it another size."
              (list (string-argument 'slide "Slide") (make-argument 'moved value-type #:prompt "Where to"))
              (lambda (ctx name moved) (commit! ctx "Move" (lambda (p) (slide-file-with-box p name moved)))))
  (from-pane! 'slide-words "Change Words on a Slide" "Puts other words in a shape on a slide, or in its notes."
              (list (string-argument 'slide "Slide") (string-argument 'place "Shape") (string-argument 'old "Words that are there") (string-argument 'new "New words"))
              (lambda (ctx name place old new)
                (define at (and (not (string=? place "notes")) (map string->number (string-split place))))
                (commit! ctx (if at "Typing" "Typing in Notes") (lambda (p) (slide-file-with-words p name at old new))))))
