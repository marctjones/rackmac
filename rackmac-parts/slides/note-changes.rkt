#lang rackmac/part
;; What a person does to the slides of a Markdown note (docs/SLIDES.md, "Changing a slide"). Each command changes the note's text, in one step of Undo, at the slide that the caret is
;; in; so all of them do the same from the text and from the slides beside it. What becomes of the text is rackmac-mdslides/design.rkt's.
(require racket/list rackmac/documents rackmac/elements rackmac/shell rackmac/slides rackmac/text)
(provide add-note-changes! layout-names layout-title)

(define here (in-kind 'markdown))
(define (string-in ctx) (rope->string (document-text (context-value ctx))))
(define (selected ctx) (or (context-selection ctx) '(0 0)))
(define (facts-in ctx) (deck-facts-at (string-in ctx) (first (selected ctx)) (second (selected ctx))))

;; what: as deck-changed has it. typing?: whether it joins the typing before it, in one step of Undo.
(define (change! ctx label what #:typing? [typing? #f] . arguments)
  (define-values (from to) (apply values (selected ctx)))
  (define made (apply deck-changed (string-in ctx) from to what arguments))
  (when (string? made) (error made))
  (define-values (edit chosen) (values (first made) (second made)))
  (unless (and (= (first edit) (second edit)) (string=? (third edit) ""))
    (define number (context-document ctx))
    (define now (call-service 'documents 'read number))
    (unless (same-value? (snapshot-value now) (context-value ctx)) (error "The note has changed since. Try it again."))
    (unless (call-service 'documents 'commit-one number (snapshot-version now) (text-change (snapshot-value now) (list edit)) (if typing? (hasheq 'label label 'typing? #t) (hasheq 'label label)))
      (error "The slides cannot be changed here.")))
  (when chosen (run-named-command 'select-range ctx (car chosen) (cdr chosen)))
  (void))

;; ---- what a person picks from ------------------------------------------------------------------------

(define layout-names '((text . "Title and Text") (title . "Title Slide") (two-columns . "Two Columns")))
(define (layout-title layout) (cdr (assq layout layout-names)))
(define (named all) (lambda (words) (car (findf (lambda (p) (string=? (cdr p) words)) all))))
(define (offered ctx) (let ([f (and (context-view ctx) (context-value ctx) (facts-in ctx))]) (if f (map layout-title (deck-facts-layouts f)) '())))
(define places '((in-text . "In the Text") (left . "Left Half") (right . "Right Half") (behind . "Behind the Words")))
(define themes '(("default" . "Plain") ("gaia" . "Warm") ("uncover" . "Centered")))
(define (of-facts get) (lambda (ctx) (let ([f (facts-in ctx)]) (and f (get f)))))

;; has-slides?: whether a command's context is a note with slides. showing: the mode that is on while a note's slides show.
(define (add-note-changes! has-slides? showing)
  (define (applies? ctx) (and (has-slides? ctx) (not (read-only-here? ctx))))
  ;; the menu is there only for a note that has slides
  (define shown (in-mode showing #:kind 'markdown))
  (register! 'menu 'note-slides (menu-title "&Slide" 26) #:scope shown)
  (define (add! name title help run #:in [in #f] #:key [key #f] #:arguments [arguments '()] #:applies [applies applies?] #:repeatable? [repeatable? #t])
    (register! 'command name (make-command name run #:title title #:help help #:applies applies #:arguments arguments #:repeatable? repeatable?) #:scope here)
    (when in (register! 'menu-item name (menu-item name 'note-slides (first in) (second in)) #:scope here))
    (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope shown)))
  (add! 'note-slide-new "&New Slide" "Puts a new slide after this one, with a place for its title." (lambda (ctx) (change! ctx "New Slide" 'new #f)) #:in '(5 10) #:key "Mod+Alt+N")
  (add! 'note-slide-add-text "Add &Text" "Puts a place to type in below what is on the slide." (lambda (ctx) (change! ctx "Add Text" 'room-for-words)) #:in '(5 20))
  (add! 'note-slide-add-picture "Add &Picture\u2026" "Puts a picture from a file on the slide. It is kept beside the note."
        (lambda (ctx)
          (define at (place-for-new-picture (string-in ctx) (first (selected ctx))))
          (when (string? at) (error at))
          (void (run-named-command 'bring-files ctx "Picture for the Slide" at)))
        #:in '(5 30) #:repeatable? #f)
  (add! 'note-slide-duplicate "&Duplicate Slide" "Puts a copy of this slide after it, with its notes." (lambda (ctx) (change! ctx "Duplicate Slide" 'copy)) #:in '(10 10) #:key "Mod+Shift+D")
  (add! 'note-slide-delete "D&elete Slide" "Takes this slide out, with its notes." (lambda (ctx) (change! ctx "Delete Slide" 'delete)) #:in '(10 20))
  (add! 'note-slide-up "Move Slide &Up" "Puts this slide before the one above it." (lambda (ctx) (change! ctx "Move Slide" 'move-by -1)) #:in '(20 10))
  (add! 'note-slide-down "Move Slide Do&wn" "Puts this slide after the one below it." (lambda (ctx) (change! ctx "Move Slide" 'move-by 1)) #:in '(20 20))
  (add! 'note-slide-layout "&Layout\u2026" "Lays this slide out in another way." (lambda (ctx its) (change! ctx "Layout" 'layout ((named layout-names) its))) #:in '(30 10)
        #:arguments (list (make-argument 'layout (one-of-type "layout" offered) #:prompt "Layout")))
  (add! 'note-slide-color "Background &Color\u2026" "Gives this slide the color you pick, or that of the others." 
        (lambda (ctx color) (change! ctx "Background Color" 'color (let ([its (slide-paint-code color)]) (and (string? its) its)))) #:in '(30 20)
        #:arguments (list (make-argument 'color slide-paint-type #:prompt "Color")))
  (add! 'note-slide-dark "Light on Dar&k" "Shows this slide with light words on a dark ground, or no longer."
        (lambda (ctx) (change! ctx "Light on Dark" 'dark (not ((of-facts deck-facts-dark?) ctx)))) #:in '(30 30))
  (add! 'note-slide-picture-place "Picture Pl&ace\u2026" "Puts the chosen picture in the text, on one half of the slide, or behind the words."
        (lambda (ctx its) (change! ctx "Picture Place" 'picture-place ((named places) its))) #:in '(40 10)
        #:applies (lambda (ctx) (and (applies? ctx) ((of-facts deck-facts-picture) ctx) #t))
        #:arguments (list (make-argument 'place (one-of-type "place" (map cdr places)) #:prompt "Place")))
  (add! 'note-slides-theme "Look of &All Slides\u2026" "Gives all slides of this note another look." (lambda (ctx its) (change! ctx "Look of All Slides" 'theme ((named themes) its))) #:in '(50 10)
        #:arguments (list (make-argument 'theme (one-of-type "look" (map cdr themes)) #:prompt "Look")))
  (add! 'note-slides-numbers "Slide Num&bers" "Shows a number on each slide, or no longer." (lambda (ctx) (change! ctx "Slide Numbers" 'numbers (not ((of-facts deck-facts-numbers?) ctx)))) #:in '(50 20))
  (add! 'note-slides-footer "&Footer\u2026" "Shows the words you type at the foot of each slide." (lambda (ctx words) (change! ctx "Footer" 'footer words)) #:in '(50 30)
        #:arguments (list (make-argument 'words string-type #:prompt "Words at the foot of each slide" #:default (of-facts deck-facts-footer))))

  ;; What the pane does as a person types on a slide or drags. A source is what a shape is made of (rackmac/slides).
  (define (from-pane! name title help run . names)
    (add! name title help run #:repeatable? #f #:arguments (for/list ([n (in-list names)]) (make-argument n value-type #:prompt (symbol->string n)))))
  (from-pane! 'note-slide-words "Change Words on a Slide" "Puts other words in a shape on a slide."
              (lambda (ctx slide source old new) (change! ctx "Typing" #:typing? #t 'words slide source old new)) 'slide 'source 'old 'new)
  (from-pane! 'note-slide-notes "Change Notes of a Slide" "Puts other words in the notes of a slide."
              (lambda (ctx slide old new) (change! ctx "Typing in Notes" #:typing? #t 'notes slide old new)) 'slide 'old 'new)
  (from-pane! 'note-slide-remove "Delete from a Slide" "Takes something off a slide." (lambda (ctx slide source words) (change! ctx "Delete" 'delete-shape slide source words)) 'slide 'source 'words)
  (from-pane! 'note-slide-move-to "Move Slide to a Place" "Puts a slide at another place." (lambda (ctx from to) (change! ctx "Move Slide" 'move from to)) 'from 'to)
  (from-pane! 'note-slide-lay-out "Lay a Slide Out" "Gives this slide another layout." (lambda (ctx layout) (change! ctx "Layout" 'layout layout)) 'layout)
  (from-pane! 'note-slide-put-picture "Put a Picture Elsewhere" "Puts the chosen picture in the text or on one half." (lambda (ctx place) (change! ctx "Picture Place" 'picture-place place)) 'place)
  (from-pane! 'note-slide-picture-width "Make a Picture Another Size" "Gives the chosen picture another width." (lambda (ctx width) (change! ctx "Picture Size" 'picture-width width)) 'width))
