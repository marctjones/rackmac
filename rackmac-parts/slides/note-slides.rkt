#lang rackmac/part
;; Slides that are written as a Markdown note (docs/SLIDES.md, "Slides from Markdown"): the ones beside its text or in its place (note-design.rkt), the slide show, and the PowerPoint
;; file. The note stays a text, and all changes are made there (note-changes.rkt).
(require racket/list racket/string rackmac/documents rackmac/elements rackmac/shell rackmac/slides rackmac/text "note-changes.rkt" "note-design.rkt" "show.rkt" "shown.rkt" "talk.rkt")
(provide add-note-slides!)

(define here (in-kind 'markdown))
(define made 'note-slides)              ; its name among what is worked out of a document
;; Modes of the view: the slides are not beside the text, or in its place; and one that is on while they show at all, for the menu and the keys.
(define-values (hidden alone showing) (values 'without-slides 'only-slides 'showing-slides))

(define (add-note-slides!)
  (register! 'derived made (derived (lambda (record) (let ([its (note-slides record)]) (and its (read->shown its)))) 120 #:of 'record #:paper? #f) #:scope here
             #:doc "The slides that a note makes, or nothing for a note that is no deck.")
  (register! 'mode hidden (mode-spec hidden "Without Slides" "Shows a note that makes slides without them." '(markdown)))
  (register! 'mode alone (mode-spec alone "Only Slides" "Shows the slides that a note makes in place of its text." '(markdown)))
  (register! 'mode showing (mode-spec showing "Slides" "Has the commands for the slides that a note makes." '(markdown)))
  (register! 'text-beside 'markdown (beside-view made hidden alone (lambda (p caret go! alone?) (element-view "Slides of this note" (lambda () (slides-of-note p caret go! alone? made))))) #:scope here
             #:doc "Shows the slides that a note makes beside its text, or in its place.")
  (register! 'paper-slides 'markdown (lambda (record) (shown-slides-as-read (hash-ref (document-record-derived record) made #f))) #:scope here #:doc "The slides that a note makes.")
  (add-show-commands! here #:applies has-slides? #:start start-from-note!)
  (define (add! name title help run applies menu group order #:arguments [arguments '()])
    (register! 'command name (make-command name run #:title title #:help help #:applies applies #:repeatable? #f #:arguments arguments) #:scope here)
    (when menu (register! 'menu-item name (menu-item name menu group order) #:scope here)))
  (add! 'show-note-slides "Show Slides &Beside" "Shows the slides that this note makes beside its text, or hides them."
        (lambda (ctx)
          ;; in place of the text they are not beside it
          (void (run-named-command 'switch-mode ctx (if (memq alone (context-modes ctx)) alone hidden))))
        has-slides? 'view 6 30)
  (add! 'only-note-slides "Show &Only Slides" "Shows the slides large and without the text of the note, or with it again."
        (lambda (ctx)
          (when (memq hidden (context-modes ctx)) (run-named-command 'switch-mode ctx hidden))
          (void (run-named-command 'switch-mode ctx alone)))
        has-slides? 'view 6 35)
  (register! 'command 'note-slides-shown
             (make-command 'note-slides-shown (lambda (ctx on?) (unless (eq? on? (and (memq showing (context-modes ctx)) #t)) (void (run-named-command 'switch-mode ctx showing))))
                           #:title "Slides Show" #:help "Tells that the slides of the note show, or no longer." #:repeatable? #f #:arguments (list (make-argument 'on value-type #:prompt "Whether they show")))
             #:scope here)
  (add-note-changes! has-slides? showing)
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
