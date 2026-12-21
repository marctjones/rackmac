#lang racket/base
;; The restyled command palette and the searchable shortcut cheat sheet: picker.rkt (on Rackmac's own controls) dressed
;; up with placement over the top third of the main window, a Category column, a help
;; footer and a helpful empty state (docs/UI-DESIGN.md §2, §7.3; issues #257, #30, #31, #39).
;;
;; It is also where a command asks for its arguments (docs/COMMAND-ARGS-DESIGN.md): in the palette's
;; own field, one argument after another, in one dialog (picker.rkt's stages). From the palette the
;; arguments follow the chosen command; from a key, a menu or the toolbar the palette opens already
;; asking. This module sets command.rkt's asker and selection reader when it loads.
(require racket/class racket/string racket/path racket/gui/base
         "../command.rkt" "../editor.rkt" "../picker.rkt" "../cheatsheet.rkt"
         (only-in "../buffer-api.rkt" text-buffer? buffer-selection buffer-substring)
         "../note-source.rkt")   ; the notes an ask-note lists: the Library registers its index there
(provide dialog-placement command-palette-columns cheat-sheet-columns
         palette-pick cheat-sheet-pick command-site-label
         ask-in-palette argument-stage)

;; Pure placement math (docs/UI-DESIGN.md §2): center the dialog horizontally on the frame;
;; its top sits 15% of the way down from the frame's top ("over the top third"). Takes plain
;; numbers, not a frame object, so it needs no window to test.
(define (dialog-placement frame-x frame-y frame-w frame-h dialog-w dialog-h)
  (values (+ frame-x (quotient (- frame-w dialog-w) 2))
          (+ frame-y (inexact->exact (round (* frame-h 0.15))))))

;; The impure half: reads the main frame's screen geometry from (ui-parent) and returns
;; (cons x y) for picker.rkt's #:placement, or #f when there is no frame to place it over.
(define (frame-placement dialog-w dialog-h)
  (define f (ui-parent))
  (and (is-a? f frame%)
       (let-values ([(x y) (dialog-placement (send f get-x) (send f get-y)
                                              (send f get-width) (send f get-height)
                                              dialog-w dialog-h)])
         (cons x y))))

;; A dialog% with a parent shows as a Cocoa sheet (and ignores `move`) unless 'no-sheet is in
;; its style; 'no-caption additionally drops the title bar, on the platforms that accept it
;; for dialog% (verified for macOS; see docs/DEVELOPMENT.md and the palette-test.rkt note).
(define (palette-dialog-style)
  (if (eq? (system-type 'os) 'macosx) '(no-sheet no-caption) '(no-sheet)))

(define command-palette-columns (list "Command" "Category" "Shortcut"))
(define cheat-sheet-columns (list "Command" "Category" "macOS" "Windows"))

(define hint "↑↓ move · ⏎ run · esc close")
(define next-hint "⏎ next · esc cancel")
(define last-hint "⏎ run · esc cancel")

;; Where a command was defined, as "rackmac/commands.rkt, line 479", or #f: set by commands.rkt
;; from show-definition.rkt's site-label (docs/TEXT-FIRST-SURFACES-DESIGN.md §5), which this module,
;; being below the editor, does not require.
(define command-site-label (make-parameter (lambda (name) #f)))

(define (item-applies? it) (or (< (length it) 6) (list-ref it 5)))   ; a sixth field #f = does not apply here

;; item: (list title shortcut name search-fields category applies?), per commands.rkt's palette-items.
;; Footer = the key hint first, then the command's help text and where it was defined: the footer is
;; one line that shortens with "…" at the dialog's width, so what must stay readable comes first.
(define (command-footer it q)
  (cond
    [(not it) (format "No commands match '~a'. Check the spelling, or open Help > Keyboard Shortcuts." q)]
    [else
     (define c (find-command (caddr it)))
     (define site ((command-site-label) (caddr it)))
     (define asks (if c (command-asks-for c) ""))
     (string-append hint "   " (if (item-applies? it) "" "Does not apply here.   ") (if c (command-help c) "")
                    (if (string=? asks "") "" (format "   Asks for: ~a." asks))
                    (if site (format "   Defined in ~a." site) ""))]))

;; Used by both the Command Palette and Explain a Command, so both get the restyled columns,
;; placement, footer and empty state (they search the same list: commands.rkt's palette-items).
;; With #:ask-arguments? #t (the Command Palette), the command's arguments are asked next in the same
;; dialog, and the result is (cons name values) for (apply run-command name values), or #f.
;; Under current-answers the command's name is the next answer and its arguments are left to
;; run-command, which takes them from the answers too.
(define (palette-pick prompt items #:ask-arguments? [ask? #f])
  (cond
    [(and ask? (not (list? (current-answers))))
     (define first
       (make-stage #:items items #:columns command-palette-columns
                   #:cells (lambda (it) (list (list-ref it 4) (cadr it)))   ; Category, then Shortcut
                   #:footer command-footer #:dim? (lambda (it) (not (item-applies? it)))
                   #:no-match (lambda (q) (format "No commands match '~a'" q))))
     (define asking #f)                      ; the chosen command's specs still to ask, once chosen
     (define chosen #f)
     (define (next v)
       (cond
         [(not chosen)
          (set! chosen (find-command v))
          (set! asking (if chosen (command-asked-arguments chosen) '()))
          (next-argument)]
         [else (next-argument)]))
     (define (next-argument)
       (cond [(null? asking) #f]
             [else (define s (car asking))
                   (set! asking (cdr asking))
                   (argument-stage chosen s (null? asking))]))
     (pick-stages prompt first next
                  #:style (palette-dialog-style) #:placement frame-placement #:footer-line? #t)]
    [else
     (define v (pick prompt items
                     #:columns command-palette-columns
                     #:cells (lambda (it) (list (list-ref it 4) (cadr it)))   ; Category, then Shortcut
                     #:style (palette-dialog-style)
                     #:placement frame-placement
                     #:footer command-footer #:dim? (lambda (it) (not (item-applies? it)))
                     #:no-match (lambda (q) (format "No commands match '~a'" q))))
     (if ask? (and v (list v)) v)]))

;; ---- asking for arguments -----------------------------------------------------------------------

;; The stage that asks command c for spec s; last? when it is the last one asked.
(define (argument-stage c s last?)
  (define label (string-append (arg-spec-prompt s) ":"))
  (define keys (if last? last-hint next-hint))
  (define about (format "~a asks for ~a." (command-title c) (arg-spec-description s)))
  (define (footer it q) (string-append keys "   " about))
  (define (typed str) (arg-parse-typed s str))
  (define (initial-text)
    (define v (arg-spec-option s 'initial))
    (cond [(string? v) v] [(number? v) (number->string v)] [else ""]))
  (case (arg-spec-kind s)
    [(text number)
     (make-stage #:label label #:columns #f #:initial (initial-text) #:typed typed #:footer footer
                 #:empty (format "Type ~a, then press Return." (arg-spec-description s)))]
    [(choice)
     (define new? (arg-spec-option s 'allow-new?))
     (define rank (arg-spec-option s 'rank))
     (make-stage #:label label #:items (arg-spec-items s)
                 #:columns (list (arg-spec-prompt s) (or (arg-spec-option s 'detail-heading) ""))
                 #:footer footer
                 #:rank (or rank default-rank)
                 #:typed (and new? typed)
                 #:new-row (and new? (lambda (q) (format "New: “~a”" q)))
                 #:no-match (and (not new?) (lambda (q) (format "Nothing matches '~a'" q)))
                 #:empty (cond [new? (format "Type a new ~a, then press Return." (arg-spec-prompt s))]
                               [(arg-spec-option s 'empty) => values]
                               [else "Nothing to choose from."]))]
    [(note)
     (make-stage #:label label
                 #:items (for/list ([n (in-list (note-source-notes))])
                           (define p (car n))
                           (define dir (let-values ([(d f _) (split-path p)]) d))
                           (list (cdr n) (if (path? dir) (path->string dir) "") (path->string* p)))
                 #:columns (list "Note" "Folder") #:footer footer
                 #:no-match (lambda (q) (format "No notes match '~a'" q))
                 #:empty "There are no notes in your Library.")]
    [(file)
     ;; The system Open panel, as Open uses: the palette hides while it is up (lead's call, g).
     (make-stage #:external (lambda ()
                              (define ext (arg-spec-option s 'extension))
                              (define p (get-file (arg-spec-prompt s) (ui-parent) #f #f ext '()
                                                  (if ext
                                                      (list (list (format "~a files" (string-upcase ext)) (string-append "*." ext)))
                                                      '(("Any" "*.*")))))
                              (and p (path->string p))))]
    [else (error 'argument-stage "cannot ask for ~a" (arg-spec-kind s))]))

(define (path->string* p) (if (path? p) (path->string p) p))

;; command.rkt's asker: the palette opens already asking for the first of specs.
(define (ask-in-palette c specs)
  (define left (cdr specs))
  (define so-far (answers-so-far))   ; what was given, then each answer: a later stage may read them (earlier-answer)
  (define (next v)
    (set! so-far (append so-far (list v)))
    (cond [(null? left) #f]
          [else (define s (car left)) (set! left (cdr left))
                (parameterize ([answers-so-far so-far]) (argument-stage c s (null? left)))]))
  (pick-stages (command-title c) (argument-stage c (car specs) (null? left)) next
               #:style (palette-dialog-style) #:placement frame-placement #:footer-line? #t))

;; command.rkt's selection reader: the main selection's text in the current document, "" when it is
;; not one with text (a Word document's page).
(define (selection-text)
  (define b (current-buffer))
  (cond [(text-buffer? b) (let-values ([(s e) (buffer-selection b)]) (buffer-substring s e b))]
        [else ""]))

(set-argument-asker! ask-in-palette)
(set-selection-reader! selection-text)

;; Every default shortcut on both platforms (then the keys a text region binds, under where they apply), grouped by category (shortcut-rows is already
;; menu-ranked) and filterable by typing; Enter runs the selected command (RM-039).
(define (cheat-sheet-items)
  (for/list ([row (shortcut-rows)])
    (define menu (car row)) (define title (cadr row))
    (define mac (caddr row)) (define win (cadddr row))
    (define c (for/first ([cc (all-commands)] #:when (string=? (command-title cc) title)) cc))
    (list title menu (and c (command-name c)) (if c (command-aliases c) '()) mac win)))
(define (region-cheat-sheet-items)   ; keys that apply only inside a range of text ("In a list")
  (for/list ([row (region-shortcut-rows)])
    (define c (find-command (list-ref row 4)))
    (list (cadr row) (car row) (and c (command-name c)) (if c (command-aliases c) '())
          (caddr row) (cadddr row))))

(define (cheat-sheet-footer it q)
  (cond
    [(not it) (format "No shortcuts match '~a'. Check the spelling, or open Help > Keyboard Shortcuts." q)]
    [else
     (define c (and (caddr it) (find-command (caddr it))))
     (string-append hint "   " (if c (command-help c) ""))]))

(define (cheat-sheet-pick)
  (pick "Keyboard Shortcuts" (append (cheat-sheet-items) (region-cheat-sheet-items))
        #:columns cheat-sheet-columns
        #:cells (lambda (it) (list (cadr it) (list-ref it 4) (list-ref it 5)))  ; Category, macOS, Windows
        #:style (palette-dialog-style)
        #:placement frame-placement
        #:footer cheat-sheet-footer
        #:no-match (lambda (q) (format "No shortcuts match '~a'" q))))
